;;; bndos-task-dashboard.el --- Scindo tasks and sessions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'magit-section)
(require 'vui)
(require 'bndos-task-agent)
(require 'bndos-task-dashboard-attention)
(require 'bndos-task-dashboard-activity)
(require 'bndos-task-review)

(declare-function doom-project-root "ext:doom-projects")
(declare-function projectile-project-root "ext:projectile")
(declare-function bndos-task-watch-mode "bndos-task-watch")
(declare-function bndos-task-watch-project "bndos-task-watch")
(autoload 'bndos-scindo-maybe-install "bndos-scindo-install")
(autoload 'bndos/task-dashboard-stack-menu "bndos-task-dashboard-stack" nil t)
(autoload 'bndos/task-dashboard-session-menu "bndos-task-dashboard-session" nil t)
(autoload 'bndos-task-canvas-preview "bndos-task-canvas")
(declare-function persp-add-buffer "ext:persp-mode")
(declare-function get-current-persp "ext:persp-mode")
(defvar persp-mode)

(defcustom bndos-task-projects nil
  "Repositories to register when opening the dashboard."
  :type '(repeat directory) :group 'bndos-task)

(defconst bndos-task-dashboard-buffer "*tasks*")
(defvar bndos-task--sessions nil "Latest session inventory.")
(defvar bndos-task--snapshot nil "Latest all-projects snapshot.")
(defvar-local bndos-task--project nil
  "Canonical primary checkout of this dashboard, or nil for all projects.")
(defvar bndos-task-dashboard-snapshot-hook nil
  "Functions receiving the latest project snapshot and standalone sessions.")
(defvar bndos-task-dashboard-render-hook nil
  "Functions run after a dashboard repaint has restored window positions.")

(defun bndos-task--main-path (common-dir)
  (file-name-directory (directory-file-name common-dir)))

(defun bndos-task--common-dir-sync (directory)
  (bndos-task-store-common-dir directory))

(defun bndos-task-known-projects ()
  (mapcar (lambda (project) (file-name-as-directory (plist-get project :repo)))
          (bndos-task-api-request "GET" "/v1/projects")))

(defun bndos-task-remember-project (directory callback)
  (bndos-task-api-request "POST" "/v1/projects/operations"
                          (list :action "register" :repo (expand-file-name directory))
                          :callback callback))

(defun bndos-task--current-repo ()
  "Return the dashboard's project or the main checkout at this location."
  (if (derived-mode-p 'bndos-task-dashboard-mode)
      (or (bndos-task--project-at-point) bndos-task--project)
    (let* ((project (ignore-errors
                      (cond ((fboundp 'doom-project-root) (doom-project-root))
                            ((fboundp 'projectile-project-root) (projectile-project-root)))))
           (git-root (locate-dominating-file default-directory ".git"))
           (common (or (and project (bndos-task--common-dir-sync project))
                       (and git-root (not (equal git-root project))
                            (bndos-task--common-dir-sync git-root)))))
      (if common (bndos-task--main-path common)
        (bndos-task--repo-from-project-folder default-directory)))))

(defun bndos-task--repo-from-project-folder (directory)
  "If DIRECTORY or its parent is a project folder (.tasks), its main
checkout: the first child whose .git is a directory (not a worktree,
whose .git is a file)."
  (cl-flet ((try (dir)
              (when (and dir (file-directory-p (expand-file-name ".tasks" dir)))
                (cl-loop for child in (directory-files dir nil "\\`[^.]")
                         for full = (expand-file-name child dir)
                         when (and (file-directory-p full)
                                   (file-directory-p (expand-file-name ".git" full)))
                         return (file-name-as-directory (file-truename full))))))
    (let ((dir (file-truename (file-name-as-directory directory))))
      (or (try dir)
          (try (file-name-directory (directory-file-name dir)))))))


(defun bndos-task-ensure-record (common-dir worktree branch)
  "Resolve a linked task or a review location for the primary checkout."
  (unless branch (user-error "This checkout has a detached HEAD"))
  (let ((repo (bndos-task--main-path common-dir)))
    (if (equal (file-name-as-directory worktree) repo)
        (bndos-task-store-remember
         (list :id (concat repo ":" branch) :repo repo :worktree worktree
               :branch branch :review-only t))
      (bndos-task-store-remember (bndos-task-api-project "status" repo :target worktree)))))

(cl-defun bndos-task-start (repo branch base &key prompt ticket agent mode model config callback)
  "Start BRANCH from BASE and send PROMPT. CALLBACK receives the task or an error."
  (setq config (if config (copy-hash-table config) (make-hash-table :test #'equal)))
  (cl-loop for (key value) on (list "harness" agent "mode" mode "model" model) by #'cddr
           when value do (puthash key (format "%s" value) config))
  (bndos-task-api-request
   "POST" "/v1/projects/operations"
   (list :action "start" :repo repo :target branch :base base :prompt prompt
         :ticket ticket :config config)
   :callback (lambda (row problem)
               (when row (bndos-task-store-remember row))
               (when callback
                 (funcall callback (if problem (list :error problem)
                                     (plist-put row :key (plist-get row :id)))))
               (when row
                 (bndos-task--refresh-dashboard-buffers (plist-get row :repo))))))

(defun bndos-task--agent-options (agent directory)
  (condition-case err
      (bndos-task-api-project "models" directory :harness agent :refresh :false)
    (user-error (message "%s" (error-message-string err)) nil)))

(defun bndos-task-read-harness (&optional prompt)
  "Read a Scindo harness ID. Empty input uses configured defaults."
  (let ((choices (delete-dups (append '("codex-acp" "claude-agent-acp" "codex")
                                     (delq nil (mapcar (lambda (s) (plist-get s :harness))
                                                       bndos-task--sessions))))))
    (let ((value (completing-read (or prompt "Harness (empty for project default): ") choices)))
      (unless (string-empty-p value) value))))

(defun bndos-task--read-option (prompt options default)
  "Read an id from OPTIONS (plists with :id :name :description).
Empty input returns nil, which leaves the choice to DEFAULT (a description).
Any other id may be typed as well."
  (let* ((table (mapcar (lambda (o) (cons (plist-get o :id) o)) options))
         (annotate (lambda (id)
                     (when-let* ((o (cdr (assoc id table))))
                       (propertize (concat "  " (string-join (delq nil (list (plist-get o :name)
                                                                              (plist-get o :description)))
                                                             " · "))
                                   'face 'completions-annotations))))
         (choice (completing-read (format-prompt prompt default)
                                  (lambda (string pred action)
                                    (if (eq action 'metadata)
                                        `(metadata (annotation-function . ,annotate)
                                                   (display-sort-function . identity))
                                      (complete-with-action action (mapcar #'car table) string pred))))))
    (unless (string-empty-p choice) choice)))


(defun bndos-task--config-draft (title defaults save)
  (bndos-task-draft
   title "Edit the Scindo ConfigPatch JSON. MCP entries are keyed by server name."
   (lambda (text)
     (let ((config (json-parse-string text :null-object nil)))
       (unless (hash-table-p config) (user-error "Expected a JSON object"))
       (funcall save config)))
   (if defaults
       (with-temp-buffer
         (insert (json-serialize defaults))
         (json-pretty-print-buffer)
         (buffer-string))
     "{}")))

;;;###autoload
(defun bndos/task-start (repo branch base ticket harness mode &optional model config)
  "Start a worktree and session. With a prefix argument, edit session config."
  (interactive
   (let* ((repo (or (bndos-task--current-repo) (read-directory-name "Repository: ")))
          (branch (read-string "New branch: "))
          (base (completing-read "Parent branch: " (bndos-task-review--refs repo)
                                 nil t nil nil (diff-review--default-base repo)))
          (ticket (read-string "Ticket id (optional): "))
          (harness (bndos-task-read-harness))
          (options (bndos-task--agent-options harness repo))
          (mode (bndos-task--read-option "Session mode" (plist-get options :modes) "configured default"))
          (model (bndos-task--read-option "Model" (plist-get options :models) "configured default")))
     (list repo branch base (unless (string-empty-p ticket) ticket) harness mode model current-prefix-arg)))
  (when (string-empty-p branch) (user-error "A branch name is required"))
  (if (and config (not (hash-table-p config)))
      (let ((defaults (make-hash-table :test #'equal)))
        (cl-loop for (key value) on (list "harness" harness "mode" mode "model" model) by #'cddr
                 when value do (puthash key value defaults))
        (bndos-task--config-draft
         (format "session config for %s" branch) defaults
         (lambda (patch) (bndos/task-start repo branch base ticket nil nil nil patch))))
    (bndos-task-draft
     (format "task prompt for %s" branch) nil
     (lambda (prompt)
       (bndos-task-start repo branch base :prompt prompt :ticket ticket :agent harness
                         :mode mode :model model :config config
                         :callback (lambda (result)
                                     (if-let* ((problem (plist-get result :error)))
                                         (message "Could not start %s: %s" branch problem)
                                       (bndos-task-agent-report-result (format "Started %s" branch)
                                                                       result))))))))

;;;###autoload
(defun bndos/task-review-here ()
  "Review the selected dashboard task or the current worktree."
  (interactive)
  (if (derived-mode-p 'bndos-task-dashboard-mode)
      (bndos-task-review-open (bndos-task--key-at-point))
    (let ((buffer (current-buffer)))
      (bndos-task-git-identity
       default-directory
       (lambda (identity)
         (if-let* ((err (plist-get identity :error)))
             (message "Not in a git worktree: %s" err)
           (let ((key (bndos-task-ensure-record (plist-get identity :common-dir)
                                                (plist-get identity :toplevel)
                                                (plist-get identity :branch))))
             (with-current-buffer (if (buffer-live-p buffer) buffer (current-buffer))
               (bndos-task-review-open key)))))))))

(declare-function pr-review-tree-toggle "pr-review-tree")

(defun bndos-task--show-tree ()
  "Show this buffer's review's file tree, turning it on for the review."
  (diff-review--in-review (setq diff-review--sidebar-enabled t))
  (diff-review--follow))

(defun bndos-task--claim-here ()
  "Put this file under its open review; non-nil when it is under one now."
  (when buffer-file-name
    (let ((diff-review-claim-visits t)) (diff-review--claim (current-buffer))))
  (bound-and-true-p diff-review-file-mode))

;;;###autoload
(defun bndos/task-review-tree ()
  "Show the review's file tree beside this buffer, wherever it went.
In a review or one of its files, the tree comes back.  A file of an open
review joins it first.  Elsewhere in a task's worktree, the task's review
opens unseen for it.  In a pr-review buffer, its own tree."
  (interactive)
  (require 'diff-review)
  (cond
   ((derived-mode-p 'pr-review-mode) (pr-review-tree-toggle))
   ((derived-mode-p 'bndos-task-dashboard-mode)
    (bndos-task-review-open (bndos-task--key-at-point))
    (bndos-task--show-tree))
   ((or (derived-mode-p 'diff-review-mode 'diff-review-view-mode 'diff-review-sidebar-mode)
        (bound-and-true-p diff-review-file-mode)
        (bndos-task--claim-here))
    (bndos-task--show-tree))
   (t
    (let ((buffer (current-buffer)))
      (bndos-task-git-identity
       default-directory
       (lambda (identity)
         (if-let* ((err (plist-get identity :error)))
             (message "Not in a git worktree: %s" err)
           (bndos-task-review-open (bndos-task-ensure-record (plist-get identity :common-dir)
                                                             (plist-get identity :toplevel)
                                                             (plist-get identity :branch))
                                   :select nil)
           (with-current-buffer buffer
             (if (bndos-task--claim-here)
                 (bndos-task--show-tree)
               (message "%s isn't one of the review's files; %s shows the review"
                        (buffer-name) (substitute-command-keys "\\[bndos/task-review-here]")))))))))))


;;;###autoload
(defun bndos/task-agent-here ()
  "Open the session for the current task."
  (interactive)
  (if (derived-mode-p 'bndos-task-dashboard-mode)
      (bndos/task-dashboard-agent)
    (bndos-task-agent-open (bndos-task--key-here))))

;;;###autoload
(defun bndos/task-add-project (directory &optional callback)
  "Register DIRECTORY with Scindo. Call CALLBACK with the project or an error."
  (interactive (list (read-directory-name "Repository: ")))
  (bndos-task-remember-project
   directory
   (lambda (project problem)
     (if problem
         (message "%s" problem)
       (let ((repo (plist-get project :repo)))
         (message "Added %s" (abbreviate-file-name repo))
         (bndos-task--refresh-dashboard-buffers repo)))
     (when callback (funcall callback project problem)))))

(defun bndos-task--key-here ()
  "The task at point in the dashboard, else of the worktree containing `default-directory'."
  (if (derived-mode-p 'bndos-task-dashboard-mode)
      (bndos-task--key-at-point)
      (let* ((common (or (bndos-task--common-dir-sync default-directory)
                         (user-error "Not in a git worktree")))
             (toplevel (car (process-lines "git" "rev-parse" "--show-toplevel")))
             (branch (ignore-errors (car (process-lines "git" "symbolic-ref" "-q" "--short" "HEAD")))))
        (when (equal (file-name-as-directory (file-truename toplevel)) (bndos-task--main-path common))
          (user-error "This is the repository's main worktree, not a task"))
        (bndos-task-ensure-record common toplevel branch))))


;;;###autoload
(defun bndos/task-set-parent ()
  "Record the parent branch of the selected task."
  (interactive)
  (let* ((key (bndos-task--key-here))
         (row (bndos-task-store-row key))
         (ref (completing-read "Parent branch: "
                                (bndos-task-review--refs (plist-get row :repo)) nil t)))
    (bndos-task-store-operation key "set_parent" :base ref)
    (bndos-task--refresh-dashboard-buffers (plist-get row :repo))))

(cl-defun bndos-task-adopt (key harness session &key replace callback)
  (let* ((repo (plist-get (bndos-task-store-row key) :repo))
         (row (bndos-task-store-operation
               key "adopt" :upstream_id session :replace (if replace t :false)
               :config (if harness (list :harness harness) (make-hash-table :test #'equal)))))
    (when callback (funcall callback row))
    (bndos-task--refresh-dashboard-buffers repo)
    row))

;;;###autoload
(defun bndos/task-adopt ()
  "Adopt a native harness conversation in the selected worktree."
  (interactive)
  (let* ((key (bndos-task--key-here))
         (harness (bndos-task-read-harness "Whose conversation (empty for configured default): "))
         (out (bndos-task-store-operation key "sessions" :harness harness))
         (choices (mapcar (lambda (s)
                            (cons (format "%s · %s · %s" (or (plist-get s :title) "untitled")
                                          (or (plist-get s :updated_at) "?") (plist-get s :id))
                                  (plist-get s :id)))
                          (plist-get out :sessions)))
         (current (plist-get out :session_id)))
    (unless choices (user-error "No native conversations in this worktree"))
    (let ((id (cdr (assoc (completing-read "Adopt conversation: " choices nil t) choices))))
      (when (or (null current) (y-or-n-p (format "Replace session %s? " current)))
        (bndos-task-adopt key harness id :replace current)
        (message "Adopted conversation %s" id)))))

;;;###autoload
(defun bndos/task-project-config ()
  "Edit the project's defaults for future Scindo sessions."
  (interactive)
  (let* ((repo (or (bndos-task--current-repo) (read-directory-name "Repository: ")))
         (project (bndos-task-api-request "POST" "/v1/projects/operations"
                                           (list :action "register" :repo repo) :native t))
         (defaults (gethash "defaults" project)))
    (bndos-task--config-draft "project session defaults" defaults
                              (lambda (patch) (bndos-task-api-project "register" repo :defaults patch)
                                (bndos-task--refresh-dashboard-buffers repo)))))

;;;###autoload
(defun bndos/task-session-config ()
  "Edit the task's defaults for future Scindo sessions."
  (interactive)
  (let* ((key (bndos-task--key-here))
         (repo (plist-get (bndos-task-store-row key) :repo))
         (row (bndos-task-api-request "POST" "/v1/projects/operations"
                                       (list :action "status" :target key :repo repo)
                                       :native t)))
    (bndos-task--config-draft "task session defaults" (gethash "defaults" row)
                              (lambda (patch) (bndos-task-store-operation key "set_defaults" :defaults patch)
                                (bndos-task--refresh-dashboard-buffers repo)))))

(defun bndos-task--rows-from-snapshot (snapshot)
  (cl-loop for project in (bndos-task-dashboard-data-groups snapshot) append
           (mapcar #'bndos-task--row (plist-get project :tasks))))

(defun bndos-task--row (task)
  (list :key (bndos-task-store-remember task) :record (bndos-task-store-record task t)
        :earlier (or (plist-get task :archived)
                     (and (not (plist-get task :compact))
                          (or (plist-get task :gone)
                              (equal (plist-get task :state) "missing")
                              (equal (bndos-task-get task :session :state) "missing"))))
        :missing (plist-get task :gone)
        :branch-state (when (plist-get task :gone)
                        (if (plist-get task :restore_eligible) "kept" "deleted"))))

;;; Dashboard

(defface bndos-task-view-title '((t :inherit bndos-task-view-heading :height 1.32))
  "Title of the task dashboard." :group 'bndos-task)
(defface bndos-task-view-heading '((t :inherit (bold font-lock-function-name-face) :height 1.1))
  "Project section headings." :group 'bndos-task)
(defface bndos-task-view-branch '((t :inherit font-lock-variable-name-face))
  "Branch names in active rows." :group 'bndos-task)
(defface bndos-task-view-column-heading '((t :inherit (bold shadow)))
  "Sticky dashboard column labels." :group 'bndos-task)
(defface bndos-task-view-quiet-button '((t :inherit shadow :underline t))
  "Links to quiet projects." :group 'bndos-task)
(defface bndos-task-view-working '((t :inherit font-lock-type-face))
  "Sessions doing work." :group 'bndos-task)
(defface bndos-task-view-waiting '((t :inherit warning :weight bold :inverse-video t))
  "Permissions and questions waiting for the user." :group 'bndos-task)
(defface bndos-task-view-failed '((t :inherit error :weight bold))
  "Failed sessions." :group 'bndos-task)
(defface bndos-task-view-limited '((t :inherit font-lock-constant-face))
  "Sessions paused by a limit." :group 'bndos-task)
(defface bndos-task-view-idle '((t :inherit shadow))
  "Stopped or idle sessions and secondary text." :group 'bndos-task)
(defface bndos-task-view-done '((t :inherit success))
  "Finished tasks and merged branches." :group 'bndos-task)
(defface bndos-task-view-working-pill '((t :inherit bndos-task-view-working :inverse-video t))
  "Working state pill." :group 'bndos-task)
(defface bndos-task-view-working-pulse '((t :inherit bndos-task-view-working-pill :weight bold))
  "Working state pill during the brighter phase of its pulse." :group 'bndos-task)
(defface bndos-task-view-failed-pill '((t :inherit error :inverse-video t :weight normal))
  "Failed state pill." :group 'bndos-task)
(defface bndos-task-view-limited-pill '((t :inherit bndos-task-view-limited :inverse-video t))
  "Limited state pill." :group 'bndos-task)
(defface bndos-task-view-done-pill '((t :inherit (bndos-task-view-done hl-line)))
  "Done or merged state pill." :group 'bndos-task)
(defface bndos-task-view-idle-pill '((t :inherit (hl-line default)))
  "Muted pill for an idle or stopped session." :group 'bndos-task)
(defface bndos-task-view-no-agent-pill
  '((((background dark)) :inherit (font-lock-doc-face hl-line) :weight normal)
    (t :inherit (shadow hl-line)))
  "Quiet pill for a task without an agent." :group 'bndos-task)
(defface bndos-task-view-full-access '((t :inherit warning))
  "Sessions with full access." :group 'bndos-task)
(defface bndos-task-view-access-chip '((t :inherit (bndos-task-view-full-access hl-line) :weight bold))
  "Inline full-access badge." :group 'bndos-task)
(defface bndos-task-view-ahead '((t :inherit success))
  "Commits ahead of the base branch." :group 'bndos-task)
(defface bndos-task-view-behind '((t :inherit font-lock-constant-face))
  "Commits behind the base branch." :group 'bndos-task)
(defface bndos-task-view-clean '((t :inherit font-lock-comment-face))
  "Clean worktrees." :group 'bndos-task)
(defface bndos-task-view-dirty '((t :inherit warning))
  "Dirty worktrees." :group 'bndos-task)
(defface bndos-task-view-key '((t :inherit mode-line-emphasis))
  "Dashboard footer key names." :group 'bndos-task)

(defvar-local bndos-task--view-instances nil)
(defvar-local bndos-task--view-width nil)
(defvar-local bndos-task--rendered-parts nil)
(defvar bndos-task--planned-header nil)
(defvar-local bndos-task--open-quiet-projects nil)
(defvar-local bndos-task--rendered-rows nil)
(defvar bndos-task--next-rendered-rows nil)
(defvar-local bndos-task--clock-timer nil)
(defvar-local bndos-task--footer-hints nil)
(defvar-local bndos-task--hover-output nil)
(defvar-local bndos-task--permission-limits nil)
(defvar-local bndos-task--permission-manager nil)

(defconst bndos-task--permission-levels '("ask" "guarded" "full")
  "Permission levels in daemon order, from least to most permissive.")
(defvar-local bndos-task--pending-snapshot nil)
(defvar-local bndos-task--view-dirty nil)
(defvar-local bndos-task--fold-dirty nil)
(defvar-local bndos-task--view-timer nil)
(defvar-local bndos-task--last-update nil)
(defun bndos-task--input-busy-p ()
  ;; A command that quits or errors can skip its post-command hook. Ask
  ;; Emacs whether it is idle instead of tracking command entry and exit.
  (or (input-pending-p)
      (> (recursion-depth) 0)
      (and (not noninteractive) (not (current-idle-time)))))
(defvar-local bndos-task--rows nil "Rows from this dashboard's last inventory.")
(defvar-local bndos-task--view-snapshot nil "Latest snapshot for this dashboard.")
(defvar-local bndos-task--view-source nil "Unadapted dashboard snapshot.")
(defvar-local bndos-task--tree-links nil)
(defvar-local bndos-task--tree-keys nil)
(defvar-local bndos-task--tree-request nil)
(defvar-local bndos-task--view-sessions nil)
(defvar bndos-task--global-children nil "Linked sessions from the all-projects feed.")
(defvar bndos-task--children-by-parent nil "Child rows for the current render.")
(defvar-local bndos-task--dashboard-view nil "Non-active session view, or nil.")
(defvar-local bndos-task--earlier-pages nil)
(defvar-local bndos-task--task-details nil)
(defvar-local bndos-task--visible-sessions nil "Standalone sessions shown in this dashboard.")
(defvar-local bndos-task--problem nil "Last refresh error for this dashboard.")
(defvar-local bndos-task--revision 0 "Counter used to discard superseded refresh responses.")
(defvar-local bndos-task--hide-gone nil "Whether to filter out gone tasks.")
(defvar-local bndos-task--reverse-sort nil "Whether to sort branches in descending order.")

(defvar-local bndos-task--filter-project nil
  "Project filter in the all-projects dashboard.")

(defvar-keymap bndos-task-dashboard-mode-map
  :parent magit-section-mode-map
  "RET"     #'bndos/task-dashboard-review
  "o"       #'bndos/task-dashboard-workspace
  "K"       #'bndos/task-dashboard-stack-menu
  "L"       #'bndos/task-dashboard-session-menu
  "v"       #'bndos/task-dashboard-agent
  "c"       #'bndos/task-dashboard-canvas
  "i"       #'bndos/task-dashboard-instruct
  "+"       #'bndos/task-start
  "x"       #'bndos/task-dashboard-forget
  "w"       #'bndos/task-dashboard-restore
  "g"       #'bndos/task-dashboard-refresh
  "C-c C-o" #'bndos/task-dashboard-agent
  "C-c C-i" #'bndos/task-dashboard-instruct
  "C-c C-n" #'bndos/task-start
  "C-c C-r" #'bndos/task-dashboard-refresh
  "C-c C-a" #'bndos/task-adopt
  "C-c C-b" #'bndos/task-set-parent
  "C-c C-p" #'bndos/task-add-project
  "C-c C-f" #'forward-button
  "C-c C-k" #'backward-button
  "!"       #'bndos/task-dashboard-permission
  "X"       #'bndos/task-teardown
  "P"       #'bndos/task-dashboard-toggle-filter
  "F"       #'bndos/task-dashboard-toggle-gone
  "S"       #'bndos/task-dashboard-toggle-sort)

(define-derived-mode bndos-task-dashboard-mode magit-section-mode "Tasks"
  "Dashboard of tasks, as a tree of branches under their parents.

\\{bndos-task-dashboard-mode-map}"
  :interactive nil
  (setq-local truncate-lines t
              line-spacing 0.12
              mode-line-format '((:eval (bndos-task--footer)))
              bndos-task--permission-limits (make-hash-table :test #'equal)
              bndos-task--earlier-pages (make-hash-table :test #'equal)
              bndos-task--task-details (make-hash-table :test #'equal))
  ;; Use dashboard defaults for new sections and keep folds within this view.
  (setq-local buffer-invisibility-spec t
              magit-section-initial-visibility-alist nil
              magit-section-visibility-indicators nil
              magit-section-set-visibility-hook '(magit-section-cached-visibility)
              magit-section-visibility-cache nil
              magit-section-preserve-visibility t
              magit-section-cache-visibility t)
  (add-hook 'window-configuration-change-hook #'bndos-task--resize-view nil t)
  (add-hook 'window-buffer-change-functions #'bndos-task--clock-window-change nil t)
  (add-hook 'post-command-hook #'bndos-task--update-footer nil t)
  (add-hook 'change-major-mode-hook #'bndos-task--stop-view nil t)
  (add-hook 'kill-buffer-hook #'bndos-task--stop-view nil t))


(defun bndos-task--tree-label (row)
  (if (plist-get row :missing)
      (if (equal (plist-get row :branch-state) "kept") "branch kept" "branch deleted")
    (let ((changes (bndos-task-get row :record :scindo :git :changes)))
      (if changes
          (let ((flags (cl-loop for (key . flag) in '((:staged . "S") (:unstaged . "M")
                                                       (:untracked . "U") (:conflicted . "!"))
                                when (> (or (plist-get changes key) 0) 0) concat flag)))
            (if (string-empty-p flags) "clean" flags))
        "unknown"))))

(defun bndos-task--row-branch (row)
  (or (bndos-task-get row :record :branch) (bndos-task-get row :record :worktree :handle) "?"))

(defun bndos-task--row-topology (row)
  (let ((key (plist-get row :key)))
    (or (and bndos-task--tree-links (gethash key bndos-task--tree-links))
        (and bndos-task--task-details
             (plist-get (gethash key bndos-task--task-details) :task))
        (bndos-task-get row :record :scindo))))

(defun bndos-task--row-parent (row)
  (let ((parent (or (plist-get row :base) (plist-get (bndos-task--row-topology row) :parent))))
    (unless (member parent '(nil "none" "?"))
      (string-remove-prefix "refs/heads/" parent))))

(defun bndos-task--review-summary (row)
  (let* ((task (bndos-task-get row :record :scindo))
         (counts (plist-get task :review_counts))
         (open (or (plist-get counts :open) 0))
         (addressed (or (plist-get counts :addressed) 0)))
    (string-join (delq nil (list (and (> addressed 0) (format "%d to verify" addressed))
                                (and (> open 0) (format "%d open" open))
                                (and (plist-get task :review_requests) "review running")
                                (and (equal (plist-get task :review) "approved") "✓ approved")))
                 "  ")))

(defun bndos-task--details (row)
  (let* ((record (plist-get row :record))
         (task (plist-get record :scindo)))
    (if (plist-get task :compact)
        (let ((detail (gethash (plist-get task :id) bndos-task--task-details)))
          (cond ((plist-get detail :task)
                 (bndos-task--details
                  (list :record (bndos-task-store-record (plist-get detail :task) t)
                        :missing (plist-get (plist-get detail :task) :gone)
                        :branch-state (if (plist-get (plist-get detail :task) :restore_eligible)
                                          "kept" "deleted"))))
                ((plist-get detail :problem) (list (cons "details" (plist-get detail :problem))))
                (t '(("details" . "Loading…")))))
      (seq-filter #'cdr
                (list (cons "parent" (bndos-task--row-parent row))
                      (cons "worktree" (abbreviate-file-name (bndos-task-get record :worktree :path)))
                      (cons "changes" (bndos-task--tree-label row))
                      (cons "agent" (bndos-task-agent-summary record))
                      (cons "session" (plist-get task :session_id))
                      (cons "last turn" (plist-get task :last_turn_ended_at))
                      (cons "review" (string-join (delq nil (list (plist-get task :review)
                                                                  (bndos-task--review-summary row))) "  "))
                      (cons "ticket" (plist-get task :ticket)))))))
(defun bndos-task--section-heading (depth type value folded text face &rest props)
  "Mark the start of a Magit section in the VUI output."
  (apply #'vui-text text :face face 'bndos-task-view-section
         (list depth type value folded) props))

(defun bndos-task--folded-p (type value parents default)
  (pcase (alist-get (cons (cons type value)
                          (append parents '((bndos-task-root))))
                    magit-section-visibility-cache nil nil #'equal)
    ('show nil)
    ('hide t)
    (_ default)))

(defun bndos-task--pad-cell (text width)
  (let ((shown (truncate-string-to-width text width nil nil t)))
    (concat shown (make-string (- width (string-width shown)) ?\s))))

(defun bndos-task--cell-text (text width &optional face)
  (let ((cell (bndos-task--pad-cell (if text (bndos-task-view-line text) "") width)))
    (if face (propertize cell 'face face) cell)))

(defun bndos-task--chip (state)
  (pcase state
    ((or "launching" "starting" "working") '("Working" . bndos-task-view-working))
    ("resuming" '("Resuming" . bndos-task-view-working))
    ("waiting" '("Waiting" . bndos-task-view-waiting))
    ("failed" '("Failed" . bndos-task-view-failed))
    ("limited" '("Limited" . bndos-task-view-limited))
    ("merged" '("Merged" . bndos-task-view-done))
    ("done" '("Done" . bndos-task-view-done))
    ("idle" '("Idle" . bndos-task-view-idle))
    ("stopped" '("Stopped" . bndos-task-view-idle))
    ("archived" '("Archived" . bndos-task-view-idle))
    ("removed" '("Trash" . bndos-task-view-idle))
    (_ '("No agent" . bndos-task-view-idle))))

(defun bndos-task--row-state (session &optional task)
  (let ((state (or (plist-get session :state) (plist-get task :state))))
    (cond
     ((or (plist-get session :pending)
          (cl-loop for (_canvas entries) on (plist-get session :canvases) by #'cddr
                   thereis (seq-some (lambda (entry)
                                       (and (plist-get entry :question_id)
                                            (not (plist-member entry :answer))
                                            (not (plist-get entry :withdrawn_at))))
                                     entries)))
      "waiting")
     ((or (and (plist-get task :merged) (not (eq (plist-get task :merged) :false)))
          (equal (plist-get task :review) "merged"))
      "merged")
     ((and (member state '(nil "none" "idle" "stopped"))
           (plist-get task :done) (not (eq (plist-get task :done) :false)))
      "done")
     (t state))))

(defun bndos-task--access (session task)
  "Return the visible permission markers for SESSION or TASK."
  (let* ((level (or (plist-get session :permission_level) (plist-get task :permission_level)))
         (ceiling (or (plist-get session :permission_ceiling) (plist-get task :permission_ceiling)))
         (current (cl-position level bndos-task--permission-levels :test #'equal))
         (limit (cl-position ceiling bndos-task--permission-levels :test #'equal))
         (full (or (equal level "full")
                   (and (null level)
                        (equal (or (plist-get session :permissions) (plist-get task :permissions))
                               "full_auto"))))
         (next (and current limit (> current limit))))
    (when (or full next)
      (concat (when full (propertize "Full access" 'face 'bndos-task-view-access-chip))
              (when (and full next) " ")
              (when next
                (propertize "limited" 'face 'bndos-task-view-idle
                            'bndos-task-limit-help
                            (format "Permission limit applies next turn (%s)" ceiling)))))))

(defconst bndos-task--state-pill-width 10)

(defun bndos-task--state-width (session task)
  (if-let* ((access (bndos-task--access session task)))
      (+ bndos-task--state-pill-width 1 (string-width access))
    bndos-task--state-pill-width))

(defun bndos-task--git-changes (task)
  (or (plist-get task :changes) (bndos-task-get task :git :changes)))

(defun bndos-task--git-text (changes)
  (let ((ahead (plist-get changes :ahead))
        (behind (plist-get changes :behind))
        (dirty (plist-get changes :dirty))
        (keys '(:staged :unstaged :untracked :conflicted)))
    (when (seq-some (lambda (key) (plist-member changes key)) keys)
      (setq dirty (seq-some (lambda (key) (> (or (plist-get changes key) 0) 0)) keys)))
    (string-join
     (delq nil
           (list (when (and ahead (> ahead 0))
                   (propertize (format "↑%d" ahead) 'face 'bndos-task-view-ahead))
                 (when (and behind (> behind 0))
                   (propertize (format "↓%d" behind) 'face 'bndos-task-view-behind))
                 (cond ((and dirty (not (eq dirty :false))) (propertize "dirty" 'face 'bndos-task-view-dirty))
                       ((or (eq dirty :false) (seq-some (lambda (key) (plist-member changes key)) keys))
                        (propertize "clean" 'face 'bndos-task-view-clean)))))
     " ")))

(defun bndos-task--view-time (time)
  (when (and time (not (string-empty-p time)))
    (condition-case nil
        (let* ((date (date-to-time time))
               (today (equal (format-time-string "%F" date)
                             (format-time-string "%F"))))
          (format-time-string (if today "%H:%M" "%b %d") date))
      (error nil))))

(defun bndos-task--harness-label (harness)
  (pcase harness
    ((or "codex" "codex-acp") "Codex")
    ("claude-agent-acp" "Claude")
    (_ harness)))

(defun bndos-task--session-display (session task &optional branch-state)
  "Return SESSION's harness ID, display name, status chip and activity."
  (let ((harness (or (plist-get session :harness) (plist-get task :agent))))
    (list harness
          (bndos-task--harness-label harness)
          (let ((state (bndos-task--row-state session task)))
            (if (and branch-state (not (equal state "merged")))
                (cons (if (equal branch-state "kept") "Kept" "Deleted") 'bndos-task-view-idle)
              (bndos-task--chip state)))
          (or (plist-get session :last_turn_ended_at) (plist-get session :updated_at)
              (plist-get task :last_turn_ended_at) (plist-get task :prompted_at))
          (or (bndos-task-get session :pending :tool_call :title)
              (plist-get session :state_reason) (plist-get task :state_reason)
              (plist-get session :note)))))

(defun bndos-task--row-fields (session &optional row)
  (let* ((task (bndos-task-get row :record :scindo))
         (title (or (plist-get session :title) (plist-get task :title) (plist-get session :id)))
         (model (plist-get session :model))
         (branch-state (and (plist-get row :missing) (plist-get row :branch-state))))
    (pcase-let ((`(,_ ,agent ,chip ,activity ,reason)
                 (bndos-task--session-display session task branch-state)))
      (list title agent chip activity (bndos-task--git-changes task) (bndos-task--access session task)
            (or (plist-get session :last_message) (plist-get task :last_message)
                (plist-get session :last_tool) (plist-get task :last_tool))
            (or reason
                (and (eq (cdr chip) 'bndos-task-view-waiting)
                     (cl-loop for (_canvas entries) on (plist-get session :canvases) by #'cddr
                              thereis (cl-loop for entry in entries
                                               when (and (plist-get entry :question_id)
                                                         (not (plist-member entry :answer))
                                                         (not (plist-get entry :withdrawn_at)))
                                               return (bndos-task-get entry :component :title)))))
            model))))

(defun bndos-task--latest-output (events)
  "Collect the latest contiguous agent message from transcript EVENTS."
  (let (chunks)
    (catch 'message-start
      (dolist (event (reverse events))
        (let ((update (plist-get event :update))
              (permission (bndos-task-agent-permission-line event)))
          (cond
           ((equal (plist-get update :sessionUpdate) "agent_message_chunk")
            (when-let* ((text (bndos-task-get update :content :text)))
              (push text chunks)))
           (permission
            (unless chunks (push permission chunks))
            (throw 'message-start nil))
           ((and chunks (or update (equal (plist-get event :type) "prompt_started")))
            (throw 'message-start nil))))))
    (when chunks (string-join chunks))))

(defun bndos-task--fetch-row-output (key)
  ;; A compact feed can omit agent text. Read a recent transcript tail only
  ;; on hover so output chunks never trigger dashboard renders.
  (let* ((buffer (current-buffer))
         (path (concat "/v1/sessions/" (bndos-task-api-segment (car key)))))
    (setq bndos-task--hover-output (cons key nil))
    (bndos-task-api-request
     "GET" path nil
     :callback
     (lambda (session _problem)
       (when-let* (((buffer-live-p buffer))
                   ((equal key (car (buffer-local-value 'bndos-task--hover-output buffer))))
                   (cursor (plist-get session :cursor))
                   ((> cursor 0)))
         (bndos-task-api-request
          "GET" (format "%s/transcript?after=%d" path (max 0 (- cursor 32))) nil :native 'ndjson
          :callback
          (lambda (events _problem)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (when (equal key (car bndos-task--hover-output))
                  (setcdr bndos-task--hover-output (bndos-task--latest-output events))))))))))))

(defun bndos-task--help-echo (window object position)
  (when (and (bufferp object) (integer-or-marker-p position))
    (with-current-buffer (if (window-live-p window) (window-buffer window) object)
      (pcase-let* ((`(,id ,activity ,message ,summary) (get-text-property position 'bndos-task-row-help))
                   (key (and id (list id activity))))
        (let ((latest (and id (bndos-task-activity-text id))))
          (when (and key (not message) (not latest)
                     (not (equal key (car bndos-task--hover-output))))
            (bndos-task--fetch-row-output key))
          (if-let* ((output (or latest (and (equal key (car bndos-task--hover-output))
                                             (cdr bndos-task--hover-output)))))
              (concat summary "\n" output)
            summary))))))


(defun bndos-task--message-text (message)
  (cond ((stringp message) message)
        ((listp message) (or (plist-get message :text) (plist-get message :title)))))

(defun bndos-task--state-pill (label face)
  (let ((pill-face (pcase face
                     ('bndos-task-view-working 'bndos-task-view-working-pill)
                     ('bndos-task-view-waiting 'bndos-task-view-waiting)
                     ('bndos-task-view-failed 'bndos-task-view-failed-pill)
                     ('bndos-task-view-limited 'bndos-task-view-limited-pill)
                     ('bndos-task-view-done 'bndos-task-view-done-pill)
                     (_ (if (equal label "No agent") 'bndos-task-view-no-agent-pill
                          'bndos-task-view-idle-pill)))))
    (propertize (bndos-task--pad-cell (concat " " label) bndos-task--state-pill-width)
                'face pill-face
                'bndos-task-clock (and (eq face 'bndos-task-view-working) 'pulse))))

(defun bndos-task--row-help (branch id fields)
  (pcase-let ((`(,subject ,agent ,_ ,activity ,changes ,permission ,message ,reason ,model) fields))
    (let ((text (bndos-task--message-text message))
          (limit (and permission (text-property-not-all 0 (length permission)
                                                        'bndos-task-limit-help nil permission))))
      (list id activity text
            (string-join
             (delq nil (list branch (and subject id (format "%s [%s]" subject id))
                             (unless id subject) (unless subject id)
                             (when (or agent model) (string-join (delq nil (list agent model)) " · "))
                             text (unless (equal text reason) reason) activity
                             (and permission (substring-no-properties permission))
                             (and limit (get-text-property limit 'bndos-task-limit-help permission))
                             (and changes (substring-no-properties (bndos-task--git-text changes)))))
             "\n")))))

(defun bndos-task--row-text (widths lead fields &optional id standalone)
  (pcase-let* ((`(,_name ,title ,harness ,state ,git ,latest ,gap) widths)
               (`(,subject ,agent (,label . ,face) ,activity ,changes ,permission ,message ,reason ,_) fields)
               (separator (make-string gap ?\s))
               (quiet (not (or id agent)))
               (status (concat (bndos-task--state-pill label face)
                               (when permission (concat " " permission))))
               (time (and activity (ignore-errors (float-time (date-to-time activity)))))
               (git-text (and changes (bndos-task--git-text changes)))
               (working (eq face 'bndos-task-view-working))
               (output (pcase face
                         ('bndos-task-view-failed (or reason (bndos-task--message-text message)))
                         ('bndos-task-view-waiting (or reason (bndos-task--message-text message)))
                         ('bndos-task-view-working (or (bndos-task--message-text message) reason)))))
    (concat lead
            (when title (concat separator (bndos-task--cell-text (unless standalone subject) title)))
            (when harness (concat separator (bndos-task--cell-text agent harness 'bndos-task-view-idle)))
            separator (bndos-task--pad-cell status state)
            (when git
              (concat separator
                      (let ((text (truncate-string-to-width (or git-text "") git)))
                        (if quiet (propertize (bndos-task--pad-cell text git) 'face 'bndos-task-view-idle)
                          (bndos-task--pad-cell text git)))))
            separator
            (if time (propertize "    " 'bndos-task-clock time)
              (bndos-task--cell-text nil 4))
            (when latest
              (cond
               ((and working id (not (bndos-task--message-text message)))
                (let ((preview (and output (bndos-task-view-line output))))
                  (concat separator
                          (propertize (if (and preview (not (string-empty-p preview)))
                                          (truncate-string-to-width preview latest nil nil t)
                                        " ")
                                      'face 'bndos-task-view-idle
                                      'bndos-task-latest (cons id latest)))))
               (output
                (concat separator
                        (propertize (truncate-string-to-width (bndos-task-view-line output) latest nil nil t)
                                    'face 'bndos-task-view-idle))))))))

(defun bndos-task--view-task (row prefix continuation widths repo &optional earlier)
  (let* ((key (plist-get row :key))
         (branch (bndos-task--row-branch row))
         (session (bndos-task-get row :record :scindo :session))
         (session-id (plist-get session :id))
         (columns (bndos-task--row-fields session row))
         (parents (if earlier
                      `((bndos-earlier . ,repo) (bndos-project . ,repo))
                    `((bndos-project . ,repo))))
         (folded (bndos-task--folded-p 'bndos-task key parents t))
         (details (unless folded (bndos-task--details row)))
         (fields (list widths prefix continuation earlier folded details branch session-id columns))
         (cached (and bndos-task--rendered-rows (gethash key bndos-task--rendered-rows)))
         (entry
          (if (equal fields (car cached))
              cached
            (cons fields
                  (vui-fragment
                   (bndos-task--section-heading
                    (if earlier 3 2) 'bndos-task key folded
                    (bndos-task--row-text
                     widths
                     (bndos-task--pad-cell
                      (concat (propertize prefix 'face 'shadow)
                              (propertize (bndos-task-view-line branch) 'face
                                          (if (or earlier (not (or session-id (nth 1 columns))))
                                              'bndos-task-view-idle 'bndos-task-view-branch)))
                      (car widths))
                     columns session-id)
                    nil 'bndos-task-key key 'bndos-task-bound-session-id session-id
                    'bndos-task-row-help (bndos-task--row-help branch session-id columns)
                    :help-echo #'bndos-task--help-echo)
                   (vui-newline)
                   (cl-loop for (label . value) in details
                            unless (equal value "")
                            collect (vui-fragment
                                     (vui-text continuation :face 'shadow)
                                     (vui-text (format "   %-10s " label) :face 'shadow)
                                     (vui-text (bndos-task-view-line value)) (vui-newline))))))))
    (when bndos-task--next-rendered-rows
      (puthash key entry bndos-task--next-rendered-rows))
    (vui-fragment
     (cdr entry)
     (unless earlier
       (bndos-task--view-children session-id widths (concat continuation "   ") 2 key)))))

(defun bndos-task--view-children (parent widths indent depth task)
  (when parent
    (let ((children (copy-sequence (cdr (assoc parent bndos-task--children-by-parent)))))
      (cl-loop while children
               for child = (pop children)
               collect
               (bndos-task--view-session child widths
                                         (concat indent (if children "├─ " "└─ "))
                                         depth task
                                         (concat indent (if children "│  " "   ")))))))

(defun bndos-task--view-session (session widths &optional prefix depth task child-indent)
  (let* ((id (plist-get session :id))
         (key (cons 'session id))
         (inputs (list session widths prefix depth task))
         (cached (and bndos-task--rendered-rows (gethash key bndos-task--rendered-rows)))
         (entry
          (if (equal inputs (car cached))
              cached
            (let* ((cwd (plist-get session :cwd))
                   (fields (bndos-task--row-fields session))
                   (name (or (car fields) (file-name-nondirectory (directory-file-name cwd))))
                   (lead (bndos-task--pad-cell
                          (concat (propertize (or prefix "    ") 'face 'shadow)
                                  (propertize (bndos-task-view-line name) 'face 'bndos-task-view-branch))
                          (car widths))))
              (cons inputs
                    (bndos-task--section-heading
                     (or depth 2) 'bndos-session id nil
                     (bndos-task--row-text widths lead fields id t) nil
                     'bndos-task-session (list :id id :cwd cwd)
                     'bndos-task-review-parent task
                     'bndos-task-session-id id
                     'bndos-task-row-help (bndos-task--row-help cwd id fields)
                     :help-echo #'bndos-task--help-echo))))))
    (when bndos-task--next-rendered-rows
      (puthash key entry bndos-task--next-rendered-rows))
    (vui-fragment
     (cdr entry)
     (vui-newline)
     (unless bndos-task--dashboard-view
       (bndos-task--view-children id widths (or child-indent "       ") (or depth 2) task)))))

(defun bndos-task--branch-less-p (a b)
  (if bndos-task--reverse-sort (string< b a) (string< a b)))

(defun bndos-task--row-less-p (a b)
  (bndos-task--branch-less-p (bndos-task--row-branch a) (bndos-task--row-branch b)))

(defun bndos-task--project-row (repo)
  (cl-loop for group in bndos-task--view-snapshot
           for project = (plist-get group :project)
           when (equal repo (file-name-as-directory (plist-get project :repo)))
           return project))

(defun bndos-task--project-chips (rows sessions)
  (let ((counts (make-hash-table :test #'eq))
        (seen (make-hash-table :test #'equal)))
    (cl-labels ((count-session
                 (session &optional task)
                 (let ((id (or (plist-get session :id) (plist-get task :session_id))))
                   (unless (and id (gethash id seen))
                     (let ((face (cdr (bndos-task--chip (bndos-task--row-state session task)))))
                       (cl-incf (gethash face counts 0)))
                     (when id
                       (puthash id t seen)
                       (dolist (child (cdr (assoc id bndos-task--children-by-parent)))
                         (count-session child)))))))
      (dolist (row rows)
        (let ((task (bndos-task-get row :record :scindo)))
          (count-session (plist-get task :session) task)))
      (mapc #'count-session sessions))
    (cl-loop for (face label) in '((bndos-task-view-waiting "waiting")
                                  (bndos-task-view-working "working")
                                  (bndos-task-view-failed "failed")
                                  (bndos-task-view-limited "limited")
                                  (bndos-task-view-done "done"))
             for count = (gethash face counts 0)
             when (> count 0)
             collect (vui-text (format " %d %s " count label) :face face))))

(defun bndos-task--view-project (repo all sessions widths &optional scoped attention)
  "Render the branch tree and standalone SESSIONS for REPO."
  (let* ((rows (seq-remove (lambda (row) (plist-get row :earlier)) all))
         (project (bndos-task--project-row repo))
         (page (gethash repo bndos-task--earlier-pages))
         (earlier (if (plist-member project :earlier_count)
                      (seq-remove (lambda (row) (seq-some (lambda (active)
                                                           (equal (plist-get row :key) (plist-get active :key)))
                                                         rows))
                                  (plist-get page :rows))
                    (seq-filter (lambda (row) (plist-get row :earlier)) all)))
         (earlier-count (or (plist-get project :earlier_count) (length earlier)))
         (shown-earlier (and (not bndos-task--hide-gone) (> earlier-count 0) earlier-count))
         (active (+ (length rows) (length sessions)))
         (folded (bndos-task--folded-p 'bndos-project repo nil (and (not scoped) (zerop active)))))
    (vui-fragment
     (bndos-task--section-heading 1 'bndos-project repo folded
                                 (concat "  " (file-name-nondirectory (directory-file-name repo)))
                                 (if scoped 'bndos-task-view-title 'bndos-task-view-heading)
                                 :help-echo repo)
     (when-let* ((limit (cdr (gethash repo bndos-task--permission-limits)))
                 ((not (equal limit "guarded"))))
       (vui-text (format "  %s limit" (capitalize limit))
         :face (if (equal limit "full") 'bndos-task-view-full-access 'bndos-task-view-idle)
         :help-echo "Effective project permission limit"))
     (when (> active 0)
       (vui-text (format "  %d active" active) :face 'bndos-task-view-idle))
     (when-let* ((chips (bndos-task--project-chips rows sessions)))
       (vui-fragment (vui-space 1) chips))
     (when (and (zerop active) shown-earlier)
       (vui-text (format "  %d earlier" shown-earlier) :face 'bndos-task-view-idle))
     (vui-newline)
     (unless folded
       (vui-fragment
        (when scoped
          (vui-fragment (vui-newline) (bndos-task--view-attention attention repo)))
        (bndos-task--view-project-body repo rows earlier sessions shown-earlier widths
                                      (and (plist-member project :earlier_count) page))))
     (vui-newline))))

(defun bndos-task--view-project-body (repo rows earlier sessions shown-earlier widths page)
  (let* ((branches (mapcar #'bndos-task--row-branch rows))
         (earlier-branches (mapcar #'bndos-task--row-branch earlier))
         (hidden-parents
          (delete-dups
           (append earlier-branches
                   (cl-loop for row in rows
                            when (plist-get (bndos-task--row-topology row) :parent_task_id)
                            collect (bndos-task--row-parent row)))))
         (by-parent (seq-group-by #'bndos-task--row-parent rows))
         (bases (sort (seq-remove (lambda (base) (or (null base) (member base branches)))
                                  (mapcar #'car by-parent))
                      #'bndos-task--branch-less-p))
         seen)
    (cl-labels ((tree (parent indent &optional roots)
                  (let ((kids (sort (copy-sequence (cdr (assoc parent by-parent)))
                                    #'bndos-task--row-less-p)))
                    (cl-loop while kids
                             for row = (pop kids)
                             unless (memq row seen)
                             collect
                             (let ((continuation (concat indent (if kids "│  " "   "))))
                               (push row seen)
                               (vui-fragment
                                (bndos-task--view-task row (if roots indent (concat indent (if kids "├─ " "└─ ")))
                                                       (if roots (concat indent "   ") continuation)
                                                       widths repo)
                                (tree (bndos-task--row-branch row) (if roots indent continuation))))))))
      (vui-fragment
       (cl-loop for base in bases
                collect (vui-fragment
                         (vui-text (concat "    " base
                                                  (if (member base hidden-parents) " (earlier)" ""))
                           :face 'shadow)
                         (vui-newline) (tree base "    ")))
       (when (assoc nil by-parent)
         (if (hash-table-p bndos-task--view-source)
             (tree nil "    " t)
           (vui-fragment (vui-text "    No recorded parent" :face 'shadow)
                         (vui-newline) (tree nil "    "))))
       ;; Keep every task reachable even if its recorded parents form a cycle.
       (cl-loop for row in (sort rows #'bndos-task--row-less-p)
                unless (memq row seen)
                collect (bndos-task--view-task row "    ? " "      " widths repo))
       (when (and rows sessions) (vui-newline))
       (mapcar (lambda (session) (bndos-task--view-session session widths)) sessions)
       (when shown-earlier
         (let ((folded (bndos-task--folded-p 'bndos-earlier repo
                                            `((bndos-project . ,repo)) t)))
           (vui-fragment
            (bndos-task--section-heading 2 'bndos-earlier repo folded
                                        (format "    %d earlier" shown-earlier) 'shadow)
            (vui-newline)
            (unless folded
              (vui-fragment
               (cl-loop for row in (sort (copy-sequence earlier) #'bndos-task--row-less-p)
                        collect (bndos-task--view-task row "      " "      " widths repo t))
               (cond
                ((plist-get page :loading) (vui-text "      Loading earlier tasks…" :face 'shadow))
                ((plist-get page :problem)
                 (vui-fragment (vui-text (concat "      " (plist-get page :problem)) :face 'warning)
                               (vui-newline) (vui-space 6)
                               (bndos-task-view--button "Retry"
                                (lambda () (bndos-task--fetch-earlier repo (plist-get page :next))))))
                ((plist-get page :next)
                 (vui-fragment (vui-space 6)
                               (bndos-task-view--button "Load more earlier tasks"
                                (lambda () (bndos-task--fetch-earlier repo t)))))
                ((and (hash-table-p bndos-task--view-source) (not page))
                 (vui-text "      Loading earlier tasks…" :face 'shadow)))
               (when (hash-table-p bndos-task--view-source) (vui-newline)))))))))))

(defun bndos-task--column-headings (widths)
  (pcase-let ((`(,name ,session ,agent ,state ,git ,latest ,gap) widths))
    (let ((separator (make-string gap ?\s)))
      (propertize
       (concat (bndos-task--pad-cell "    Task / session" name)
               (when session (concat separator (bndos-task--pad-cell "Session" session)))
               (when agent (concat separator (bndos-task--pad-cell "Agent" agent)))
               separator (bndos-task--pad-cell "State" state)
               (when git (concat separator (bndos-task--pad-cell "Git" git)))
               separator (bndos-task--pad-cell "Age" 4)
               (when latest (concat separator "Latest")))
       'face 'bndos-task-view-column-heading))))

(defun bndos-task--session-in-project-p (session repo)
  ;; Scindo returns canonical paths. Walking the filesystem to compare them
  ;; here is too expensive on every snapshot, especially for gone worktrees.
  (let ((cwd (file-name-as-directory (plist-get session :cwd))))
    (or (null repo)
        (string-prefix-p repo cwd)
        (seq-some (lambda (row)
                    (let ((record (plist-get row :record)))
                      (and (not (plist-get row :missing))
                           (equal repo (bndos-task-get record :repo :main-path))
                           (when-let* ((path (bndos-task-get record :worktree :path)))
                             (string-prefix-p path cwd)))))
                  bndos-task--rows))))

(defun bndos-task--update-visible-sessions ()
  "Recompute standalone sessions for this dashboard and return whether they changed."
  (let* ((compact (hash-table-p bndos-task--view-source))
         (bound (unless compact
                  (cl-loop for group in (append bndos-task--view-snapshot
                                               (bndos-task-dashboard-data-groups bndos-task--snapshot)) append
                           (mapcar (lambda (task) (plist-get task :session_id)) (plist-get group :tasks)))))
         (repo (or bndos-task--project bndos-task--filter-project))
         (visible (seq-remove (lambda (session)
                                (or (if compact (not (plist-get session :standalone))
                                      (member (plist-get session :id) bound))
                                    (not (bndos-task--session-in-project-p session repo))))
                              (if compact bndos-task--view-sessions bndos-task--sessions))))
    (unless (equal visible bndos-task--visible-sessions)
      (setq bndos-task--visible-sessions visible)
      t)))

(defun bndos-task--save-position (position)
  (save-excursion
    (goto-char position)
    (when-let* ((section (magit-section-at)))
      (cons section (magit-section-get-relative-position section)))))

(defun bndos-task--restore-position (saved)
  (save-excursion
    (goto-char (point-min))
    (when saved
      (apply #'magit-section-goto-successor saved)
      ;; If the task moved into a folded section, leave point on its heading.
      (let ((section (magit-section-at)))
        (while (and section (invisible-p (point)))
          (setq section (oref section parent))
          (when section (goto-char (oref section start))))))
    (point)))

(defun bndos-task--column-widths (width rows sessions)
  (let ((subject 0) (harness 0) (git 0) (state bndos-task--state-pill-width)
        (gap (if (< width 84) 1 2)))
    (dolist (row rows)
      (let* ((task (bndos-task-get row :record :scindo))
             (session (plist-get task :session))
             (changes (bndos-task--git-changes task)))
        (setq subject (max subject (string-width (or (plist-get session :title) (plist-get task :title) "")))
              harness (max harness (string-width
                                    (or (bndos-task--harness-label
                                         (or (plist-get session :harness) (plist-get task :agent))) "")))
              state (max state (bndos-task--state-width session task))
              git (max git (if changes (string-width (bndos-task--git-text changes)) 0)))))
    (dolist (session sessions)
      (setq harness (max harness (string-width (or (bndos-task--harness-label (plist-get session :harness)) "")))
            state (max state (bndos-task--state-width session nil))))
    (let* ((name (max 18 (min 36 (- width state 27))))
           (git-width (when (> git 0) (min (if (< width 76) 12 15) (max 3 git))))
           (room (- width name state 4 (* 2 gap) (if git-width (+ git-width gap) 0)))
           (agent (when (and (> harness 0) (>= room 14)) (min 10 (max 5 harness))))
           (free (- room (if agent (+ agent gap) 0)))
           (session (when (and (> subject 0) (>= free 12)) (min 24 (max 7 subject) (- free gap 4))))
           (latest (- free (if session (+ session gap) 0) gap)))
      (list name session agent state git-width (when (>= latest 6) latest) gap))))

(defun bndos-task--history-parts (width)
  (let* ((sessions (sort (copy-sequence bndos-task--view-sessions)
                        (lambda (a b)
                          (string> (plist-get a :updated_at) (plist-get b :updated_at)))))
         (widths (bndos-task--column-widths width nil sessions)))
    (setq bndos-task--planned-header (bndos-task--column-headings widths))
    (list (cons 'history
                (vui-fragment
                 (vui-newline)
                 (vui-text (if (equal bndos-task--dashboard-view "trash")
                               "  Trash" "  Archived sessions") :face 'bndos-task-view-title)
                 (vui-newline) (vui-newline)
                 (if sessions
                     (mapcar (lambda (session) (bndos-task--view-session session widths)) sessions)
                   (vui-text "  No sessions here." :face 'shadow))
                 (vui-newline))))))

(defun bndos-task--view-parts (width)
  (if bndos-task--dashboard-view
      (bndos-task--history-parts width)
    (bndos-task--active-parts width)))

(defun bndos-task--view-attention (attention &optional repo)
  (when attention
    (let ((folded (bndos-task--folded-p 'bndos-attention nil
                                       (when repo `((bndos-project . ,repo))) nil)))
      (vui-fragment
       (bndos-task--section-heading (if repo 2 1) 'bndos-attention nil folded
                                   (format "  Needs you (%d) " (length attention))
                                   'bndos-task-view-waiting)
       (vui-newline) (if folded (vui-newline) attention)))))

(defun bndos-task--toggle-quiet-project (repo)
  (if (member repo bndos-task--open-quiet-projects)
      (setq bndos-task--open-quiet-projects (delete repo bndos-task--open-quiet-projects))
    (push repo bndos-task--open-quiet-projects)
    (dolist (id (list `((bndos-project . ,repo) (bndos-task-root))
                      `((bndos-earlier . ,repo) (bndos-project . ,repo) (bndos-task-root))))
      (setf (alist-get id magit-section-visibility-cache nil nil #'equal) 'show)))
  (bndos-task--print))

(defun bndos-task--view-quiet (quiet)
  (vui-fragment
   (bndos-task--section-heading 1 'bndos-quiet nil nil "  Quiet: " 'bndos-task-view-idle)
   (cl-loop for (repo . count) in quiet
            for first = t then nil
            collect (vui-fragment
                     (unless first (vui-text " · " :face 'bndos-task-view-idle))
                     (vui-button (propertize (file-name-nondirectory (directory-file-name repo))
                                            'bndos-task-quiet-project repo)
                       :no-decoration t :face 'bndos-task-view-quiet-button
                       :on-click (lambda () (bndos-task--toggle-quiet-project repo))
                       :help-echo (format "Show or hide %d earlier tasks" count))
                     (vui-text (format " %d" count) :face 'bndos-task-view-idle)))
   (vui-newline)))

(defun bndos-task--active-parts (width)
  (let* ((bndos-task-view-width width)
         (repo (or bndos-task--project bndos-task--filter-project))
         (groups (seq-group-by (lambda (row) (bndos-task-get row :record :repo :main-path))
                               bndos-task--rows))
         (projects (if repo (list repo)
                     (sort (mapcar (lambda (group)
                                     (file-name-as-directory (bndos-task-get group :project :repo)))
                                   bndos-task--view-snapshot) #'string<)))
         (rows (if repo (cdr (assoc repo groups)) bndos-task--rows))
         (live (seq-remove (lambda (row) (plist-get row :earlier)) rows))
         (session-ids (mapcar (lambda (row) (bndos-task-get row :record :scindo :session_id)) live))
         (bndos-task--children-by-parent
          (seq-group-by
           (lambda (session) (plist-get session :parent_session_id))
           (seq-uniq (append (seq-filter (lambda (session) (plist-get session :parent_session_id))
                                         bndos-task--view-sessions)
                             bndos-task--global-children)
                     (lambda (a b) (equal (plist-get a :id) (plist-get b :id))))))
         (visible-ids (make-hash-table :test #'equal))
         (roots
          (progn
            (dolist (id (append session-ids (mapcar (lambda (session) (plist-get session :id))
                                                    bndos-task--visible-sessions)))
              (when id (puthash id t visible-ids)))
            (cl-labels ((visit (id)
                          (dolist (child (cdr (assoc id bndos-task--children-by-parent)))
                            (let ((child-id (plist-get child :id)))
                              (unless (gethash child-id visible-ids)
                                (puthash child-id t visible-ids)
                                (visit child-id))))))
              (maphash (lambda (id _) (visit id)) (copy-hash-table visible-ids)))
            (seq-remove (lambda (session)
                          (gethash (plist-get session :parent_session_id) visible-ids))
                        bndos-task--visible-sessions)))
         ;; Prefer the most specific checkout when registered projects are nested.
         (by-specificity (sort (copy-sequence projects)
                               (lambda (a b) (> (length a) (length b)))))
         (sessions (seq-group-by
                    (lambda (session)
                      (seq-find (lambda (project) (bndos-task--session-in-project-p session project))
                                by-specificity))
                    roots))
         (standalone (cdr (assoc nil sessions)))
         (attention
          (append (cl-loop for row in live
                           for session = (bndos-task-get row :record :scindo :session)
                           when (or (plist-get session :pending) (plist-get session :canvases))
                           append
                           (bndos-task-view-attention session (bndos-task--row-branch row)
                                                      (bndos-task-get row :record :repo :project)))
                  (cl-loop for session in (if (hash-table-p bndos-task--view-source)
                                              bndos-task--view-sessions bndos-task--visible-sessions)
                           when (and (not (member (plist-get session :id) session-ids))
                                     (or (null repo) (bndos-task--session-in-project-p session repo))
                                     (or (plist-get session :pending) (plist-get session :canvases)))
                           append (bndos-task-view-attention
                                   session (plist-get session :id)
                                   (if-let* ((project (seq-find
                                                       (lambda (path) (bndos-task--session-in-project-p session path))
                                                       by-specificity)))
                                       (file-name-nondirectory (directory-file-name project))
                                     (file-name-nondirectory (directory-file-name (plist-get session :cwd))))))))
         (widths (bndos-task--column-widths
                  width rows (append bndos-task--view-sessions bndos-task--global-children
                                     bndos-task--visible-sessions)))
         (quiet
          (unless (or repo bndos-task--hide-gone)
            (cl-loop for project in projects
                     for group = (cdr (assoc project groups))
                     for count = (or (plist-get (bndos-task--project-row project) :earlier_count)
                                     (cl-count-if (lambda (row) (plist-get row :earlier)) group))
                     when (and (> count 0) (not (cdr (assoc project sessions)))
                               (seq-every-p (lambda (row) (plist-get row :earlier)) group))
                     collect (cons project count)))))
    (setq bndos-task--planned-header (bndos-task--column-headings widths))
    (append
     (unless repo
       (list (cons 'header
                   (vui-fragment
                    (vui-newline)
                    (vui-text "  All projects" :face 'bndos-task-view-title)
                    (vui-newline) (vui-newline)
                    (bndos-task--view-attention attention)))))
     (cl-loop for project in projects
              for tasks = (cdr (assoc project groups))
              for agents = (cdr (assoc project sessions))
              when (and (not (assoc project quiet)) (or repo tasks agents))
              collect (cons project (bndos-task--view-project project tasks agents widths repo attention)))
     (when standalone
       (let ((folded (bndos-task--folded-p 'bndos-sessions nil nil nil)))
         (list (cons 'standalone
                     (vui-fragment
                      (bndos-task--section-heading 1 'bndos-sessions nil folded "  Standalone sessions"
                                                  'bndos-task-view-heading)
                      (vui-newline)
                      (unless folded
                        (mapcar (lambda (session) (bndos-task--view-session session widths))
                                standalone))
                      (vui-newline))))))
     (when quiet
       (cons (cons 'quiet (bndos-task--view-quiet quiet))
             (cl-loop for (project . _) in quiet
                      when (member project bndos-task--open-quiet-projects)
                      collect (cons project (bndos-task--view-project project (cdr (assoc project groups))
                                                                     nil widths)))))
     (unless (or rows bndos-task--visible-sessions quiet
                 (seq-some (lambda (project)
                             (> (or (plist-get (bndos-task--project-row project) :earlier_count) 0) 0))
                           projects))
       (list (cons 'empty
                   (vui-fragment
                    (vui-text "  No tasks yet" :face 'bold) (vui-newline)
                    (vui-text "  Press + to start a task." :face 'bndos-task-view-idle)
                    (vui-newline))))))))

(vui-defcomponent bndos-task-view (tree)
  :render tree)

(defun bndos-task--view-fontify ()
  ;; Magit's font-lock clears the face property on redisplay. Preserve the
  ;; faces rendered by VUI using the same property as Magit's own faces.
  (cl-loop for pos = (point-min) then next
           while (< pos (point-max))
           for next = (next-single-property-change pos 'face nil (point-max))
           for face = (or (get-text-property pos 'face)
                          (when (button-at pos) 'bndos-task-view-action))
           when (and face (text-property-not-all pos next 'font-lock-face face))
           do (put-text-property pos next 'font-lock-face face)))

(defun bndos-task--view-sections ()
  "Attach the folding and navigation tree to the rendered VUI headings."
  (let ((magit-section-insert-in-reverse t)
        (sections
         (cl-loop for pos = (point-min) then (next-single-property-change
                                             pos 'bndos-task-view-section nil (point-max))
                  while (< pos (point-max))
                  for spec = (get-text-property pos 'bndos-task-view-section)
                  when spec collect (cons pos spec))))
    (cl-labels ((children (depth)
                  (while (and sections (> (nth 1 (car sections)) depth))
                    (pcase-let ((`(,pos ,level ,type ,value ,folded) (pop sections)))
                      (goto-char pos)
                      (magit-insert-section ((eval type) value folded :washer (and folded #'ignore))
                        (forward-line 1)
                        (unless (eq type 'bndos-session) (magit-insert-heading))
                        (children level)
                        (goto-char (or (caar sections) (point-max))))))))
      (goto-char (point-min))
      (magit-insert-section (bndos-task-root)
        (children 0)
        (goto-char (point-max))))))

(defun bndos-task--current-view-width ()
  (window-body-width (or (get-buffer-window (current-buffer) t) (selected-window))))

(defun bndos-task--resize-view ()
  (cond ((or bndos-task--fold-dirty
             (and bndos-task--view-instances
                  (not (equal bndos-task--view-width (bndos-task--current-view-width)))))
         (bndos-task--schedule-view t))
        (bndos-task--view-dirty (bndos-task--schedule-view))))

(defun bndos-task--age (time now)
  "Return the relative age of TIME and its next change, measured at NOW."
  (let* ((age (max 0 (- now time)))
         (unit (cond ((< age 3600) '(60 . "m"))
                     ((< age 86400) '(3600 . "h"))
                     ((< age 604800) '(86400 . "d"))
                     (t '(604800 . "w"))))
         (count (floor age (car unit))))
    (cons (if (zerop count) "now" (format "%d%s" count (cdr unit)))
          (+ time (* (1+ count) (car unit))))))

(defun bndos-task--cancel-clock ()
  (when bndos-task--clock-timer
    (cancel-timer bndos-task--clock-timer)
    (setq bndos-task--clock-timer nil)))

(defun bndos-task--clock-window-change (_window)
  (bndos-task--refresh-clock)
  (bndos-task-activity-sync))

(defun bndos-task--refresh-clock (&optional buffer)
  "Update visible clocks and schedule their next change without repainting rows."
  (when-let* ((target (or buffer (current-buffer)))
              ((buffer-live-p target)))
    (with-current-buffer target
      (bndos-task--cancel-clock)
      (when (get-buffer-window target 'visible)
        (let* ((now (float-time))
               (phase (floor now 0.8))
               deadline)
          (with-silent-modifications
            (cl-loop for pos = (point-min) then end
                     while (< pos (point-max))
                     for end = (next-single-property-change pos 'bndos-task-clock nil (point-max))
                     for value = (get-text-property pos 'bndos-task-clock)
                     when (and value (not (invisible-p pos)))
                     do
                     (pcase-let* ((`(,text . ,next)
                                   (if (eq value 'pulse)
                                       (cons (propertize (buffer-substring-no-properties pos end) 'face
                                                         (if (cl-evenp phase)
                                                             'bndos-task-view-working-pill
                                                           'bndos-task-view-working-pulse))
                                             (* (1+ phase) 0.8))
                                     (pcase-let ((`(,age . ,boundary) (bndos-task--age value now)))
                                       (cons (propertize (bndos-task--pad-cell age 4)
                                                         'face 'bndos-task-view-idle)
                                             boundary)))))
                       (unless (equal-including-properties text (get-text-property pos 'display))
                         (put-text-property pos end 'display text))
                       (setq deadline (if deadline (min deadline next) next)))))
          (when deadline
            (setq bndos-task--clock-timer
                  (run-at-time (max 0.05 (- deadline now)) nil
                               #'bndos-task--refresh-clock target))))))))

(defun bndos-task--update-footer ()
  (let* ((section (magit-current-section))
         (type (and section (oref section type)))
         (line (line-beginning-position))
         (standalone (get-text-property line 'bndos-task-session-id))
         (task (and (not standalone)
                    (or (and (eq type 'bndos-task) (oref section value))
                        (bndos-task--key-at-point-or-nil))))
         (bound (and task (bndos-task-get (bndos-task-store-peek task) :session :id)))
         (hints
          (cond
           ((button-at (point)) '(("RET" . "choose") ("C-c C-f" . "next action")))
           ((eq type 'bndos-project) '(("RET" . "open project") ("TAB" . "fold") ("+" . "start")))
           (task (append '(("RET" . "review") ("TAB" . "details"))
                         (if bound '(("v" . "agent") ("c" . "canvas")) '(("v" . "start agent")))
                         '(("K" . "stack"))))
           (standalone (append (if (get-text-property line 'bndos-task-review-parent)
                                   '(("RET" . "review") ("v" . "agent"))
                                 '(("RET" . "agent")))
                               '(("c" . "canvas") ("L" . "session"))))
           ((memq type '(bndos-earlier bndos-attention bndos-sessions)) '(("TAB" . "fold")))
           (bndos-task--dashboard-view '(("L" . "session")))
           (t '(("+" . "start"))))))
    (unless (equal hints bndos-task--footer-hints)
      (setq bndos-task--footer-hints hints)
      (force-mode-line-update))))

(defun bndos-task--footer ()
  (concat "  "
          (mapconcat (lambda (hint)
                       (concat (propertize (car hint) 'face 'bndos-task-view-key) " " (cdr hint)))
                     (append (or bndos-task--footer-hints '(("+" . "start")))
                             (list (cons (if (eq (key-binding (kbd "g r")) #'bndos/task-dashboard-refresh)
                                             "g r" "g")
                                         "refresh")))
                     "    ")))

(defun bndos-task--unmount-view ()
  (when bndos-task--view-instances
    (mapc #'vui-unmount bndos-task--view-instances)
    (setq bndos-task--view-instances nil)))

(defun bndos-task--stop-view ()
  (when bndos-task--view-timer (cancel-timer bndos-task--view-timer))
  (bndos-task--cancel-clock)
  (bndos-task-activity-stop)
  (bndos-task--unmount-view))

(defun bndos-task--update-delay ()
  (if bndos-task--last-update
      (max 0 (- (+ bndos-task--last-update 1.0) (float-time)))
    0))

(defun bndos-task--schedule-view (&optional immediate)
  (when (and immediate (not bndos-task--fold-dirty) bndos-task--view-timer)
    (cancel-timer bndos-task--view-timer)
    (setq bndos-task--view-timer nil))
  (if immediate
      (setq bndos-task--fold-dirty t)
    (setq bndos-task--view-dirty t))
  (unless bndos-task--view-timer
    (let ((delay (if immediate 0 (bndos-task--update-delay))))
      (setq bndos-task--view-timer
            (run-at-time delay nil #'bndos-task--update-view (current-buffer))))))

(defun bndos-task--update-view (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq bndos-task--view-timer nil)
      (when (or bndos-task--view-dirty bndos-task--fold-dirty)
        (if (bndos-task--input-busy-p)
            (setq bndos-task--view-timer
                  (run-at-time 0.1 nil #'bndos-task--update-view buffer))
          (if (and bndos-task--view-dirty (zerop (bndos-task--update-delay)))
              (bndos-task--flush-view t)
            (when bndos-task--fold-dirty
              (setq bndos-task--fold-dirty nil)
              (unless (bndos-task--print t)
                (bndos-task--schedule-view t)))
            (when bndos-task--view-dirty (bndos-task--schedule-view))))))))

(defun bndos-task--flush-view (&optional interruptible)
  (setq bndos-task--view-dirty nil
        bndos-task--fold-dirty nil)
  (when bndos-task--pending-snapshot
    (let ((snapshot (car bndos-task--pending-snapshot)))
      (setq bndos-task--pending-snapshot nil)
      (bndos-task--apply-view snapshot)))
  (bndos-task--update-visible-sessions)
  (let ((finished (bndos-task--print interruptible)))
    (setq bndos-task--last-update (float-time))
    (unless finished
      (bndos-task--schedule-view))))

(defun bndos-task--fetch-earlier (repo &optional more)
  (when-let* ((project (bndos-task--project-row repo))
              ((plist-member project :earlier_count))
              (id (plist-get project :id)))
    (let* ((buffer (current-buffer))
           (page (gethash repo bndos-task--earlier-pages))
           (cursor (and more (plist-get page :next))))
      (when (and (not (plist-get page :loading))
                 (if more cursor (or (not page) (plist-get page :problem))))
        (let ((request (list :loading t :rows (plist-get page :rows) :next cursor)))
          (puthash repo request bndos-task--earlier-pages)
          (bndos-task-api-request
           "GET" (bndos-task-dashboard-data-project-path
                  id (concat "/earlier" (when cursor (concat "?after=" (bndos-task-api-segment cursor)))))
           nil :callback
           (lambda (value problem)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when (and bndos-task--earlier-pages
                            (eq request (gethash repo bndos-task--earlier-pages)))
                   (puthash repo
                            (if problem
                                (list :rows (plist-get page :rows) :next cursor :problem problem)
                              (list :rows (seq-uniq
                                           (append (plist-get page :rows)
                                                   (mapcar (lambda (task)
                                                             (bndos-task--row
                                                              (bndos-task-dashboard-data-task task)))
                                                           (plist-get value :tasks)))
                                           (lambda (a b) (equal (plist-get a :key) (plist-get b :key))))
                                    :next (plist-get value :next_cursor)))
                            bndos-task--earlier-pages)
                   (bndos-task--schedule-view t)))))))))))

(defun bndos-task--fetch-details (key)
  (let ((task (bndos-task-store-peek key))
        (buffer (current-buffer)))
    (when (and (hash-table-p bndos-task--view-source) (not (plist-get task :compact)))
      (puthash key (list :task task) bndos-task--task-details))
    (when (and (plist-get task :compact) (not (gethash key bndos-task--task-details)))
      (let ((request (list :loading t)))
        (puthash key request bndos-task--task-details)
        (bndos-task-api-request
         "GET" (bndos-task-dashboard-data-detail-path task) nil
         :callback (lambda (value problem)
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (when (and bndos-task--task-details
                                    (eq request (gethash key bndos-task--task-details)))
                           (puthash key (list :task value :problem problem) bndos-task--task-details)
                           (bndos-task--schedule-view t))))))))))

(define-advice magit-section-cache-visibility (:after (&optional section) bndos-task-lazy-fold)
  (when (and section (derived-mode-p 'bndos-task-dashboard-mode)
             (memq (oref section type)
                   '(bndos-task bndos-earlier bndos-project bndos-attention bndos-sessions)))
    (pcase (oref section type)
      ('bndos-earlier
       (unless (oref section hidden) (bndos-task--fetch-earlier (oref section value))))
      ('bndos-task
       (if (oref section hidden)
           (remhash (oref section value) bndos-task--task-details)
         (bndos-task--fetch-details (oref section value)))))
    (bndos-task--schedule-view t)))

(defun bndos-task--print (&optional interruptible)
  "Render changed visible content while preserving folds and window positions."
  (let* ((width (bndos-task--current-view-width))
         (bndos-task--planned-header nil)
         (problem (if (bndos-task-api-outdated-p) bndos-task-api-outdated-message
                    bndos-task--problem))
         (bndos-task--next-rendered-rows (make-hash-table :test #'equal))
         ;; Planning can be interrupted by incoming input. Once a plan is
         ;; ready, commit it as one change so sections and text stay in sync.
         (parts (if interruptible
                    (while-no-input (bndos-task--view-parts width))
                  (bndos-task--view-parts width))))
    (when (and (consp parts) (not (and interruptible (input-pending-p))))
      (setq bndos-task--rendered-rows bndos-task--next-rendered-rows)
      (let ((header (if problem (propertize (concat " " problem) 'face 'warning)
                      bndos-task--planned-header)))
        (unless (equal-including-properties header header-line-format)
          (setq header-line-format header)))
      (unless (and bndos-task--view-instances
                   (equal-including-properties parts bndos-task--rendered-parts))
        (bndos-task--render parts))
      (setq bndos-task--view-width width)
      t)))

(defun bndos-task--render (parts)
  (let ((inhibit-read-only t)
        (vui-rerender-on-resize-default nil)
        (position (bndos-task--save-position (point)))
        (windows (cl-loop for window in (get-buffer-window-list (current-buffer) nil t)
                          collect (list window
                                        (bndos-task--save-position (window-point window))
                                        (bndos-task--save-position (window-start window))))))
    (if (and bndos-task--view-instances
             (equal (mapcar #'car parts) (mapcar #'car bndos-task--rendered-parts)))
        (cl-mapc (lambda (part old instance)
                   (unless (equal-including-properties part old)
                     (vui-update-props instance (list :tree (cdr part)))))
                 parts bndos-task--rendered-parts bndos-task--view-instances)
      (bndos-task--unmount-view)
      (erase-buffer)
      (setq bndos-task--view-instances
            (mapcar (lambda (part)
                      (vui-mount-inline (vui-component 'bndos-task-view :tree (cdr part))
                                        (point-max)))
                    parts)))
    (setq bndos-task--rendered-parts parts)
    (with-silent-modifications
      (remove-list-of-text-properties (point-min) (point-max) '(magit-section))
      (remove-overlays (point-min) (point-max) 'invisible t)
      (dolist (overlay (overlays-in (point-min) (point-max)))
        (when (overlay-get overlay 'magit-vis-indicator)
          (delete-overlay overlay)))
      (bndos-task--view-fontify)
      (bndos-task--view-sections)
      (magit-map-sections #'magit-section-maybe-update-visibility-indicator))
    (goto-char (bndos-task--restore-position position))
    (pcase-dolist (`(,window ,point ,start) windows)
      (set-window-point window (bndos-task--restore-position point))
      (set-window-start window (bndos-task--restore-position start) t))
    (set-buffer-modified-p nil))
  (when (hash-table-p bndos-task--view-source)
    (dolist (group (oref magit-root-section children))
      (when-let* ((earlier (seq-find (lambda (section) (eq (oref section type) 'bndos-earlier))
                                     (oref group children)))
                  ((not (oref earlier hidden)))
                  (repo (oref earlier value))
                  ((not (gethash repo bndos-task--earlier-pages))))
        (bndos-task--fetch-earlier repo))))
  (bndos-task--update-footer)
  (bndos-task--refresh-clock)
  (bndos-task-activity-sync)
  (run-hooks 'bndos-task-dashboard-render-hook))

(defun bndos-task--heading-position (key &optional property)
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward (or property 'bndos-task-key) key #'equal)))
      (prop-match-beginning match))))

(defun bndos-task--section-for (key)
  (when-let* ((pos (bndos-task--heading-position key)))
    (save-excursion (goto-char pos) (magit-current-section))))

(defun bndos-task--key-at-point-or-nil ()
  (when (derived-mode-p 'bndos-task-dashboard-mode)
    (let ((section (magit-current-section)))
      (while (and section (not (eq (oref section type) 'bndos-task)))
        (setq section (oref section parent)))
      (and section (oref section value)))))


(defun bndos-task--dashboard-buffers ()
  (seq-filter (lambda (buffer)
                (with-current-buffer buffer (derived-mode-p 'bndos-task-dashboard-mode)))
              (buffer-list)))

(defun bndos-task--refresh-compatibility-warning ()
  (dolist (buffer (bndos-task--dashboard-buffers))
    (with-current-buffer buffer (bndos-task--schedule-view))))

(add-hook 'bndos-task-api-compatibility-hook #'bndos-task--refresh-compatibility-warning)

(defun bndos-task--dashboard-path (path &optional project view)
  (concat path
          (when project (concat "?project=" (bndos-task-api-segment (directory-file-name project))))
          (when view (concat (if project "&" "?") "view=" (bndos-task-api-segment view)))))

(defun bndos-task--refresh-tree-links (&optional force)
  "Hydrate missing parent links in a compact dashboard, off the render path."
  (when (and (hash-table-p bndos-task--view-source) (not bndos-task--dashboard-view))
    (let* ((tasks (cl-loop for row in bndos-task--rows
                           for task = (bndos-task-get row :record :scindo)
                           unless (plist-member task :parent)
                           collect task))
           (keys (seq-group-by
                  #'car (mapcar (lambda (task) (list (plist-get task :repo)
                                                     (plist-get task :id)
                                                     (plist-get task :branch)))
                                tasks))))
      (when (or force (not (equal keys bndos-task--tree-keys)))
        (let* ((buffer (current-buffer))
               (request (list keys))
               (links (make-hash-table :test #'equal))
               (pending
                (cl-loop for task in tasks
                         for repo = (plist-get task :repo)
                         for id = (plist-get task :id)
                         for old = (and bndos-task--tree-links (gethash id bndos-task--tree-links))
                         for changed = (not (equal (assoc repo keys) (assoc repo bndos-task--tree-keys)))
                         when old do (puthash id old links)
                         when (or force changed (not old)) collect task)))
          (setq bndos-task--tree-keys keys bndos-task--tree-request request
                bndos-task--tree-links links)
          ;; Limit parallel detail requests, and drop superseded work when rows change.
          (cl-labels ((next ()
                        (when-let* ((task (pop pending)))
                          (bndos-task-api-request
                           "GET" (bndos-task-dashboard-data-detail-path task) nil
                           :callback
                           (lambda (value problem)
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (when (eq request bndos-task--tree-request)
                                   (unless problem
                                     (let* ((id (plist-get task :id))
                                            (link (list :parent (plist-get value :parent)
                                                        :parent_task_id (plist-get value :parent_task_id))))
                                       (unless (equal link (gethash id links))
                                         (puthash id link links)
                                         (bndos-task--schedule-view))))
                                   (next)))))))))
            (dotimes (_ 4) (next))))))))

(defun bndos-task--request-project-limit (repo manager)
  (let* ((buffer (current-buffer))
         (limits bndos-task--permission-limits)
         ;; Keep the previous level visible while this request runs.
         (request (cons t (cdr (gethash repo limits)))))
    (puthash repo request limits)
    (bndos-task-api-permission-settings
     (directory-file-name repo)
     (lambda (settings problem)
       (when (and (not problem) (buffer-live-p buffer))
         (with-current-buffer buffer
           (let ((level (plist-get settings :max_permissions)))
             (when (and (eq limits bndos-task--permission-limits)
                        (equal manager (bndos-task-api--manager))
                        (eq request (gethash repo limits))
                        (member level bndos-task--permission-levels)
                        (not (equal level (cdr request))))
               (setcdr request level)
               (bndos-task--schedule-view)))))))))

(defun bndos-task--refresh-permission-limits (&optional force only-repo)
  "Fetch project limits missing from the dashboard projection.
With FORCE refresh cached limits.  With ONLY-REPO restrict the refresh."
  (unless bndos-task--dashboard-view
    (let ((manager (bndos-task-api--manager)))
      (unless (equal manager bndos-task--permission-manager)
        (clrhash bndos-task--permission-limits)
        (setq bndos-task--permission-manager manager))
      (when (bndos-task-api-feature-p "permission_ceilings")
        (dolist (group bndos-task--view-snapshot)
          (let ((repo (file-name-as-directory (bndos-task-get group :project :repo))))
            (when (and (or (null only-repo) (equal repo only-repo))
                       (or force (not (gethash repo bndos-task--permission-limits))))
              (bndos-task--request-project-limit repo manager))))))))

(defun bndos-task--permission-features-changed ()
  (dolist (buffer (bndos-task--dashboard-buffers))
    (with-current-buffer buffer
      (if (bndos-task-api-feature-p "permission_ceilings")
          (bndos-task--refresh-permission-limits t)
        (clrhash bndos-task--permission-limits)
        (bndos-task--schedule-view)))))

(add-hook 'bndos-task-api-features-hook #'bndos-task--permission-features-changed)

;;;###autoload
(defun bndos/scindo-permission-limit ()
  "Set the daemon's global or current project permission limit."
  (interactive)
  (let* ((project (or (bndos-task--current-repo) bndos-task--filter-project))
         (repo (and project
                    (equal "project" (completing-read "Permission limit scope: " '("project" "global")
                                                      nil t nil nil "project"))
                    (directory-file-name project)))
         (settings (bndos-task-api-permission-settings repo))
         (reset (if repo "inherit" "default"))
         (choice (completing-read
                  (format "%s permission limit (currently %s): "
                          (if repo "Project" "Global") (plist-get settings :max_permissions))
                  (append bndos-task--permission-levels (list reset)) nil t nil nil
                  (or (plist-get settings (if repo :project_max_permissions :global_max_permissions))
                      reset)))
         (updated (bndos-task-api-set-permission-limit repo (unless (equal choice reset) choice))))
    (dolist (buffer (bndos-task--dashboard-buffers))
      (with-current-buffer buffer
        (bndos-task--refresh-permission-limits t (and repo (file-name-as-directory repo)))))
    (message "%s permission limit is %s. Applies next turn."
             (if repo "Project" "Global") (plist-get updated :max_permissions))))

(defun bndos-task--apply-view (snapshot)
  (unless (eq snapshot bndos-task--view-source)
    (let ((old bndos-task--view-snapshot)
          (groups (bndos-task-dashboard-data-groups snapshot)))
      (setq bndos-task--view-source snapshot
            bndos-task--view-snapshot groups
            bndos-task--rows (bndos-task--rows-from-snapshot groups)
            bndos-task--view-sessions (when (hash-table-p snapshot)
                                        (bndos-task-dashboard-data-sessions snapshot)))
      (when (hash-table-p snapshot)
        (bndos-task--refresh-permission-limits)
        (bndos-task--refresh-tree-links)
        (dolist (group old)
          (let* ((project (plist-get group :project))
                 (repo (file-name-as-directory (plist-get project :repo)))
                 (count (plist-get (bndos-task--project-row repo) :earlier_count)))
            (unless (equal count (plist-get project :earlier_count))
              (remhash repo bndos-task--earlier-pages))))))))

(defun bndos-task-dashboard-accept-view (snapshot)
  "Apply SNAPSHOT immediately when opening the dashboard."
  (cl-incf bndos-task--revision)
  (setq bndos-task--problem nil
        bndos-task--pending-snapshot (list snapshot))
  (bndos-task--flush-view))

(defun bndos-task-dashboard-queue-view (snapshot)
  "Keep only the latest SNAPSHOT for the next idle dashboard update."
  (cl-incf bndos-task--revision)
  (setq bndos-task--problem nil
        bndos-task--pending-snapshot (list snapshot))
  (bndos-task--schedule-view))

(defun bndos-task--show-sessions ()
  (if (hash-table-p bndos-task--snapshot)
      (let* ((sessions (bndos-task-dashboard-data-sessions bndos-task--snapshot))
             (children (seq-filter (lambda (session) (plist-get session :parent_session_id)) sessions)))
        (unless (equal children bndos-task--global-children)
          (setq bndos-task--global-children children)
          (bndos-task-review-follow-linked children)
          ;; Scoped feeds can omit children whose cwd is a sibling worktree.
          (dolist (buffer (bndos-task--dashboard-buffers))
            (with-current-buffer buffer
              (when bndos-task--project (bndos-task--schedule-view)))))
        (run-hook-with-args 'bndos-task-dashboard-snapshot-hook nil sessions))
    (run-hook-with-args 'bndos-task-dashboard-snapshot-hook bndos-task--snapshot bndos-task--sessions)
    (dolist (buffer (bndos-task--dashboard-buffers))
      (with-current-buffer buffer (bndos-task--schedule-view)))))

(defun bndos-task-dashboard-accept-snapshot (snapshot)
  "Accept the global SNAPSHOT for the all-projects view and permission watcher."
  (setq bndos-task--snapshot snapshot)
  (when-let* ((buffer (get-buffer bndos-task-dashboard-buffer)))
    (with-current-buffer buffer
      (bndos-task-dashboard-queue-view snapshot)))
  (bndos-task--show-sessions))

(defun bndos-task-dashboard-refresh (&optional sessions)
  "Fetch the current dashboard's snapshot. With SESSIONS, refresh those too."
  (bndos-task--refresh-tree-links t)
  (let ((buffer (current-buffer))
        (revision (cl-incf bndos-task--revision)))
    (bndos-task-api-request
     "GET" (bndos-task--dashboard-path "/v1/dashboard" bndos-task--project bndos-task--dashboard-view) nil :native t
     :callback (lambda (snapshot problem)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (and (derived-mode-p 'bndos-task-dashboard-mode)
                                (= revision bndos-task--revision))
                       (cond (problem
                              (bndos-scindo-maybe-install problem bndos-task-service-url)
                              (setq bndos-task--problem problem)
                              (bndos-task--schedule-view))
                             ((or bndos-task--project bndos-task--dashboard-view)
                              (bndos-task-dashboard-queue-view snapshot))
                             (t (bndos-task-dashboard-accept-snapshot
                                 (if (vectorp snapshot) (bndos-task-dashboard-data-plist snapshot)
                                   snapshot))))))))))
  (when (and sessions (not bndos-task--dashboard-view) (not (hash-table-p bndos-task--snapshot)))
    (bndos-task-dashboard-refresh-sessions)))

(defun bndos-task-dashboard-refresh-sessions ()
  (bndos-task-api-request
   "GET" "/v1/sessions" nil
   :callback (lambda (sessions problem)
               (unless (or problem (equal sessions bndos-task--sessions))
                 (setq bndos-task--sessions sessions)
                 (bndos-task--show-sessions)))))

(defun bndos/task-dashboard-refresh ()
  "Refresh this dashboard."
  (interactive)
  (bndos-task-api-check-version)
  (bndos-task--refresh-permission-limits t)
  (bndos-task-dashboard-refresh t))

(defun bndos-task--project-at-point ()
  (when (derived-mode-p 'bndos-task-dashboard-mode)
    (or (get-text-property (point) 'bndos-task-quiet-project)
        (let ((section (magit-current-section)))
          (while (and section (not (eq (oref section type) 'bndos-project)))
            (setq section (oref section parent)))
          (and section (oref section value))))))

(defun bndos/task-dashboard-toggle-filter ()
  "Toggle the project filter, or open the all-projects view from a project."
  (interactive)
  (if bndos-task--project
      (bndos/task-dashboard-all)
    (setq bndos-task--filter-project
          (unless bndos-task--filter-project
            (or (bndos-task--project-at-point) (user-error "No project on this line"))))
    (bndos-task--update-visible-sessions)
    (bndos-task--print)
    (message "%s" (if bndos-task--filter-project
                      (format "Showing %s only" (abbreviate-file-name bndos-task--filter-project))
                    "Showing all projects"))))

(defun bndos/task-dashboard-toggle-gone ()
  "Toggle whether this dashboard includes earlier task sections."
  (interactive)
  (setq bndos-task--hide-gone (not bndos-task--hide-gone))
  (bndos-task--print)
  (message "Earlier tasks %s" (if bndos-task--hide-gone "hidden" "shown")))

(defun bndos/task-dashboard-toggle-sort ()
  "Reverse the branch order within stacks in this dashboard."
  (interactive)
  (setq bndos-task--reverse-sort (not bndos-task--reverse-sort))
  (bndos-task--print)
  (message "Branch order %s" (if bndos-task--reverse-sort "descending" "ascending")))

(defun bndos-task--project-buffer (repo)
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (not bndos-task--dashboard-view) (equal bndos-task--project repo))))
            (bndos-task--dashboard-buffers)))

(defun bndos-task--open-dashboard (&optional repo)
  (require 'bndos-task-watch)
  (bndos-task-watch-mode 1)
  (when repo (bndos-task-review-switch-workspace repo))
  (let ((buffer (if repo
                    (or (bndos-task--project-buffer repo)
                        (generate-new-buffer
                         (format "*tasks: %s*" (file-name-nondirectory (directory-file-name repo)))))
                  (get-buffer-create bndos-task-dashboard-buffer))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'bndos-task-dashboard-mode)
        (setq default-directory (or repo temporary-file-directory))
        (bndos-task-dashboard-mode)
        (setq bndos-task--project repo)
        (bndos-task-dashboard-accept-view (unless repo bndos-task--snapshot)))
      (when repo (bndos-task-watch-project))
      (bndos-task-dashboard-refresh t))
    (when (and repo (bound-and-true-p persp-mode)
               (fboundp 'persp-add-buffer) (fboundp 'get-current-persp))
      (persp-add-buffer buffer (get-current-persp) nil nil))
    (pop-to-buffer-same-window buffer)
    buffer))

(defun bndos-task--register-dashboard-project (directory buffer)
  "Register DIRECTORY without blocking input in dashboard BUFFER."
  (bndos-task-remember-project
   directory
   (lambda (_project problem)
     (when (buffer-live-p buffer)
       (with-current-buffer buffer
         (if problem
             (progn
               (setq bndos-task--problem problem)
               (bndos-task--schedule-view))
           (bndos-task-dashboard-refresh)))))))

;;;###autoload
(defun bndos/task-dashboard ()
  "Open the current project's task dashboard, or all projects outside a project."
  (interactive)
  (if-let* ((repo (bndos-task--current-repo)))
      (let ((buffer (bndos-task--open-dashboard (file-name-as-directory repo))))
        (dolist (directory (cons repo (remove repo bndos-task-projects)))
          (bndos-task--register-dashboard-project directory buffer))
        buffer)
    (bndos/task-dashboard-all)))

;;;###autoload
(defun bndos/task-dashboard-all ()
  "Open the grouped dashboard for all projects."
  (interactive)
  (let ((buffer (bndos-task--open-dashboard)))
    (dolist (directory bndos-task-projects)
      (bndos-task--register-dashboard-project directory buffer))
    buffer))

(defun bndos-task--refresh-dashboard-buffers (repo)
  (dolist (buffer (list (get-buffer bndos-task-dashboard-buffer)
                       (bndos-task--project-buffer (file-name-as-directory repo))))
    (when buffer
      (with-current-buffer buffer (bndos-task-dashboard-refresh)))))

(defun bndos-task--key-at-point ()
  (or (bndos-task--key-at-point-or-nil) (user-error "No task on this line")))

(defun bndos/task-dashboard-review ()
  "Open the task's review or visit a project heading's own dashboard."
  (interactive)
  (if-let* ((button (button-at (point))))
      (button-activate button)
    (let ((section (magit-current-section)))
      (if (and section (eq (oref section type) 'bndos-project))
          (bndos-task--open-dashboard (oref section value))
        (if-let* ((key (or (get-text-property (line-beginning-position) 'bndos-task-review-parent)
                           (bndos-task--key-at-point-or-nil))))
            (bndos-task-review-open key :workspace t)
          (bndos/task-dashboard-agent))))))

(defun bndos/task-dashboard-workspace ()
  "Switch to the task's workspace without opening the review."
  (interactive)
  (let ((record (bndos-task-store-record (bndos-task-store-row (bndos-task--key-at-point)))))
    (bndos-task-review-switch-workspace (bndos-task-get record :worktree :path))
    (dired (bndos-task-get record :worktree :path))))


(defun bndos-task--session-at-point ()
  (or (when-let* ((row (get-text-property (line-beginning-position) 'bndos-task-session)))
        (or (seq-find (lambda (session) (equal (plist-get session :id) (plist-get row :id)))
                      (if (hash-table-p bndos-task--view-source)
                          (append bndos-task--view-sessions bndos-task--global-children)
                        bndos-task--sessions))
            row))
      (when-let* ((key (bndos-task--key-at-point-or-nil)))
        (plist-get (bndos-task-store-peek key) :session))))

(defun bndos/task-dashboard-agent ()
  "Attach agent-shell to the selected session."
  (interactive)
  (if-let* ((session (get-text-property (line-beginning-position) 'bndos-task-session)))
      (bndos-task-agent-show (plist-get session :id) (plist-get session :cwd))
    (bndos-task-agent-open (bndos-task--key-at-point))))

(defun bndos/task-dashboard-canvas ()
  "Show the selected session's canvas beside this dashboard."
  (interactive)
  (bndos-task-canvas-preview))

(defun bndos/task-dashboard-permission ()
  "Answer the selected session's current permission request."
  (interactive)
  (let* ((session (or (bndos-task--session-at-point) (user-error "No session on this line")))
         (fresh (bndos-task-api-request "GET" (concat "/v1/sessions/"
                                                      (bndos-task-api-segment (plist-get session :id))))))
    (bndos-task-agent-answer fresh)
    (bndos-task-dashboard-refresh t)))

(defun bndos-task-instruct (key)
  (let ((row (bndos-task-store-row key)))
    (bndos-task-draft
     (format "instruction for %s" (plist-get row :branch)) nil
     (lambda (body)
       (let ((thread (bndos-task-make-thread :kind "instruction" :author (user-login-name) :body body)))
         (bndos-task-store-update key (lambda (r) (bndos-task-add-thread r thread)))
         (bndos-task-agent-submit key (list (plist-get thread :id)) "implement"))))))

(defun bndos/task-dashboard-instruct ()
  "Draft and send an instruction for the task at point."
  (interactive)
  (bndos-task-instruct (bndos-task--key-at-point)))

(defun bndos/task-dashboard-forget ()
  "Archive the gone task at point."
  (interactive)
  (let ((key (bndos-task--key-at-point)))
    (when (y-or-n-p (format "Forget %s? " (plist-get (bndos-task-store-row key) :branch)))
      (bndos-task-store-operation key "forget")
      (bndos-task-dashboard-refresh))))

(defun bndos/task-dashboard-restore ()
  "Restore the gone task at point."
  (interactive)
  (bndos-task-store-operation (bndos-task--key-at-point) "restore")
  (bndos-task-dashboard-refresh))

;;;###autoload
(defun bndos/task-teardown ()
  "Preview and then remove a clean task worktree with merged PR evidence."
  (interactive)
  (let* ((key (bndos-task--key-here))
         (repo (plist-get (bndos-task-store-row key) :repo))
         (plan (bndos-task-store-operation key "teardown" :apply :false))
         (buffer (get-buffer-create "*Scindo teardown preview*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (json-serialize plan :null-object nil))
        (json-pretty-print-buffer)
        (special-mode)))
    (display-buffer buffer)
    (when (yes-or-no-p "Apply this teardown plan? ")
      (bndos-task-store-operation key "teardown" :apply t)
      (bndos-task--refresh-dashboard-buffers repo))))

;;;###autoload
(defun bndos/task-select ()
  "Pick a task in this dashboard's scope and open its review."
  (interactive)
  (let* ((path (bndos-task--dashboard-path "/v1/dashboard"
                                           (or bndos-task--project bndos-task--filter-project)))
         (rows (bndos-task--rows-from-snapshot (bndos-task-api-request "GET" path nil :native t)))
         (choices (cl-loop for row in rows unless (plist-get row :earlier)
                           collect (cons (format "%s · %s"
                                                 (bndos-task--row-branch row)
                                                 (bndos-task-get row :record :repo :main-path))
                                         (plist-get row :key)))))
    (unless choices (user-error "No tasks recorded yet"))
    (bndos-task-review-open (cdr (assoc (completing-read "Task: " choices nil t) choices))
                            :workspace t)))

(provide 'bndos-task-dashboard)
