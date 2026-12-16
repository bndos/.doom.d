;;; bndos-task-dashboard.el --- Scindo tasks and sessions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'magit-section)
(require 'bndos-task-agent)
(require 'bndos-task-review)

(declare-function doom-project-root "ext:doom-projects")
(declare-function projectile-project-root "ext:projectile")
(declare-function bndos-task-watch-mode "bndos-task-watch")
(declare-function bndos-task-watch-project "bndos-task-watch")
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

(defun bndos-task--main-path (common-dir)
  (file-name-directory (directory-file-name common-dir)))

(defun bndos-task--common-dir-sync (directory)
  (bndos-task-store-common-dir directory))

(defun bndos-task-known-projects ()
  (mapcar (lambda (project) (file-name-as-directory (plist-get project :repo)))
          (bndos-task-api-request "GET" "/v1/projects")))

(defun bndos-task-remember-project (dir)
  (bndos-task-api-project "register" (expand-file-name dir)))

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
                                       (message "Started %s" branch))))))))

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
(defun bndos/task-add-project (directory)
  "Register the repository at DIRECTORY with Scindo."
  (interactive (list (read-directory-name "Repository: ")))
  (let ((project (bndos-task-remember-project directory)))
    (message "Added %s" (abbreviate-file-name (plist-get project :repo)))
    (bndos-task--refresh-dashboard-buffers (plist-get project :repo))))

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
  (cl-loop for project in snapshot append
           (cl-loop for task in (plist-get project :tasks)
                    for key = (bndos-task-store-remember task)
                    unless (plist-get task :archived)
                    collect (list :key key :record (bndos-task-store-record task)
                                  :missing (plist-get task :gone)
                                  :branch-state (when (plist-get task :gone)
                                                  (if (plist-get task :restore_eligible) "kept" "deleted"))))))

;;; Dashboard

;; One tree per project: each task sits under its recorded parent, so a
;; stack reads top to bottom (main, layer-a, then layer-b on it).  A task is
;; one short line (branch, agent state, what needs you); TAB shows the rest.

(defvar-local bndos-task--rows nil "Rows from this dashboard's last inventory.")
(defvar-local bndos-task--view-snapshot nil "Latest snapshot for this dashboard.")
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
  "!"       #'bndos/task-dashboard-permission
  "X"       #'bndos/task-teardown
  "P"       #'bndos/task-dashboard-toggle-filter
  "F"       #'bndos/task-dashboard-toggle-gone
  "S"       #'bndos/task-dashboard-toggle-sort)

(define-derived-mode bndos-task-dashboard-mode magit-section-mode "Tasks"
  "Dashboard of tasks, as a tree of branches under their parents.

\\{bndos-task-dashboard-mode-map}"
  :interactive nil
  (setq-local truncate-lines t)
  (setq-local magit-section-preserve-visibility t)
  (setq-local magit-section-cache-visibility t))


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

(defun bndos-task--row-parent (row)
  (let ((parent (or (plist-get row :base) (bndos-task-get row :record :base :ref))))
    (unless (member parent '(nil "none" "?")) parent)))


(defun bndos-task--state-label (record)
  (pcase (bndos-task-agent-lifecycle record)
    ('busy (propertize "● working" 'face 'success))
    ('blocked (propertize "⚠ needs permission" 'face 'error))
    ('limited (propertize "⏸ limit" 'face 'warning))
    ('missing (propertize "✗ session unavailable" 'face 'warning))
    ((or 'idle 'stopped)
     (if (bndos-task-get record :scindo :done) "✓ done" "○ idle"))
    (_ "· no agent")))

(defun bndos-task--attention (row)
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
    (seq-filter #'cdr
                (list (cons "parent" (bndos-task--row-parent row))
                      (cons "worktree" (abbreviate-file-name (bndos-task-get record :worktree :path)))
                      (cons "changes" (bndos-task--tree-label row))
                      (cons "agent" (bndos-task-agent-summary record))
                      (cons "session" (plist-get task :session_id))
                      (cons "last turn" (plist-get task :last_turn_ended_at))
                      (cons "review" (plist-get task :review))
                      (cons "ticket" (plist-get task :ticket))))))
(defun bndos-task--insert-task (row prefix continuation width)
  (let* ((key (plist-get row :key))
         (branch (bndos-task--row-branch row))
         (lead (concat (propertize prefix 'font-lock-face 'shadow)
                      (propertize branch 'font-lock-face '(bold magit-branch-local))))
         (attention (bndos-task--attention row)))
    (magit-insert-section (bndos-task key t)
      (magit-insert-heading
        (propertize (concat lead (make-string (max 2 (- width (string-width lead))) ?\s)
                            (if (plist-get row :missing)
                                (propertize (bndos-task--tree-label row) 'font-lock-face
                                            (if (equal (plist-get row :branch-state) "kept") 'warning 'shadow))
                              (bndos-task--state-label (plist-get row :record)))
                            (if (string-empty-p attention) "" (concat "  " attention)))
                    'bndos-task-key key))
      (pcase-dolist (`(,label . ,value) (bndos-task--details row))
        (insert (propertize continuation 'font-lock-face 'shadow)
                (propertize (format "   %-10s" label) 'font-lock-face 'font-lock-comment-face)
                value "\n")))))

(defun bndos-task--shown-gone (rows)
  "ROWS' gone tasks worth showing: those with threads or a session."
  (seq-filter (lambda (row)
                (and (plist-get row :missing)
                     (or (bndos-task-get row :record :scindo :review_revision)
                         (bndos-task-get row :record :agent :session-id))))
              rows))

(defun bndos-task--branch-less-p (a b)
  (if bndos-task--reverse-sort (string< b a) (string< a b)))

(defun bndos-task--row-less-p (a b)
  (bndos-task--branch-less-p (bndos-task--row-branch a) (bndos-task--row-branch b)))

(defun bndos-task--insert-project (repo all)
  "Insert the project section for REPO and its task rows ALL.
Live tasks make the tree; gone ones go in a folded section after it."
  (let* ((rows (seq-remove (lambda (r) (plist-get r :missing)) all))
         (gone (unless bndos-task--hide-gone (bndos-task--shown-gone all)))
         (by-branch (mapcar (lambda (r) (cons (bndos-task--row-branch r) r)) rows))
         (gone-branches (mapcar #'bndos-task--row-branch gone))
         (width 0)
         (seen nil))
    (cl-labels
        ((depth (row trail)
           ;; Tasks above ROW in its stack (cycles stop the count).
           (let ((parent (cdr (assoc (bndos-task--row-parent row) by-branch))))
             (if (or (null parent) (memq parent trail)) 0 (1+ (depth parent (cons row trail))))))
         (children (parent)
           (sort (seq-filter (lambda (r) (equal (bndos-task--row-parent r) parent)) rows)
                 #'bndos-task--row-less-p))
         (insert-children (parent indent)
           (let ((kids (seq-remove (lambda (r) (memq r seen)) (children parent))))
             (while kids
               (let* ((row (pop kids))
                      (last (null kids))
                      (continuation (concat indent (if last "   " "│  "))))
                 (push row seen)
                 (bndos-task--insert-task row (concat indent (if last "└─ " "├─ ")) continuation width)
                 (insert-children (bndos-task--row-branch row) continuation))))))
      (when (or rows gone)
        ;; One state column for the whole project: after the widest branch.
        (setq width (min 48 (+ 2 (apply #'max (mapcar (lambda (r) (+ 2 (* 3 (1+ (depth r nil)))
                                                                      (string-width (bndos-task--row-branch r))))
                                                      (append rows gone)))))))
      (magit-insert-section (bndos-project repo)
        (magit-insert-heading
          (propertize (file-name-nondirectory (directory-file-name repo)) 'font-lock-face 'magit-section-heading)
          "  " (propertize (abbreviate-file-name repo) 'font-lock-face 'shadow))
        ;; Roots: parents that aren't themselves tasks here (main, a remote
        ;; branch, a gone task...), then tasks with no recorded parent.
        (let ((bases (sort (delete-dups
                            (seq-remove (lambda (p) (assoc p by-branch))
                                        (delq nil (mapcar #'bndos-task--row-parent rows))))
                           #'bndos-task--branch-less-p)))
          (dolist (base bases)
            (insert "  " (propertize base 'font-lock-face 'magit-branch-remote)
                    (if (member base gone-branches) (propertize " (gone)" 'font-lock-face 'shadow) "")
                    "\n")
            (insert-children base "  "))
          (when (children nil)
            (insert "  " (propertize "no recorded parent" 'font-lock-face 'shadow) "\n")
            (insert-children nil "  ")))
        ;; Anything left is in a parent cycle; show it rather than lose it.
        (dolist (row (sort rows #'bndos-task--row-less-p))
          (unless (memq row seen)
            (bndos-task--insert-task row "  ? " "    " width)))
        (when gone
          (magit-insert-section (bndos-gone repo t)
            (magit-insert-heading
              (propertize (format "  gone (%d)" (length gone)) 'font-lock-face 'shadow))
            (dolist (row (sort gone #'bndos-task--row-less-p))
              (bndos-task--insert-task row "    " "    " width))))
        (insert "\n")))))

(defun bndos-task--session-in-project-p (session repo)
  (let ((cwd (plist-get session :cwd)))
    (or (null repo)
        (file-in-directory-p cwd repo)
        (seq-some (lambda (row)
                    (let ((record (plist-get row :record)))
                      (and (not (plist-get row :missing))
                           (equal repo (bndos-task-get record :repo :main-path))
                           (file-in-directory-p cwd (bndos-task-get record :worktree :path)))))
                  bndos-task--rows))))

(defun bndos-task--update-visible-sessions ()
  "Recompute standalone sessions for this dashboard and return whether they changed."
  (let* ((bound (cl-loop for group in (append bndos-task--view-snapshot bndos-task--snapshot) append
                         (mapcar (lambda (task) (plist-get task :session_id)) (plist-get group :tasks))))
         (repo (or bndos-task--project bndos-task--filter-project))
         (visible (seq-remove (lambda (session)
                                (or (member (plist-get session :id) bound)
                                    (not (bndos-task--session-in-project-p session repo))))
                              bndos-task--sessions)))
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

(defun bndos-task--print ()
  "Render this dashboard while preserving folds, point and window starts."
  (let* ((inhibit-read-only t)
         (position (bndos-task--save-position (point)))
         (windows (cl-loop for window in (get-buffer-window-list (current-buffer) nil t)
                           collect (list window
                                         (bndos-task--save-position (window-point window))
                                         (bndos-task--save-position (window-start window)))))
         (repo (or bndos-task--project bndos-task--filter-project))
         (groups (seq-group-by (lambda (row) (bndos-task-get row :record :repo :main-path))
                               bndos-task--rows))
         (projects (if repo (list repo)
                     (mapcar (lambda (group) (file-name-as-directory (bndos-task-get group :project :repo)))
                             bndos-task--view-snapshot)))
         (rows (if repo (cdr (assoc repo groups)) bndos-task--rows))
         (live (seq-remove (lambda (row) (plist-get row :missing)) rows))
         (blocked (seq-count (lambda (row) (eq (bndos-task-agent-lifecycle (plist-get row :record)) 'blocked))
                             live)))
    (erase-buffer)
    (magit-insert-section (bndos-task-root)
      (dolist (project (sort projects #'string<))
        (bndos-task--insert-project project (cdr (assoc project groups))))
      (unless (or live (and (not bndos-task--hide-gone) (bndos-task--shown-gone rows)))
        (insert "No tasks yet.  + (C-c C-n) starts one.
"))
      (when bndos-task--visible-sessions
        (magit-insert-section (bndos-sessions)
          (magit-insert-heading "Sessions")
          (dolist (session bndos-task--visible-sessions)
            (let ((id (plist-get session :id)))
              (magit-insert-section (bndos-session id)
                (magit-insert-heading
                  (propertize (format "  %s  %s  %s"
                                      (or (plist-get session :title) id)
                                      (plist-get session :state)
                                      (abbreviate-file-name (plist-get session :cwd)))
                              'bndos-task-session session 'bndos-task-session-id id))))))))
    (magit-section-show magit-root-section)
    (goto-char (bndos-task--restore-position position))
    (pcase-dolist (`(,window ,point ,start) windows)
      (set-window-point window (bndos-task--restore-position point))
      (set-window-start window (bndos-task--restore-position start) t))
    (setq header-line-format
          (if bndos-task--problem
              (propertize (concat " " bndos-task--problem) 'face 'warning)
            (concat (format " %d tasks" (length live))
                    (if (> blocked 0) (propertize (format " · %d need permission" blocked) 'face 'error) "")
                    " · RET review/project · TAB details · v agent · c canvas · ! permission · + start · F gone · S sort · g r refresh")))
    (set-buffer-modified-p nil)))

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

(defun bndos-task--dashboard-path (path &optional project)
  (if project
      (concat path "?project=" (bndos-task-api-segment (directory-file-name project)))
    path))

(defun bndos-task-dashboard-accept-view (snapshot)
  "Apply SNAPSHOT to the current dashboard."
  (cl-incf bndos-task--revision)
  (when (or bndos-task--problem (not (equal snapshot bndos-task--view-snapshot))
            (not magit-root-section))
    (setq bndos-task--problem nil
          bndos-task--view-snapshot snapshot
          bndos-task--rows (bndos-task--rows-from-snapshot snapshot))
    (bndos-task--update-visible-sessions)
    (bndos-task--print)))

(defun bndos-task--show-sessions ()
  (run-hook-with-args 'bndos-task-dashboard-snapshot-hook bndos-task--snapshot bndos-task--sessions)
  (dolist (buffer (bndos-task--dashboard-buffers))
    (with-current-buffer buffer
      (when (bndos-task--update-visible-sessions)
        (bndos-task--print)))))

(defun bndos-task-dashboard-accept-snapshot (snapshot)
  "Accept the global SNAPSHOT for the all-projects view and permission watcher."
  (setq bndos-task--snapshot snapshot)
  (when-let* ((buffer (get-buffer bndos-task-dashboard-buffer)))
    (with-current-buffer buffer
      (bndos-task-dashboard-accept-view snapshot)))
  (bndos-task--show-sessions))

(defun bndos-task-dashboard-refresh (&optional sessions)
  "Fetch the current dashboard's snapshot. With SESSIONS, refresh those too."
  (let ((buffer (current-buffer))
        (revision (cl-incf bndos-task--revision)))
    (bndos-task-api-request
     "GET" (bndos-task--dashboard-path "/v1/dashboard" bndos-task--project) nil
     :callback (lambda (snapshot problem)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (and (derived-mode-p 'bndos-task-dashboard-mode)
                                (= revision bndos-task--revision))
                       (cond (problem
                              (setq bndos-task--problem problem)
                              (bndos-task--print))
                             (bndos-task--project (bndos-task-dashboard-accept-view snapshot))
                             (t (bndos-task-dashboard-accept-snapshot snapshot)))))))))
  (when sessions (bndos-task-dashboard-refresh-sessions)))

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
  (bndos-task-dashboard-refresh t))

(defun bndos-task--project-at-point ()
  (when (derived-mode-p 'bndos-task-dashboard-mode)
    (let ((section (magit-current-section)))
      (while (and section (not (eq (oref section type) 'bndos-project)))
        (setq section (oref section parent)))
      (and section (oref section value)))))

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
  "Toggle whether this dashboard includes gone task sections."
  (interactive)
  (setq bndos-task--hide-gone (not bndos-task--hide-gone))
  (bndos-task--print)
  (message "Gone tasks %s" (if bndos-task--hide-gone "hidden" "shown")))

(defun bndos/task-dashboard-toggle-sort ()
  "Reverse the branch order within stacks in this dashboard."
  (interactive)
  (setq bndos-task--reverse-sort (not bndos-task--reverse-sort))
  (bndos-task--print)
  (message "Branch order %s" (if bndos-task--reverse-sort "descending" "ascending")))

(defun bndos-task--project-buffer (repo)
  (seq-find (lambda (buffer) (equal (buffer-local-value 'bndos-task--project buffer) repo))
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

;;;###autoload
(defun bndos/task-dashboard ()
  "Open the current project's task dashboard, or all projects outside a project."
  (interactive)
  (let ((repo (bndos-task--current-repo)))
    (dolist (directory (remove repo bndos-task-projects))
      (bndos-task-remember-project directory))
    (bndos-task--open-dashboard
     (when repo (file-name-as-directory (plist-get (bndos-task-remember-project repo) :repo))))))

;;;###autoload
(defun bndos/task-dashboard-all ()
  "Open the grouped dashboard for all projects."
  (interactive)
  (dolist (directory bndos-task-projects)
    (bndos-task-remember-project directory))
  (bndos-task--open-dashboard))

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
  (let ((section (magit-current-section)))
    (if (and section (eq (oref section type) 'bndos-project))
        (bndos-task--open-dashboard (oref section value))
      (bndos-task-review-open (bndos-task--key-at-point) :workspace t))))

(defun bndos/task-dashboard-workspace ()
  "Switch to the task's workspace without opening the review."
  (interactive)
  (let ((record (bndos-task-store-record (bndos-task-store-row (bndos-task--key-at-point)))))
    (bndos-task-review-switch-workspace (bndos-task-get record :worktree :path))
    (dired (bndos-task-get record :worktree :path))))


(defun bndos-task--session-at-point ()
  (or (get-text-property (line-beginning-position) 'bndos-task-session)
      (when-let* ((key (bndos-task--key-at-point-or-nil)))
        (plist-get (bndos-task-store-row key) :session))))

(defun bndos/task-dashboard-agent ()
  "Attach agent-shell to the selected session."
  (interactive)
  (if-let* ((session (get-text-property (line-beginning-position) 'bndos-task-session)))
      (bndos-task-agent-show (plist-get session :id) (plist-get session :cwd))
    (bndos-task-agent-open (bndos-task--key-at-point))))

(defun bndos/task-dashboard-canvas ()
  "Open the canvas of the selected session."
  (interactive)
  (let ((id (plist-get (bndos-task--session-at-point) :id)))
    (unless id (user-error "No session on this line"))
    (bndos/task-canvas id)))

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
         (rows (bndos-task--rows-from-snapshot (bndos-task-api-request "GET" path)))
         (choices (cl-loop for row in rows unless (plist-get row :missing)
                           collect (cons (format "%s · %s"
                                                 (bndos-task--row-branch row)
                                                 (bndos-task-get row :record :repo :main-path))
                                         (plist-get row :key)))))
    (unless choices (user-error "No tasks recorded yet"))
    (bndos-task-review-open (cdr (assoc (completing-read "Task: " choices nil t) choices))
                            :workspace t)))

(provide 'bndos-task-dashboard)
