;;; bndos-task-dashboard.el --- Scindo tasks and sessions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'magit-section)
(require 'bndos-task-agent)
(require 'bndos-task-review)

(declare-function projectile-project-root "ext:projectile")
(declare-function bndos-task-watch-mode "bndos-task-watch")

(defcustom bndos-task-projects nil
  "Repositories to register when opening the dashboard."
  :type '(repeat directory) :group 'bndos-task)

(defconst bndos-task-dashboard-buffer "*tasks*")
(defvar bndos-task--sessions nil "Sessions without a project task in the dashboard.")
(defvar bndos-task--snapshot nil "Latest dashboard snapshot.")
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
  "The main checkout of the repository at or near `default-directory'.
Checks projectile, then .git, then whether the directory is a project
folder (.tasks) or one level above it."
  (when-let* ((root (or (and (fboundp 'projectile-project-root) (projectile-project-root))
                        (locate-dominating-file default-directory ".git")
                        ;; Not in a repo: check if we're in or above a project
                        ;; folder (.tasks), and pick the main checkout inside it.
                        (bndos-task--repo-from-project-folder default-directory)))
              (common (bndos-task--common-dir-sync root)))
    (bndos-task--main-path common)))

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
               (bndos-task--refresh-dashboard-buffer))))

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
  "Review the worktree containing `default-directory'."
  (interactive)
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
             (bndos-task-review-open key))))))))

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
  (bndos-task-agent-open (bndos-task--key-here)))

;;;###autoload
(defun bndos/task-add-project (directory)
  "Register the repository at DIRECTORY with Scindo."
  (interactive (list (read-directory-name "Repository: ")))
  (let ((project (bndos-task-remember-project directory)))
    (message "Added %s" (abbreviate-file-name (plist-get project :repo)))
    (bndos-task--refresh-dashboard-buffer)))

(defun bndos-task--key-here ()
  "The task at point in the dashboard, else of the worktree containing `default-directory'."
  (or (bndos-task--key-at-point-or-nil)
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
    (bndos-task--refresh-dashboard-buffer)))

(cl-defun bndos-task-adopt (key harness session &key replace callback)
  (let ((row (bndos-task-store-operation
              key "adopt" :upstream_id session :replace (if replace t :false)
              :config (if harness (list :harness harness) (make-hash-table :test #'equal)))))
    (when callback (funcall callback row))
    (bndos-task--refresh-dashboard-buffer)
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
  (let* ((repo (or (bndos-task--current-repo)
                   (and (bndos-task--key-at-point-or-nil)
                        (plist-get (bndos-task-store-row (bndos-task--key-at-point)) :repo))
                   (read-directory-name "Repository: ")))
         (project (bndos-task-api-request "POST" "/v1/projects/operations"
                                           (list :action "register" :repo repo) :native t))
         (defaults (gethash "defaults" project)))
    (bndos-task--config-draft "project session defaults" defaults
                              (lambda (patch) (bndos-task-api-project "register" repo :defaults patch)
                                (bndos-task--refresh-dashboard-buffer)))))

;;;###autoload
(defun bndos/task-session-config ()
  "Edit the task's defaults for future Scindo sessions."
  (interactive)
  (let* ((key (bndos-task--key-here))
         (row (bndos-task-api-request "POST" "/v1/projects/operations"
                                       (list :action "status" :target key
                                             :repo (plist-get (bndos-task-store-row key) :repo))
                                       :native t)))
    (bndos-task--config-draft "task session defaults" (gethash "defaults" row)
                              (lambda (patch) (bndos-task-store-operation key "set_defaults" :defaults patch)
                                (bndos-task--refresh-dashboard-buffer)))))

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

(defvar bndos-task--rows nil "Rows from the last inventory.")
(defvar bndos-task--problems nil "Projects whose worktrees couldn't be listed.")

(defvar-local bndos-task--filter-project nil
  "When non-nil, a project path: the dashboard shows only this project.")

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
  "P"       #'bndos/task-dashboard-toggle-filter)

(define-derived-mode bndos-task-dashboard-mode magit-section-mode "Tasks"
  "Dashboard of tasks, as a tree of branches under their parents.

\\{bndos-task-dashboard-mode-map}"
  :interactive nil
  (setq-local truncate-lines t))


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

(defun bndos-task--insert-project (all)
  "Insert the project section for rows ALL (all from one repository).
Live tasks make the tree; gone ones go in a folded section after it."
  (let* ((rows (seq-remove (lambda (r) (plist-get r :missing)) all))
         (gone (bndos-task--shown-gone all))
         (record (plist-get (car (or rows gone)) :record))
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
                 (lambda (a b) (string< (bndos-task--row-branch a) (bndos-task--row-branch b)))))
         (insert-children (parent indent)
           (let ((kids (seq-remove (lambda (r) (memq r seen)) (children parent))))
             (while kids
               (let* ((row (pop kids))
                      (last (null kids))
                      (continuation (concat indent (if last "   " "│  "))))
                 (push row seen)
                 (bndos-task--insert-task row (concat indent (if last "└─ " "├─ ")) continuation width)
                 (insert-children (bndos-task--row-branch row) continuation))))))
      (when record
        ;; One state column for the whole project: after the widest branch.
        (setq width (min 48 (+ 2 (apply #'max (mapcar (lambda (r) (+ 2 (* 3 (1+ (depth r nil)))
                                                                      (string-width (bndos-task--row-branch r))))
                                                      (append rows gone))))))
        (magit-insert-section (bndos-project (bndos-task-get record :repo :main-path))
          (magit-insert-heading
            (propertize (or (bndos-task-get record :repo :project) "?") 'font-lock-face 'magit-section-heading)
            "  " (propertize (abbreviate-file-name (or (bndos-task-get record :repo :main-path) "")) 'font-lock-face 'shadow))
          ;; Roots: parents that aren't themselves tasks here (main, a remote
          ;; branch, a gone task...), then tasks with no recorded parent.
          (let ((bases (sort (delete-dups
                              (seq-remove (lambda (p) (assoc p by-branch))
                                          (delq nil (mapcar #'bndos-task--row-parent rows))))
                             #'string<)))
            (dolist (base bases)
              (insert "  " (propertize base 'font-lock-face 'magit-branch-remote)
                      (if (member base gone-branches) (propertize " (gone)" 'font-lock-face 'shadow) "")
                      "\n")
              (insert-children base "  "))
            (when (children nil)
              (insert "  " (propertize "no recorded parent" 'font-lock-face 'shadow) "\n")
              (insert-children nil "  ")))
          ;; Anything left is in a parent cycle; show it rather than lose it.
          (dolist (row rows)
            (unless (memq row seen)
              (bndos-task--insert-task row "  ? " "    " width)))
          (when gone
            (magit-insert-section (bndos-gone (bndos-task-get record :repo :main-path) t)
              (magit-insert-heading
                (propertize (format "  gone (%d)" (length gone)) 'font-lock-face 'shadow))
              (dolist (row (sort gone (lambda (a b) (string< (bndos-task--row-branch a) (bndos-task--row-branch b)))))
                (bndos-task--insert-task row "    " "    " width))))
          (insert "\n"))))))

(defun bndos-task--sections (type)
  "The dashboard's sections of TYPE."
  (let (found)
    (when (bound-and-true-p magit-root-section)
      (cl-labels ((walk (section)
                    (when (eq (oref section type) type) (push section found))
                    (mapc #'walk (oref section children))))
        (walk magit-root-section)))
    found))

(defun bndos-task--expanded-keys ()
  "Keys of the task sections currently showing their details."
  (mapcar (lambda (s) (oref s value))
          (seq-remove (lambda (s) (oref s hidden)) (bndos-task--sections 'bndos-task))))

(defun bndos-task--session-in-project-p (session rows)
  (let ((cwd (plist-get session :cwd)))
    (or (null bndos-task--filter-project)
        (file-in-directory-p cwd bndos-task--filter-project)
        (seq-some (lambda (row)
                    (let ((worktree (bndos-task-get row :record :worktree :path)))
                      (and (not (plist-get row :missing))
                           (file-in-directory-p cwd worktree))))
                  rows))))

(defun bndos-task--print ()
  "Render `bndos-task--rows', keeping point, expanded tasks and open gone sections."
  (let* ((inhibit-read-only t)
         (key (bndos-task--key-at-point-or-nil))
         (session-id (get-text-property (line-beginning-position) 'bndos-task-session-id))
         (expanded (bndos-task--expanded-keys))
         (open-gone (mapcar (lambda (s) (oref s value))
                            (seq-remove (lambda (s) (oref s hidden)) (bndos-task--sections 'bndos-gone))))
         (live (seq-remove (lambda (row) (plist-get row :missing)) bndos-task--rows))
         (all-rows (append live (bndos-task--shown-gone bndos-task--rows)))
         (bound (cl-loop for group in bndos-task--snapshot append
                         (mapcar (lambda (task) (plist-get task :session_id)) (plist-get group :tasks))))
         (rows (if bndos-task--filter-project
                   (seq-filter (lambda (row) (equal (bndos-task-get row :record :repo :main-path)
                                                    bndos-task--filter-project))
                               all-rows)
                 all-rows))
         (groups (seq-group-by (lambda (row) (or (bndos-task-get row :record :repo :main-path) ""))
                               rows)))
    (erase-buffer)
    (magit-insert-section (bndos-task-root)
      (if (null groups)
          (insert "No tasks yet.  + (C-c C-n) starts one; tasks started by leaders show up on g r.\n")
        (dolist (group (sort groups (lambda (a b) (string< (car a) (car b)))))
          (bndos-task--insert-project (cdr group))))
      (when-let* ((standalone
                   (seq-remove (lambda (session)
                                 (or (member (plist-get session :id) bound)
                                     (not (bndos-task--session-in-project-p session rows))))
                               bndos-task--sessions)))
        (magit-insert-section (bndos-sessions)
          (magit-insert-heading "Sessions")
          (dolist (session standalone)
            (insert (propertize (format "  %s  %s  %s\n"
                                        (or (plist-get session :title) (plist-get session :id))
                                        (plist-get session :state)
                                        (abbreviate-file-name (plist-get session :cwd)))
                                'bndos-task-session session
                                'bndos-task-session-id (plist-get session :id)))))))
    ;; Applies each section's hidden state (details start folded).
    (magit-section-show magit-root-section)
    (dolist (section (bndos-task--sections 'bndos-gone))
      (when (member (oref section value) open-gone)
        (magit-section-show section)))
    (dolist (k expanded)
      (when-let* ((section (bndos-task--section-for k)))
        (magit-section-show section)))
    (goto-char (or (and key (bndos-task--heading-position key))
                   (and session-id (bndos-task--heading-position session-id 'bndos-task-session-id))
                   (point-min)))
    (let ((blocked (seq-count (lambda (row) (eq (bndos-task-agent-lifecycle (plist-get row :record)) 'blocked))
                              live)))
      (setq header-line-format
            (if bndos-task--problems
                (propertize (concat " " (string-join bndos-task--problems "; ")) 'face 'warning)
              (concat (format " %d tasks" (length live))
                      (if (> blocked 0) (propertize (format " · %d need permission" blocked) 'face 'error) "")
                      " · RET review · TAB details · v agent · i instruct · ! permission · + start · g r refresh · C-c C-a adopt · gone: x forget, w restore"))))))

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


(defun bndos-task--show-snapshot ()
  (run-hook-with-args 'bndos-task-dashboard-snapshot-hook bndos-task--snapshot bndos-task--sessions)
  (when-let* ((buffer (get-buffer bndos-task-dashboard-buffer)))
    (with-current-buffer buffer
      (setq bndos-task--rows (bndos-task--rows-from-snapshot bndos-task--snapshot))
      (bndos-task--print))))

(defun bndos-task-dashboard-refresh ()
  "Fetch the current task snapshot and standalone sessions."
  (bndos-task-api-request
   "GET" "/v1/dashboard" nil
   :callback (lambda (snapshot problem)
               (setq bndos-task--problems (and problem (list problem)))
               (unless problem (setq bndos-task--snapshot snapshot))
               (bndos-task--show-snapshot)))
  (bndos-task-dashboard-refresh-sessions))

(defun bndos-task-dashboard-refresh-sessions ()
  (bndos-task-api-request
   "GET" "/v1/sessions" nil
   :callback (lambda (sessions problem)
               (unless (or problem (equal sessions bndos-task--sessions))
                 (setq bndos-task--sessions sessions)
                 (bndos-task--show-snapshot)))))

(defun bndos-task-dashboard-accept-snapshot (snapshot)
  (setq bndos-task--snapshot snapshot bndos-task--problems nil)
  (bndos-task--show-snapshot))

(defun bndos/task-dashboard-refresh ()
  "Refresh the task dashboard."
  (interactive)
  (bndos-task-dashboard-refresh))

(defun bndos/task-dashboard-toggle-filter ()
  "Toggle between showing only the current project and all projects."
  (interactive)
  (setq bndos-task--filter-project
        (if bndos-task--filter-project nil
          (or (when-let* ((section (magit-current-section)))
                (while (and section (not (eq (oref section type) 'bndos-project)))
                  (setq section (oref section parent)))
                (and section (oref section value)))
              (bndos-task--current-repo))))
  (when bndos-task--rows (bndos-task--print))
  (message (if bndos-task--filter-project
               (format "Showing %s only (P: all projects)"
                       (file-name-nondirectory (directory-file-name bndos-task--filter-project)))
             "Showing all projects (P: filter to one)")))

;;;###autoload
(defun bndos/task-dashboard ()
  "Show the tasks in the known projects.
When called from inside a project, show only that project's tasks."
  (interactive)
  (let ((repo (bndos-task--current-repo)))
    (dolist (directory (delete-dups (delq nil (cons repo (copy-sequence bndos-task-projects)))))
      (bndos-task-remember-project directory))
    (require 'bndos-task-watch)
    (bndos-task-watch-mode 1)
    (let ((buffer (get-buffer-create bndos-task-dashboard-buffer)))
      (with-current-buffer buffer
        (unless (derived-mode-p 'bndos-task-dashboard-mode)
          (bndos-task-dashboard-mode))
        (setq bndos-task--filter-project repo)
        (when bndos-task--rows (bndos-task--print))
        (bndos-task-dashboard-refresh))
      (pop-to-buffer-same-window buffer))))

(defun bndos-task--refresh-dashboard-buffer ()
  (when-let* ((buffer (get-buffer bndos-task-dashboard-buffer)))
    (with-current-buffer buffer (bndos-task-dashboard-refresh))))

(defun bndos-task--key-at-point ()
  (or (bndos-task--key-at-point-or-nil) (user-error "No task on this line")))

(defun bndos/task-dashboard-review ()
  "Open the task's review in its own workspace."
  (interactive)
  (bndos-task-review-open (bndos-task--key-at-point) :workspace t))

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
    (bndos-task-dashboard-refresh)))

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
      (bndos-task--refresh-dashboard-buffer))))

;;;###autoload
(defun bndos/task-select ()
  "Pick a task and open its review in its workspace."
  (interactive)
  (let* ((rows (bndos-task--rows-from-snapshot (bndos-task-api-request "GET" "/v1/dashboard")))
         (choices (cl-loop for row in rows unless (plist-get row :missing)
                           collect (cons (format "%s · %s"
                                                 (bndos-task--row-branch row)
                                                 (bndos-task-get row :record :repo :main-path))
                                         (plist-get row :key)))))
    (unless choices (user-error "No tasks recorded yet"))
    (bndos-task-review-open (cdr (assoc (completing-read "Task: " choices nil t) choices))
                            :workspace t)))

(provide 'bndos-task-dashboard)
