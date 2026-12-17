;;; bndos-task-review.el --- Task reviews in diff-review, with the agent on top -*- lexical-binding: t; -*-

;;; Commentary:

;; A task's review is its diff-review review file, whose comments are the
;; task's threads.  This adds scopes, thread states, the agent flow and AI
;; reviews: on C-c C-<key> in the overview, under C-c _ in files.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'map)
(require 'magit-section)
(require 'diff-review)
(require 'bndos-task-agent)
(require 'bndos-proc)
(require 'bndos-task-store)
(require 'bndos-task-git)

(declare-function bndos-review-workspace-prepare "bndos-review-workspace")
(defvar bndos-review-github--state)
(declare-function bndos-review-workspace-claim "bndos-review-workspace")
(declare-function agent-shell-insert "ext:agent-shell")
(declare-function agent-shell-select-config "ext:agent-shell")
(declare-function bndos-task-agent-summary "bndos-task-agent")
(declare-function bndos-task-agent-submit "bndos-task-agent")
(declare-function bndos-task-agent-open "bndos-task-agent")
(declare-function bndos-task-read-harness "bndos-task-dashboard")
(declare-function bndos-task--agent-options "bndos-task-dashboard")
(declare-function bndos-task--read-option "bndos-task-dashboard")

(declare-function +workspaces-switch-to-project-h "ext:workspaces")
(declare-function projectile-add-known-project "ext:projectile")
(defvar +workspaces-switch-project-function)
(defvar +workspaces-on-switch-project-behavior)
(defvar bndos-task-review--opening nil)
(defvar-local bndos-task-review--revision nil)
(defvar-local bndos-task-review--findings-timer nil)
(defvar-local bndos-task-review--findings-request nil)
(defvar-local bndos-task-review--ai nil)

(defconst bndos-task-review-scopes
  '((full        "Whole task"
                 "merge-base with the parent -> worktree: commits, staged, unstaged and untracked")
    (committed   "Committed"
                 "merge-base with the parent -> HEAD: commits only")
    (uncommitted "Uncommitted"
                 "HEAD -> worktree: staged, unstaged and untracked")
    (staged      "Staged"
                 "HEAD -> index")
    (unstaged    "Unstaged"
                 "index -> worktree, including untracked files")
    (iteration   "Latest iteration"
                 "last iteration snapshot -> worktree: what changed since the last revision request"))
  "Review scopes: (SYMBOL NAME DESCRIPTION).")

(defface bndos-task-review-label '((t :inherit font-lock-keyword-face))
  "Labels in the review header."
  :group 'bndos-task)
(defface bndos-task-review-warning '((t :inherit warning))
  "Warnings in the review."
  :group 'bndos-task)
(defface bndos-task-review-thread-open '((t :inherit font-lock-warning-face :weight bold))
  "Open threads."
  :group 'bndos-task)
(defface bndos-task-review-thread-sent '((t :inherit font-lock-function-name-face))
  "Threads sent to the agent."
  :group 'bndos-task)
(defface bndos-task-review-thread-addressed '((t :inherit success))
  "Threads the agent addressed, to verify."
  :group 'bndos-task)
(defface bndos-task-review-thread-resolved '((t :inherit shadow))
  "Resolved threads."
  :group 'bndos-task)


;;; The review of a task

;; In a task's review buffer, and its file buffers.
(defvar-local bndos-task-review-key nil "Task key of this review.")
(defvar-local bndos-task-review--snapshot nil "The worktree snapshot of the last scan.")
(defvar-local bndos-task-review--base nil "(:ref PARENT :merge-base SHA) of the last scan.")
(defvar-local bndos-task-review--marked nil "Thread ids marked for submission.")
(defvar-local bndos-task-review--scope-error nil "Why the chosen scope couldn't be shown, or nil.")

(defun bndos-task-review--review ()
  "This task review's review buffer, or nil."
  (when-let* ((review (diff-review--review-buffer)))
    (and (buffer-local-value 'bndos-task-review-key review) review)))

(defun bndos-task-review--ensure ()
  "This task review's review buffer, or an error."
  (or (bndos-task-review--review) (user-error "Not in a task review")))

(defmacro bndos-task-review--in-review (&rest body)
  "Run BODY in this task review's review buffer."
  (declare (indent 0))
  `(with-current-buffer (bndos-task-review--ensure) ,@body))

(defun bndos-task-review-record ()
  (bndos-task-review--in-review
    (let ((record (bndos-task-store-record (bndos-task-store-row bndos-task-review-key))))
      (setq record (plist-put record :threads (mapcar #'bndos-task-thread-from-comment
                                                      (append diff-review--comments nil))))
      (plist-put record :review (list :state (gethash "state" diff-review--data))))))

(defun bndos-task-review-buffer (key)
  "The open review buffer of task KEY, or nil."
  (when-let* ((record (bndos-task-store-record (bndos-task-store-row key)))
              (file (bndos-task-review-file record))
              (buffer (find-buffer-visiting file)))
    (and (with-current-buffer buffer (derived-mode-p 'diff-review-mode)) buffer)))

(defun bndos-task-review-buffers ()
  (seq-filter (lambda (b) (and (buffer-local-value 'bndos-task-review-key b)
                               (provided-mode-derived-p (buffer-local-value 'major-mode b) 'diff-review-mode)))
              (buffer-list)))

(defun bndos-task-review-render ()
  "Redraw this review's overview, sidebar and file buffers."
  (bndos-task-review--in-review
    (diff-review--render-all)
    (diff-review--redecorate-files)))

(cl-defun bndos-task-review-refresh (&key show-tree)
  "Reread this review's file and rescan its diff."
  (bndos-task-review--in-review
    (revert-buffer t t t)
    (when show-tree (setq diff-review--sidebar-enabled t))))

(defun bndos-task-review--scope ()
  "This review's scope, from its file's \"scope\" key."
  (let ((scope (intern (or (gethash "scope" diff-review--data) "full"))))
    (if (assq scope bndos-task-review-scopes) scope 'full)))

(defun bndos-task-review--author ()
  (bndos-task-review--in-review (diff-review--author)))

;;; Scopes, through `diff-review-range-function'

(defun bndos-task-review--range ()
  "The range of a task's review: its scope's, from a snapshot of the worktree.
Nil for a review that isn't a task's."
  (when-let* ((key (gethash "task" diff-review--data))
              (record (bndos-task-review-record)))
    (setq bndos-task-review-key key)
    (let* ((dir diff-review--root)
           (snapshot (bndos-task-git-snapshot-sync dir))
           (parent (or (bndos-task-get record :base :ref) diff-review--base-name))
           (mb (and parent (bndos-task-review--git-string dir "merge-base" parent "HEAD")))
           (head (or (plist-get snapshot :head) bndos-task-git-empty-tree))
           (tree (plist-get snapshot :tree))
           (index (plist-get snapshot :index-tree))
           (iterations (append (gethash "iterations" diff-review--data) nil))
           (last (car (last iterations)))
           (iteration-base (or (and last (gethash "head" last))
                               (plist-get (car (last (plist-get record :iterations))) :tree)))
           (scope (bndos-task-review--scope)))
      (when (plist-get snapshot :error) (user-error "%s" (plist-get snapshot :error)))
      (setq bndos-task-review--snapshot snapshot
            bndos-task-review--base (list :ref parent :merge-base mb)
            bndos-task-review--scope-error
            (pcase scope
              ((or 'full 'committed) (unless mb (format "no merge-base with %s" (or parent "a parent"))))
              ('iteration (unless iteration-base "no iteration recorded yet"))))
      (when bndos-task-review--scope-error (setq scope 'uncommitted))
      (let ((name (cadr (assq scope bndos-task-review-scopes))))
        (pcase scope
          ('full (list :base mb :worktree-tree tree :base-name parent :head-name "worktree"))
          ('committed (list :base mb :head head :base-name parent :head-name "HEAD"))
          ('uncommitted (list :base head :worktree-tree tree :base-name "HEAD" :head-name "worktree"))
          ('staged (list :base head :head index :base-name "HEAD" :head-name "index"))
          ('unstaged (list :base index :worktree-tree tree :base-name "index" :head-name "worktree"))
          ('iteration (list :base iteration-base :worktree-tree tree
                            :base-name (format "iteration %s" (length iterations)) :head-name name)))))))

(setq diff-review-range-function #'bndos-task-review--range)

(defun bndos/task-review-pin-iteration ()
  "Pin the current committed head as this task's latest review iteration."
  (interactive)
  (bndos-task-review--in-review
    (bndos-task-store-review bndos-task-review-key "snapshot"
                             :expected bndos-task-review--revision
                             :base (or (plist-get bndos-task-review--base :merge-base)
                                       (user-error "Choose a parent first")))
    (revert-buffer t t t)))

(defun bndos/task-review-set-scope (scope)
  "Show SCOPE of this task (see `bndos-task-review-scopes')."
  (interactive
   (progn
     (bndos-task-review--ensure)
     (let* ((choices (mapcar (lambda (s) (cons (format "%-17s %s" (nth 1 s) (nth 2 s)) (car s)))
                             bndos-task-review-scopes))
            (choice (completing-read "Scope: " choices nil t)))
       (list (cdr (assoc choice choices))))))
  (bndos-task-review--in-review
    (puthash "scope" (symbol-name scope) diff-review--data)
    (diff-review--write)
    (revert-buffer t t t)))

(defun bndos/task-review-toggle-iteration ()
  "Switch between the whole task and its latest iteration."
  (interactive)
  (bndos/task-review-set-scope
   (if (eq (bndos-task-review--in-review (bndos-task-review--scope)) 'iteration) 'full 'iteration)))

(defun bndos-task-review--refs (directory)
  (with-temp-buffer
    (let ((default-directory directory))
      (when (zerop (process-file "git" nil t nil "for-each-ref" "--format=%(refname:short)"
                                 "refs/heads" "refs/remotes"))
        (split-string (buffer-string) "\n" t)))))

(defun bndos/task-review-set-base (ref)
  "Record REF as the task's parent in Scindo."
  (interactive
   (bndos-task-review--in-review
     (list (completing-read "Parent of task: " (bndos-task-review--refs diff-review--root) nil t))))
  (bndos-task-review--in-review
    (bndos-task-store-operation bndos-task-review-key "set_parent" :base ref)
    (puthash "base" ref diff-review--data)
    (diff-review--write)
    (revert-buffer t t t)))

;;; Opening

(defun bndos-task-review-switch-workspace (worktree)
  "Switch to WORKTREE's Doom/persp project workspace, creating it if needed.
Reuses the workspace Doom associates with that project root.  Without Doom
workspaces this only registers the project with Projectile."
  (when (fboundp 'projectile-add-known-project)
    (projectile-add-known-project (file-name-as-directory worktree)))
  (when (and (fboundp '+workspaces-switch-to-project-h) (bound-and-true-p persp-mode))
    (let ((+workspaces-switch-project-function #'ignore)
          (+workspaces-on-switch-project-behavior t))
      (+workspaces-switch-to-project-h (file-name-as-directory worktree)))))

(cl-defun bndos-task-review-open (key &key workspace (select t))
  "Open KEY's revisioned review in diff-review."
  (bndos-task-store-refresh key)
  (let* ((record (bndos-task-store-record (bndos-task-store-row key)))
         (worktree (bndos-task-get record :worktree :path))
         (file (bndos-task-review-file record)))
    (unless (file-directory-p worktree) (user-error "Worktree no longer exists: %s" worktree))
    (let* ((review (bndos-task-store-review key "local"))
           (data (plist-get review :document)))
      (unless (and (equal (gethash "task" data) key) (equal (gethash "root" data) worktree))
        (puthash "task" key data)
        (puthash "root" worktree data)
        (unless (gethash "base" data)
          (puthash "base" (or (bndos-task-get record :base :ref)
                               (diff-review--default-base worktree)) data))
        (bndos-task-store-review key "save_local" :expected (plist-get review :revision)
                                 :document data)))
    (when workspace (bndos-task-review-switch-workspace worktree))
    (let* ((own (and select (fboundp 'bndos-review-workspace-prepare)
                     (bndos-review-workspace-prepare file nil)))
           (bndos-task-review--opening key)
           (buffer (find-file-noselect file)))
      (with-current-buffer buffer
        (if (derived-mode-p 'diff-review-mode) (revert-buffer t t t) (diff-review-mode))
        (setq default-directory worktree)
        (rename-buffer (format "review: %s" (plist-get record :branch)) t))
      (when (seq-some (lambda (child) (equal (plist-get child :role) "reviewer"))
                      (bndos-task-get record :scindo :children))
        (bndos-task-review-watch-findings key))
      (when own (bndos-review-workspace-claim buffer own))
      (when select
        (switch-to-buffer buffer)
        (when (fboundp 'persp-add-buffer) (ignore-errors (persp-add-buffer buffer))))
      buffer)))

(defun bndos-task-review--source-key ()
  (or bndos-task-review--opening bndos-task-review-key
      (when-let* ((file buffer-file-name)
                  ((hash-table-p diff-review--data))
                  (marker (gethash "task" diff-review--data)))
        (if (gethash marker bndos-task-store--rows)
            marker
          (let* ((root diff-review--root)
                 (common (bndos-task-store-common-dir root))
                 (review-dir (and common (expand-file-name "review/" common)))
                 (relative (and review-dir (file-in-directory-p file review-dir)
                                (file-relative-name file review-dir))))
            (when (and relative (string-suffix-p ".json" relative))
              (let* ((branch (string-remove-suffix ".json" relative))
                     (repo (file-name-directory (directory-file-name common))))
                (if (equal root repo)
                    (bndos-task-store-remember
                     (list :id (concat repo ":" branch) :repo repo :worktree root
                           :branch branch :review-only t))
                  (bndos-task-store-remember
                   (bndos-task-api-project "status" repo :target branch))))))))))

(defun bndos-task-review--read (read)
  ;; Let diff-review parse the file shape and decide the root first.
  (funcall read)
  (when-let* ((key (bndos-task-review--source-key)))
    (let* ((response (bndos-task-store-review key "local"))
           (data (plist-get response :document))
           (inhibit-read-only t))
      (setq bndos-task-review-key key
            bndos-task-review--revision (plist-get response :revision))
      (erase-buffer)
      (insert (decode-coding-string (json-serialize data :null-object nil) 'utf-8))
      (funcall read)
      (set-visited-file-modtime)
      (set-buffer-modified-p nil))))

(defun bndos-task-review--write (write)
  (if-let* ((key (bndos-task-review--source-key)))
      (condition-case err
          (let ((saved (bndos-task-store-review key "save_local"
                                                 :expected bndos-task-review--revision
                                                 :document diff-review--data)))
            (setq bndos-task-review--revision (plist-get saved :revision))
            (set-visited-file-modtime)
            (set-buffer-modified-p nil)
            t)
        (user-error
         (when (string-match-p "local review changed" (error-message-string err))
           (revert-buffer t t t))
         (signal (car err) (cdr err))))
    (funcall write)))

(defun bndos-task-review--reload (key)
  (when-let* ((buffer (bndos-task-review-buffer key)))
    (with-current-buffer buffer (revert-buffer t t t))))

(defun bndos-task-review--poll-findings (buffer)
  (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
    (with-current-buffer buffer
      (when (and bndos-task-review-key (not bndos-task-review--findings-request)
                 (not (buffer-modified-p)))
        (let ((key bndos-task-review-key)
              (row (bndos-task-store-peek bndos-task-review-key))
              (request (list 'findings)))
          (setq bndos-task-review--findings-request request)
          ;; The local review read reconciles completed reviewer runs. Watching
          ;; the file alone cannot publish a run that has yet to be reconciled.
          (bndos-task-api-review
           (plist-get row :repo) (list :action "local" :branch (plist-get row :branch)) nil t
           (lambda (response problem)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when (eq request bndos-task-review--findings-request)
                   (setq bndos-task-review--findings-request nil)
                   (when (and (not problem) (equal key bndos-task-review-key)
                              (not (buffer-modified-p))
                              (not (equal (gethash "revision" response) bndos-task-review--revision)))
                     (revert-buffer t t t))))))))))))

(defun bndos-task-review--stop-findings-watch ()
  (when (timerp bndos-task-review--findings-timer)
    (cancel-timer bndos-task-review--findings-timer))
  (setq bndos-task-review--findings-timer nil bndos-task-review--findings-request nil))

(defun bndos-task-review-watch-findings (key)
  "Refresh an open task review as Scindo publishes its findings."
  (when-let* ((buffer (bndos-task-review-buffer key)))
    (with-current-buffer buffer
      (unless bndos-task-review--findings-timer
        (add-hook 'kill-buffer-hook #'bndos-task-review--stop-findings-watch nil t)
        (add-hook 'change-major-mode-hook #'bndos-task-review--stop-findings-watch nil t)
        (setq bndos-task-review--findings-timer
              (run-at-time 1 5 #'bndos-task-review--poll-findings buffer))))))

(defun bndos-task-review-follow-linked (sessions)
  "Watch open task reviews with a reviewer in SESSIONS."
  (let ((parents (cl-loop for session in sessions
                          when (equal (plist-get session :role) "reviewer")
                          collect (plist-get session :parent_session_id))))
    (when parents
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (and (derived-mode-p 'diff-review-mode) bndos-task-review-key
                     (member (plist-get (bndos-task-store-peek bndos-task-review-key) :session_id)
                             parents))
            (bndos-task-review-watch-findings bndos-task-review-key)))))))

(add-hook 'bndos-task-store-review-changed-hook #'bndos-task-review--reload)

(defun bndos-task-review--toggle-raw (toggle)
  (if-let* ((review (bndos-task-review--review)))
      (let* ((key (buffer-local-value 'bndos-task-review-key review))
             (document (plist-get (bndos-task-store-review key "local") :document))
             (buffer (get-buffer-create (format "*Scindo review JSON: %s*" key))))
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (decode-coding-string (json-serialize document :null-object nil) 'utf-8))
            (json-pretty-print-buffer)
            (goto-char (point-min))
            (view-mode 1)))
        (pop-to-buffer buffer))
    (funcall toggle)))

(advice-add 'diff-review-toggle-raw :around #'bndos-task-review--toggle-raw)
(advice-add 'diff-review--read :around #'bndos-task-review--read)
(advice-add 'diff-review--write :around #'bndos-task-review--write)

(defun bndos-task-review--enable ()
  "In a task's review or file buffer, turn on its commands."
  (cond
   ((derived-mode-p 'diff-review-mode)
    (when (bndos-task-review--source-key)
      (setq bndos-task-review-key (bndos-task-review--source-key))
      (bndos-task-review-mode 1)))
   ((bound-and-true-p diff-review-file-mode)
    (when-let* ((review (bndos-task-review--review)))
      (setq bndos-task-review-key (buffer-local-value 'bndos-task-review-key review))))))

(add-hook 'diff-review-mode-hook #'bndos-task-review--enable)
(add-hook 'diff-review-file-mode-hook #'bndos-task-review--enable)


;;; What diff-review draws for a task

(defun bndos-task-review--label (label)
  (propertize (format "%-9s " label) 'face 'bndos-task-review-label))

(defun bndos-task-review--actions ()
  "The agent flow's main keys, as the overview shows them."
  (mapconcat (lambda (action)
               (concat (propertize (key-description (where-is-internal (car action) bndos-task-review-mode-map t))
                                   'face 'help-key-binding)
                       " " (cdr action)))
             '((bndos/task-review-visit-agent . "agent")
               (bndos/task-review-submit . "send threads")
               (bndos/task-review-ask . "ask")
               (bndos/task-review-ai-review . "AI review")
               (bndos/task-review-set-scope . "scope")
               (bndos/task-review-approve . "approve"))
             (propertize " · " 'face 'shadow)))

(defun bndos-task-review--short (sha)
  (if (and sha (> (length sha) 8)) (substring sha 0 8) (or sha "?")))

(defun bndos-task-review--insert-header ()
  "The task's lines in its overview (`diff-review-overview-functions')."
  (when-let* ((key bndos-task-review-key)
              (record (bndos-task-review-record)))
    (let ((scope (bndos-task-review--scope))
          (ai bndos-task-review--ai))
      (insert (bndos-task-review--label "Task")
              (format "%s/%s" (or (bndos-task-get record :repo :project) "?")
                      (or (bndos-task-get record :worktree :handle) "?"))
              (if-let* ((ticket (plist-get record :ticket))) (format "  ticket %s" ticket) "")
              "\n"
              (bndos-task-review--label "Scope")
              (propertize (cadr (assq scope bndos-task-review-scopes)) 'face 'bold)
              (propertize (concat ": " (nth 2 (assq scope bndos-task-review-scopes))) 'face 'shadow)
              "\n")
      (when bndos-task-review--scope-error
        (insert (propertize (format "          showing Uncommitted: %s\n" bndos-task-review--scope-error)
                            'face 'bndos-task-review-warning)))
      (when-let* ((iterations (plist-get record :iterations)))
        (insert (bndos-task-review--label "Iteration")
                (format "%d, snapshot %s\n" (length iterations)
                        (bndos-task-review--short (or (plist-get (car (last iterations)) :head)
                                                      (plist-get (car (last iterations)) :tree))))))
      (when (fboundp 'bndos-task-agent-summary)
        (when-let* ((summary (ignore-errors (bndos-task-agent-summary record))))
          (insert (bndos-task-review--label "Agent") summary "\n")))
      (let ((threads (plist-get record :threads)))
        (insert (bndos-task-review--label "Review")
                (or (bndos-task-get record :review :state) "unreviewed")
                (if threads (format " — %s" (bndos-task-review--thread-counts threads)) "")
                "\n"))
      (insert (bndos-task-review--label "Actions") (bndos-task-review--actions) "\n")
      (when ai
        (insert (bndos-task-review--label "AI review")
                (propertize (format "%s: %s" (plist-get ai :agent) (plist-get ai :message))
                            'face (pcase (plist-get ai :status)
                                    ((or "failed" "paused") 'bndos-task-review-warning)
                                    ("running" 'shadow)
                                    (_ 'success)))
                "\n"))
      (insert "\n"))))

(add-hook 'diff-review-overview-functions #'bndos-task-review--insert-header)

;;; The task's brief and activity, unfolding in the overview

(defun bndos-task-review--when (time)
  (if time (format-time-string "%b %d %H:%M" (date-to-time time)) "?"))

(defun bndos-task-review--activity (record)
  "RECORD's events, oldest first: (TIME TEXT FACE)."
  (let (events)
    (dolist (it (plist-get record :iterations))
      (push (list (or (plist-get it :created_at) (plist-get it :at))
                  (format "iteration %s" (or (plist-get it :n) (plist-get it :id))) 'shadow)
            events))
    (dolist (q (plist-get record :requests))
      (push (list (plist-get q :created)
                  (format "%s %d thread%s to the agent (%s)"
                          (if (equal (plist-get q :mode) "implement") "sent" "asked about")
                          (length (plist-get q :comments)) (if (= 1 (length (plist-get q :comments))) "" "s")
                          (plist-get q :id))
                  'default)
            events)
      (when-let* ((done (plist-get q :completed)))
        (push (list done (format "the agent answered %s: %s" (plist-get q :id) (plist-get q :status))
                    (if (member (plist-get q :status) '("answered")) 'success 'warning))
              events)))
    (dolist (th (plist-get record :threads))
      (push (list (plist-get th :created)
                  (format "%s opened “%s”" (plist-get th :author)
                          (truncate-string-to-width (car (split-string (or (plist-get th :body) "") "\n")) 50 nil nil "…"))
                  'default)
            events)
      (dolist (reply (plist-get th :replies))
        (when (member (plist-get reply :kind) '("agent-response" "state"))
          (push (list (plist-get reply :created)
                      (if (equal (plist-get reply :kind) "state")
                          (format "%s marked a thread %s" (plist-get reply :author) (plist-get reply :status))
                        (format "%s replied: %s" (plist-get reply :author) (plist-get reply :status)))
                      (bndos-task-review--state-face (or (plist-get reply :status) "open")))
                events))))
    (when (equal (bndos-task-get record :review :state) "approved")
      (push (list (bndos-task-get record :review :at) "approved" 'success) events))
    (sort (seq-filter #'car events) (lambda (a b) (string< (car a) (car b))))))

(defun bndos-task-review--insert-brief-and-activity ()
  "The task's brief and activity, folded (`diff-review-overview-functions')."
  (when-let* ((key bndos-task-review-key)
              (record (bndos-task-review-record)))
    (when-let* ((brief (bndos-task-review--brief record)))
      (magit-insert-section (bndos-task-brief nil t)
        (magit-insert-heading
          (bndos-task-review--label "Brief")
          (truncate-string-to-width (car (split-string (string-trim brief) "\n")) 70 nil nil "…"))
        ;; The rest: the heading has the first line.
        (insert (mapconcat (lambda (line) (concat "          " line))
                           (cdr (split-string (string-trim-right (diff-review--markdown (string-trim brief))) "\n"))
                           "\n")
                "\n")))
    (when-let* ((events (bndos-task-review--activity record)))
      (magit-insert-section (bndos-task-activity nil t)
        (magit-insert-heading
          (bndos-task-review--label "Activity")
          (format "%d event%s" (length events) (if (= 1 (length events)) "" "s"))
          (propertize (format " · last: %s" (nth 1 (car (last events)))) 'face 'shadow))
        (dolist (e events)
          (insert "          " (propertize (bndos-task-review--when (car e)) 'face 'shadow) "  "
                  (propertize (nth 1 e) 'face (nth 2 e)) "\n"))))
    (insert "\n")))

(add-hook 'diff-review-overview-functions #'bndos-task-review--insert-brief-and-activity t)

(defun bndos-task-review--quote (comment)
  "What a task thread is on, as the agent is shown it: a diff
\(`diff-review-thread-quote-function')."
  (when (bndos-task-review--review)
    (let* ((root (bndos-task-review--in-review diff-review--root))
           (thread (bndos-task-thread-with-selection (bndos-task-thread-from-comment comment) root))
           (selection (bndos-task-get thread :anchor :selection)))
      (and selection (not (string-empty-p selection)) (cons "diff" selection)))))

(setq diff-review-thread-quote-function #'bndos-task-review--quote)

(defun bndos-task-review--thread-counts (threads)
  (let ((counts (mapcar (lambda (state) (cons state (seq-count (lambda (th) (equal (plist-get th :state) state))
                                                               threads)))
                        bndos-task-thread-states)))
    (mapconcat (lambda (c) (format "%d %s" (cdr c) (if (equal (car c) "addressed") "to verify" (car c))))
               (seq-filter (lambda (c) (> (cdr c) 0)) counts)
               ", ")))

(defun bndos-task-review--state-face (state)
  (pcase state
    ("open" 'bndos-task-review-thread-open)
    ("sent" 'bndos-task-review-thread-sent)
    ("addressed" 'bndos-task-review-thread-addressed)
    (_ 'bndos-task-review-thread-resolved)))

(defconst bndos-task-review--state-names
  '(("open" . "Open") ("sent" . "With agent") ("addressed" . "To verify") ("resolved" . "Resolved"))
  "(STATE . NAME) for a task thread's chip.")

(defun bndos-task-review--thread-state (comment)
  "A task thread's state for its chip (`diff-review-thread-state-function')."
  (when (bndos-task-review--review)
    (let ((state (plist-get (bndos-task-thread-from-comment comment) :state)))
      (cons (alist-get state bndos-task-review--state-names state nil #'equal)
            (bndos-task-review--state-face state)))))

(setq diff-review-thread-state-function #'bndos-task-review--thread-state)

(defun bndos-task-review--thread-label (comment)
  "A task thread's mark and kind (`diff-review-thread-label-function')."
  (when (bndos-task-review--review)
    (let* ((thread (bndos-task-thread-from-comment comment))
           (kind (plist-get thread :kind))
           (reviewer (gethash "reviewer" comment)))
      (string-join (delq nil (list (and (member (plist-get thread :id)
                                                (bndos-task-review--in-review bndos-task-review--marked))
                                        (propertize "[marked]" 'face 'bold))
                                   (when (hash-table-p reviewer)
                                     (propertize
                                      (string-join
                                       (delq nil (list "Reviewer" (gethash "harness" reviewer)
                                                       (gethash "model" reviewer)
                                                       (gethash "reviewer_state" comment)))
                                       " · ")
                                      'face 'shadow))
                                   (and (not (member kind '("comment" nil))) (propertize kind 'face 'shadow))))
                   " "))))

(setq diff-review-thread-label-function #'bndos-task-review--thread-label)

(defun bndos-task-review--message-lines (message)
  "A thread's suggested edit, or a reply's status, files and tests
(`diff-review-message-lines-function')."
  (when (bndos-task-review--review)
    (let ((extras (bndos-task--from-table (gethash "bndos" message))))
      (append
       (when-let* ((suggestion (plist-get extras :suggestion)))
         (cons (propertize "suggested change:" 'face 'shadow)
               (mapcar (lambda (line)
                         (propertize line 'face (pcase (and (> (length line) 0) (aref line 0))
                                                  (?+ 'diff-added) (?- 'diff-removed) (_ 'default))))
                       (seq-remove (lambda (l) (string-match-p "^\\(---\\|\\+\\+\\+\\) " l))
                                   (split-string
                                    (string-trim-right
                                     (or (plist-get suggestion :patch)
                                         (concat (replace-regexp-in-string "^" "-" (plist-get suggestion :old)) "\n"
                                                 (replace-regexp-in-string "^" "+" (plist-get suggestion :new)))))
                                    "\n")))))
       (when-let* ((status (and (not diff-review--in-full)   ; the header's badge then
                                (not (equal (plist-get extras :kind) "state")) (plist-get extras :status))))
         (list (propertize (format "· %s" status) 'face (bndos-task-review--state-face status))))
       (when-let* ((files (plist-get extras :files)))
         (list (propertize (format "files: %s" (string-join files ", ")) 'face 'shadow)))
       (when-let* ((tests (plist-get extras :tests)))
         (list (propertize (format "tests: %s" (string-join tests ", ")) 'face 'shadow)))))))

(setq diff-review-message-lines-function #'bndos-task-review--message-lines)

(defun bndos-task-review--message-badge (message)
  "A reply's status as a chip (`diff-review-message-badge-function')."
  (when (bndos-task-review--review)
    (let ((extras (bndos-task--from-table (gethash "bndos" message))))
      (when-let* ((status (and (not (equal (plist-get extras :kind) "state")) (plist-get extras :status))))
        (propertize (format " %s " status)
                    'face (list :inherit (pcase status
                                           ("addressed" 'success)
                                           ("answered" 'font-lock-function-name-face)
                                           ((or "needs-info" "not-addressed") 'warning)
                                           (_ 'shadow))
                                :inverse-video t :weight 'bold))))))

(setq diff-review-message-badge-function #'bndos-task-review--message-badge)


;;; Threads at point

(defun bndos-task-review--thread-at-point ()
  "The id of the thread at point, in the overview, a file or its diff view, or nil."
  (cond
   ((or (bound-and-true-p diff-review-file-mode) (derived-mode-p 'diff-review-view-mode))
    (when-let* ((overlay (car (diff-review--threads-at-point))))
      (gethash "id" (overlay-get overlay 'diff-review-comment))))
   ((derived-mode-p 'diff-review-mode)
    (when-let* ((section (magit-current-section)))
      (and (eq (oref section type) 'diff-review-comment) (oref section value))))))

(defun bndos-task-review--require-thread ()
  (let ((id (or (bndos-task-review--thread-at-point) (user-error "No discussion thread at point"))))
    ;; A pull request's threads are shown, not the task's: read only.
    (when-let* ((comment (bndos-task-review--in-review (diff-review--comment id))))
      (diff-review--refuse-external comment))
    id))

(defun bndos-task-review--anchor-at-point ()
  "An anchor on the region or line at point in a file under review or its
diff view, or nil.  It keeps the blob it was made on and the base's, like a
comment's; in the diff view, exactly the removed lines selected."
  (if (derived-mode-p 'diff-review-view-mode)
      (pcase-let ((`(,path ,lines ,side ,removed ,blob ,base) (diff-review--view-region-anchor)))
        (append (list :path path :side (or side "new") :line (car lines))
                (unless (= (car lines) (cdr lines)) (list :end-line (cdr lines)))
                (list :blob blob)
                (and base (list :base-blob base))
                (and (> (length removed) 0)
                     (list :removed (mapcar (lambda (r) (list (aref r 0) (aref r 1))) removed)))))
  (when (bound-and-true-p diff-review-file-mode)
    (let ((lines (diff-review--region-lines)))
      (append (list :path diff-review--file-path :side "new" :line (car lines))
              (unless (= (car lines) (cdr lines)) (list :end-line (cdr lines)))
              (list :blob (diff-review--buffer-blob))
              (when-let* ((base (plist-get (diff-review--this-file) :base-hash)))
                (list :base-blob base)))))))

(defun bndos-task-review--selection (anchor)
  "ANCHOR's lines as the agent sees them: a diff, removed lines included."
  (or (plist-get anchor :selection)
      (bndos-task-get (bndos-task-thread-with-selection
                       (list :anchor anchor) (bndos-task-review--in-review diff-review--root))
                      :anchor :selection)))

(defun bndos-task-review--anchor-context (anchor)
  (when anchor
    (concat (format "%s:%s" (plist-get anchor :path) (plist-get anchor :line))
            (when-let* ((sel (bndos-task-review--selection anchor))) (concat "\n" sel)))))

(defun bndos-task-review--set-state (state verb)
  (let ((id (bndos-task-review--require-thread)))
    (bndos-task-review--in-review
      (bndos-task-store-review bndos-task-review-key "thread_state"
                               :expected bndos-task-review--revision :id id :state state)
      (revert-buffer t t t))
    (message "%s %s" verb id)))

(defun bndos/task-review-resolve ()
  "Resolve the thread at point."
  (interactive)
  (bndos-task-review--set-state "resolved" "Resolved"))

(defun bndos/task-review-reopen ()
  "Reopen the thread at point."
  (interactive)
  (bndos-task-review--set-state "open" "Reopened"))

(defun bndos/task-review-mark ()
  "Mark or unmark the thread at point for \\[bndos/task-review-submit]."
  (interactive)
  (let ((id (bndos-task-review--require-thread)))
    (bndos-task-review--in-review
      (setq bndos-task-review--marked
            (if (member id bndos-task-review--marked)
                (delete id bndos-task-review--marked)
              (cons id bndos-task-review--marked))))
    (bndos-task-review-render)))

(defun bndos/task-review-approve ()
  "Record approval in the task review."
  (interactive)
  (bndos-task-review--in-review
    (let ((open (bndos-task-unresolved-count (bndos-task-review-record))))
      (when (or (zerop open) (y-or-n-p (format "%d unresolved threads. Approve anyway? " open)))
        (puthash "state" "approved" diff-review--data)
        (diff-review--write)
        (bndos-task-review-render)))))

;;; Talking to the agent

(defun bndos-task-review--submission-ids (all)
  "Threads to send: every open one with ALL, else marked ones, the one at
point, or (after asking) every open one."
  (let ((open (mapcar (lambda (th) (plist-get th :id))
                      (seq-filter (lambda (th) (equal (plist-get th :state) "open"))
                                  (plist-get (bndos-task-review-record) :threads))))
        (marked (bndos-task-review--in-review bndos-task-review--marked)))
    (cond
     (all (or open (user-error "No open threads")))
     (marked (reverse marked))
     ((bndos-task-review--thread-at-point) (list (bndos-task-review--thread-at-point)))
     ((null open) (user-error "No open threads to send"))
     ((y-or-n-p (format "Send all %d open thread(s)? " (length open))) open)
     (t (user-error "Put point on a thread or mark threads first")))))

(defun bndos/task-review-submit (&optional all)
  "Send selected threads to the task's session. With ALL, send all open threads."
  (interactive "P")
  (let* ((ids (bndos-task-review--submission-ids all))
         (mode (completing-read "Review request: " '("implement" "explain") nil t))
         (key (bndos-task-review--in-review bndos-task-review-key)))
    (bndos-task-agent-submit key ids mode)
    (bndos-task-review--in-review (setq bndos-task-review--marked nil))
    (bndos-task-review-render)))

(defun bndos-task-review--compose-thread (kind mode anchor)
  (let ((key (bndos-task-review--in-review bndos-task-review-key))
        (author (bndos-task-review--author)))
    (bndos-task-draft
     (concat kind " for the agent") (bndos-task-review--anchor-context anchor)
     (lambda (body)
       (let ((thread (bndos-task-make-thread :kind kind :author author :body body :anchor anchor)))
         (bndos-task-store-update key (lambda (record) (bndos-task-add-thread record thread)))
         (bndos-task-agent-submit key (list (plist-get thread :id)) mode))))))

(defun bndos/task-review-ask ()
  "Ask about the region or line at point."
  (interactive)
  (bndos-task-review--compose-thread "question" "explain" (bndos-task-review--anchor-at-point)))

(defun bndos/task-review-instruct ()
  "Send a general instruction and keep it as a thread."
  (interactive)
  (bndos-task-review--compose-thread "instruction" "implement" nil))

(defun bndos/task-review-visit-agent ()
  "Show this task's agent-shell."
  (interactive)
  (require 'bndos-task-agent)
  (bndos-task-agent-open (bndos-task-review--in-review bndos-task-review-key)))

(defun bndos/task-review-draft-replies ()
  "Ask the task's session to prepare pull request drafts."
  (interactive)
  (let* ((key (bndos-task-review--in-review bndos-task-review-key))
         (row (bndos-task-store-row key))
         (state (bndos-task-api-review (plist-get row :worktree) '(:action "pull_request")))
         (pr (bndos-task-get state :pull_request :number)))
    (unless pr (user-error "No pull request found for this task"))
    (bndos-task-agent-send
     key (format (concat "Draft replies for PR #%d. Use `scindo-sessions task drafts threads --pr %d` "
                         "to read threads and `scindo-sessions task drafts add --pr %d --thread ID --body-file FILE` "
                         "to save replies. Use drafts hunks for links, or --conversation for conversation comments. "
                         "Leave each reply as a draft for me to review and send.")
                 pr pr pr))
    (message "Asked the agent to prepare PR drafts")))

(defun bndos/task-review-send-to-agent ()
  "Put the region or line at point in agent-shell as unsent input."
  (interactive)
  (let* ((anchor (or (bndos-task-review--anchor-at-point) (user-error "Nothing at point to send")))
         (text (format "In %s:%s:\n```diff\n%s\n```\n\n"
                       (plist-get anchor :path) (plist-get anchor :line)
                       (bndos-task-review--selection anchor)))
         (buffer (bndos-task-agent-open (bndos-task-review--in-review bndos-task-review-key))))
    (when buffer (bndos-task-agent-insert buffer text))))

(require 'bndos-task-review-ai)
(require 'bndos-task-forge)

(defvar-keymap bndos-task-review-mode-map
  :doc "Keys of a task's review overview."
  "C-c C-s" #'bndos/task-review-submit
  "C-c C-q" #'bndos/task-review-ask
  "C-c C-i" #'bndos/task-review-instruct
  "C-c C-o" #'bndos/task-review-visit-agent
  "C-c C-t" #'bndos/task-review-mark
  "C-c C-d" #'bndos/task-review-resolve
  "C-c C-u" #'bndos/task-review-reopen
  "C-c C-j" #'diff-review-list-comments
  "C-c C-l" #'bndos/task-review-set-scope
  "C-c C-n" #'bndos/task-review-toggle-iteration
  "C-c C-b" #'bndos/task-review-set-base
  "C-c C-a" #'bndos/task-review-approve
  "C-c C-h" #'bndos/task-review-ai-review
  "C-c C-w" #'bndos/task-review-ai-review-with-instructions
  "C-c C-f" #'bndos/task-review-pin-iteration
  "C-c C-k" #'bndos/task-review-ai-cancel
  "C-c C-p" #'bndos/task-review-apply-suggestion
  "C-c C-e" #'diff-review-toggle-sidebar
  "C-c C-v" #'diff-review-toggle-viewed
  "C-c C-y" #'bndos/task-review-draft-replies)

(define-minor-mode bndos-task-review-mode
  "The agent flow in a task's diff-review overview.
\\{bndos-task-review-mode-map}"
  :keymap bndos-task-review-mode-map)

;; In a file under review, under diff-review's prefix (C-c _ by default).
(dolist (binding '(("s" . bndos/task-review-submit)
                   ("a" . bndos/task-review-ask)
                   ("i" . bndos/task-review-instruct)
                   ("y" . bndos/task-review-send-to-agent)
                   ("g" . bndos/task-review-visit-agent)
                   ("m" . bndos/task-review-mark)
                   ("H" . bndos/task-review-ai-review)
                   ("w" . bndos/task-review-ai-review-with-instructions)
                   ("K" . bndos/task-review-ai-cancel)
                   ("e" . bndos/task-review-apply-suggestion)
                   ("L" . bndos/task-review-set-scope)))
  (keymap-set diff-review-file-command-map (car binding) (cdr binding))
  (keymap-set diff-review-view-command-map (car binding) (cdr binding)))

(defun bndos-task-review--git-string (directory &rest args)
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory directory)))
      (when (zerop (apply #'process-file "git" nil '(t nil) nil "--no-optional-locks" args))
        (string-trim (buffer-string))))))


(defvar-local bndos-task-draft--submit nil)
(defvar-local bndos-task-draft--allow-empty nil)

(defvar-keymap bndos-task-draft-mode-map
  "C-c C-c" #'bndos-task-draft-submit
  "C-c C-k" #'bndos-task-draft-cancel)

(define-derived-mode bndos-task-draft-mode text-mode "Task-Draft"
  "Compose a review comment, reply or question.
\\<bndos-task-draft-mode-map>\\[bndos-task-draft-submit] submits, \\[bndos-task-draft-cancel] discards.")

(defun bndos-task-draft (title context on-submit &optional initial allow-empty)
  "Pop up a draft buffer titled TITLE showing CONTEXT; call ON-SUBMIT with the text.
INITIAL, if non-nil, is editable text to start from; with ALLOW-EMPTY an
empty draft can be submitted too."
  (let ((buffer (generate-new-buffer (format "*task-draft: %s*" title))))
    (with-current-buffer buffer
      (bndos-task-draft-mode)
      (setq bndos-task-draft--submit on-submit
            bndos-task-draft--allow-empty allow-empty)
      (setq header-line-format
            (substitute-command-keys
             (format "%s  —  \\<bndos-task-draft-mode-map>\\[bndos-task-draft-submit] submit, \\[bndos-task-draft-cancel] cancel"
                     title)))
      (when context
        (insert (propertize (concat (string-join (mapcar (lambda (l) (concat "│ " l))
                                                         (split-string context "\n"))
                                                 "\n")
                                    "\n\n")
                            'read-only t 'front-sticky t 'rear-nonsticky t
                            'font-lock-face 'shadow 'bndos-draft-context t)))
      (when initial
        (save-excursion (insert initial))))
    (pop-to-buffer buffer '((display-buffer-below-selected) (window-height . 12)))
    buffer))

(defun bndos-task-draft--text ()
  "The draft's text, without its read-only context."
  (let ((start (if (get-text-property (point-min) 'bndos-draft-context)
                   ;; Nothing after the context means an empty draft.
                   (or (next-single-property-change (point-min) 'bndos-draft-context) (point-max))
                 (point-min))))
    (string-trim (buffer-substring-no-properties start (point-max)))))

(defun bndos-task-draft-submit ()
  "Submit the draft."
  (interactive)
  (let ((text (bndos-task-draft--text))
        (fn bndos-task-draft--submit))
    (when (and (string-empty-p text) (not bndos-task-draft--allow-empty)) (user-error "Empty draft"))
    (funcall fn text)
    (quit-window t)))

(defun bndos-task-draft-cancel ()
  "Discard the draft."
  (interactive)
  (when (or (string-empty-p (bndos-task-draft--text))
            (y-or-n-p "Discard this draft? "))
    (quit-window t)))


(defun bndos-task-review--brief (record)
  (plist-get record :brief))

(provide 'bndos-task-review)
;;; bndos-task-review.el ends here
