;;; bndos-dashboard-actions-tests.el --- Dashboard actions against private Scindo -*- lexical-binding: t; -*-

(require 'bndos-scindo-tests)
(require 'bndos-task-dashboard-session)
(require 'bndos-task-dashboard-stack)

(defun bndos-test-actions-select (buffer id &optional task)
  (with-current-buffer buffer
    (when-let* ((pos (bndos-task--heading-position id (unless task 'bndos-task-session-id))))
      (goto-char pos))))

(defun bndos-test-actions-state (id state)
  (bndos-proc-wait
   (lambda ()
     (let ((session (bndos-test-scindo-status id)))
       (when (and (equal (plist-get session :state) "failed") (not (equal state "failed")))
         (ert-fail (or (plist-get session :state_reason) "Session failed")))
       (equal state (plist-get session :state))))
   60))

(defun bndos-test-actions-confirm (&rest _)
  t)

(defun bndos-test-actions-no-confirm (&rest _)
  (ert-fail "Unexpected confirmation"))

(defun bndos-test-actions-text (buffer text &optional timeout)
  (bndos-proc-wait (lambda () (with-current-buffer buffer
                               (string-match-p (regexp-quote text) (buffer-string))))
                   (or timeout 15)))

(defun bndos-test-actions-apply (buffer)
  (with-current-buffer buffer
    (unless bndos-task-preview--apply (ert-fail (buffer-substring-no-properties (point-min) (point-max))))
    (cl-letf (((symbol-function 'yes-or-no-p) #'bndos-test-actions-confirm))
      (bndos-task-preview-apply))))

(defun bndos-test-actions-cleanup (&rest buffers)
  (bndos-task-watch-mode -1)
  (dolist (buffer buffers)
    (when (buffer-live-p buffer) (kill-buffer buffer))))

(ert-deftest bndos-dashboard-actions-session-lifecycle ()
  (bndos-test-with-repo repo
    (let* ((session (bndos-task-api-request "POST" "/v1/sessions"
                                           (list :cwd repo :harness "stub" :title "Lifecycle fixture")))
           (id (plist-get session :id))
           active archived trash)
      (unwind-protect
          (save-window-excursion
            (setq active (bndos-task--open-dashboard))
            (should (bndos-test-actions-state id "idle"))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select active id)) 15))
            (with-current-buffer active
              (should (eq (key-binding (kbd "L")) 'bndos/task-dashboard-session-menu))
              (cl-letf (((symbol-function 'yes-or-no-p) #'bndos-test-actions-no-confirm))
                (should (equal (plist-get (bndos-task-session-stop) :state) "stopped")))
              (should (bndos-test-actions-text active "Stopped"))
              (bndos-task-session-resume)
              (should (bndos-test-actions-state id "idle"))
              (bndos-task-session-restart)
              (should (bndos-test-actions-state id "idle"))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Renamed fixture")))
                (bndos-task-session-rename))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "A session note")))
                (should (equal (plist-get (bndos-task-session-note) :note) "A session note")))
              (should (bndos-test-actions-text active "Renamed fixture"))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
                (should-not (plist-get (bndos-task-session-note) :note)))
              (bndos-task-api-request "POST" (concat (bndos-task-session--path id) "/prompts")
                                      '(:text "permission"))
              (should (bndos-test-actions-state id "waiting"))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
                (should-error (bndos-task-session-stop) :type 'user-error))
              (should (equal (plist-get (bndos-test-scindo-status id) :state) "waiting"))
              (cl-letf (((symbol-function 'yes-or-no-p) #'bndos-test-actions-confirm))
                (should (equal (plist-get (bndos-task-session-stop) :state) "stopped")))
              (bndos-task-session-archive))
            (setq archived (bndos-task-session-archived-view))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select archived id)) 15))
            (with-current-buffer archived
              (should (equal (plist-get (bndos-task-session-unarchive) :state) "stopped")))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select active id)) 15))
            (with-current-buffer active
              (bndos-task-session-archive))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select archived id)) 15))
            (cl-letf (((symbol-function 'yes-or-no-p) #'bndos-test-actions-confirm))
              (with-current-buffer archived (bndos-task-session-trash))
              (setq trash (bndos-task-session-trash-view))
              (should (bndos-proc-wait (lambda () (bndos-test-actions-select trash id)) 15))
              (with-current-buffer trash
                (should (plist-get (plist-get (bndos-task-session--current) :tombstone) :purge_at))
                (should (equal (plist-get (bndos-task-session-restore) :state) "archived")))
              (should (bndos-proc-wait (lambda () (bndos-test-actions-select archived id)) 15))
              (with-current-buffer archived (bndos-task-session-trash))
              (should (bndos-proc-wait (lambda () (bndos-test-actions-select trash id)) 15))
              (with-current-buffer trash
                (should (plist-get (bndos-task-session-purge) :purged)))
              (should (bndos-proc-wait (lambda () (not (bndos-test-actions-select trash id))) 15))
              (should-error (bndos-test-scindo-status id) :type 'user-error)))
        (bndos-test-actions-cleanup active archived trash)))))

(ert-deftest bndos-dashboard-actions-bulk-preview-and-apply ()
  (bndos-test-with-repo repo
    (let* ((session (bndos-task-api-request "POST" "/v1/sessions"
                                           (list :cwd repo :harness "stub" :title "Bulk fixture")))
           (id (plist-get session :id))
           (path (concat (bndos-task-session--path id) "/lifecycle"))
           (filter (list :project repo :stopped_older_than_days 0))
           stale fresh trash)
      (unwind-protect
          (save-window-excursion
            (should (bndos-test-actions-state id "idle"))
            (bndos-task-api-request "POST" path '(:action "stop"))
            (setq stale (bndos-task-session-bulk-preview "archive" filter))
            (should (bndos-test-actions-text stale "Bulk fixture"))
            (should (bndos-test-actions-state id "stopped"))
            (bndos-task-api-request "POST" path '(:action "rename" :title "New bulk fixture"))
            (bndos-test-actions-apply stale)
            (should (bndos-test-actions-text stale "HTTP 409"))
            (should (bndos-test-actions-state id "stopped"))
            (setq fresh (bndos-task-session-bulk-preview "archive" filter))
            (bndos-test-actions-apply fresh)
            (should (bndos-test-actions-text fresh "Changed"))
            (should (bndos-test-actions-state id "archived"))
            (setq trash (bndos-task-session-bulk-preview "remove" (list :project repo)))
            (bndos-test-actions-apply trash)
            (should (bndos-test-actions-text trash "Changed"))
            (should (bndos-test-actions-state id "removed")))
        (bndos-test-actions-cleanup stale fresh trash)))))

(ert-deftest bndos-dashboard-actions-retarget-and-undo ()
  (bndos-test-with-repo repo
    (let* ((upstream (bndos-test-worktree repo "upstream" "main"))
           (task (bndos-test-scindo-start repo "feature"))
           (id (plist-get task :id))
           (worktree (plist-get task :worktree))
           dash preview undo blocked)
      (unwind-protect
          (save-window-excursion
            (should (bndos-test-actions-state (plist-get task :session_id) "idle"))
            (bndos-test-commit upstream "upstream" "extra" "new upstream\n")
            (bndos-test-commit worktree "feature" "feature" "work\n")
            (let ((original (bndos-test-git worktree "rev-parse" "HEAD"))
                  (operation (list :action "retarget" :target id :parent "upstream")))
              (let ((dirty (bndos-test-write worktree "unfinished.txt" "draft")))
                (unwind-protect
                    (progn
                      (setq blocked (bndos-task-stack-preview repo operation))
                      (should (bndos-test-actions-text blocked "uncommitted changes"))
                      (with-current-buffer blocked
                        (should-not bndos-task-preview--apply)
                        (should-not (string-match-p (regexp-quote repo) (buffer-string)))))
                  (delete-file dirty)))
              (setq dash (bndos-task--open-dashboard repo))
              (should (bndos-proc-wait (lambda () (bndos-test-actions-select dash id t)) 15))
              (with-current-buffer dash
                (should (eq (key-binding (kbd "K")) 'bndos/task-dashboard-stack-menu))
                (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "upstream")))
                  (setq preview (bndos-task-stack-retarget))))
              (should (bndos-test-actions-text preview "Move feature from main onto upstream"))
              (should (bndos-test-actions-text preview "Replay 1 commit"))
              (with-current-buffer preview
                (let ((rebase (save-excursion (search-forward " rebase ") (1- (point))))
                      (commands (save-excursion (search-forward "Commands (") (button-at (1- (point))))))
                  (should (invisible-p rebase))
                  (button-activate commands)
                  (should-not (invisible-p rebase))
                  (button-activate commands)
                  (should (invisible-p rebase))))
              (should (equal (bndos-test-git worktree "rev-parse" "HEAD") original))
              (bndos-test-actions-apply preview)
              (should (bndos-test-actions-text preview "Backup kept, undo with u"))
              (should (equal (bndos-test-git worktree "rev-parse" "HEAD^")
                             (bndos-test-git upstream "rev-parse" "HEAD")))
              ;; A fresh Emacs can discover the operation through its backup refs.
              (let ((bndos-task-stack--receipts (make-hash-table :test #'equal)))
                (with-current-buffer dash (setq undo (bndos-task-stack-undo))))
              (should (bndos-test-actions-text undo "upstream → main"))
              (bndos-test-actions-apply undo)
              (should (bndos-test-actions-text undo "Stack change undone"))
              (should (equal (bndos-test-git worktree "rev-parse" "HEAD") original))
              (should (equal (plist-get (bndos-task-api-project "status" repo :target id) :parent)
                             "main"))))
        (bndos-test-actions-cleanup dash preview undo blocked)))))

(ert-deftest bndos-dashboard-actions-conflict-and-abort ()
  (bndos-test-with-repo repo
    (let* ((upstream (bndos-test-worktree repo "upstream" "main"))
           (task (bndos-test-scindo-start repo "conflict"))
           (id (plist-get task :id))
           (worktree (plist-get task :worktree))
           preview)
      (should (bndos-test-actions-state (plist-get task :session_id) "idle"))
      (bndos-test-commit upstream "upstream" "src/a.txt" "upstream\n")
      (bndos-test-commit worktree "conflict" "src/a.txt" "conflict\n")
      (let ((original (bndos-test-git worktree "rev-parse" "HEAD")))
        (unwind-protect
            (save-window-excursion
              (setq preview (bndos-task-stack-preview repo (list :action "retarget" :target id :parent "upstream")))
              ;; The command returns before curl can deliver the plan.
              (with-current-buffer preview
                (should-not bndos-task-preview--apply)
                (should (string-match-p "Waiting for Scindo" (buffer-string))))
              (should (bndos-test-actions-text preview "Move conflict from main onto upstream"))
              (bndos-test-actions-apply preview)
              (should (bndos-test-actions-text preview "Conflict in conflict"))
              (with-current-buffer preview
                (goto-char (point-min))
                (should (search-forward "hint:" nil t))
                (should (invisible-p (1- (point))))
                (let ((buttons (cl-loop for button = (next-button (point-min))
                                        then (next-button (button-end button))
                                        while button collect (cons (button-label button) button))))
                  (dolist (text '("src/a.txt" "Open Magit" "Continue" "Hand to task agent" "Abort"))
                    (should (assoc text buttons)))
                  (cl-letf (((symbol-function 'yes-or-no-p) #'bndos-test-actions-confirm))
                    (button-activate (cdr (assoc "Abort" buttons))))))
              (should (bndos-test-actions-text preview "Stack change aborted"))
              (should (equal (bndos-test-git worktree "rev-parse" "HEAD") original))
              (should (equal (bndos-test-git worktree "status" "--porcelain") "")))
          (bndos-test-actions-cleanup preview))))))

(ert-deftest bndos-dashboard-actions-connect-to-hidden-parent ()
  (bndos-test-with-repo repo
    (let* ((parent (bndos-test-scindo-start repo "landed"))
           (child (bndos-test-scindo-start repo "child" nil "landed"))
           (tip (bndos-test-scindo-start repo "tip" nil "child"))
           dash)
      (bndos-test-commit (plist-get child :worktree) "child" "child" "child\n")
      (bndos-test-commit (plist-get tip :worktree) "tip" "tip" "tip\n")
      (let ((path (plist-get parent :worktree)))
        (rename-file path (concat path "-offline")))
      (unwind-protect
          (save-window-excursion
            (setq dash (bndos-task--open-dashboard repo))
            (should (bndos-test-actions-text dash "landed (earlier)" 25))
            (should (bndos-test-actions-text dash "└─ child"))
            (should (bndos-test-actions-text dash "└─ tip"))
            (with-current-buffer dash
              (should-not (bndos-task--heading-position (plist-get parent :id)))
              (should (bndos-task--heading-position (plist-get child :id)))
              (should (bndos-task--heading-position (plist-get tip :id)))))
        (bndos-test-actions-cleanup dash)))))
