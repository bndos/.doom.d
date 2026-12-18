;;; bndos-task-watch.el --- Scindo dashboard events and permission notices -*- lexical-binding: t; -*-

(require 'bndos-task-dashboard)

(defvar bndos-task-watch--stream nil)
(defvar bndos-task-watch--timer nil)
(defvar-local bndos-task-watch--project-stream nil)
(defvar bndos-task-watch--claims (make-hash-table :test #'equal))
(defvar bndos-task-watch-mode)

(defun bndos-task-watch--notify (text)
  (message "%s" text)
  (when (fboundp 'ns-do-applescript)
    (let ((print-escape-newlines t))
      (ignore-errors
        (ns-do-applescript
         (format "display notification %s with title \"Tasks\"" (prin1-to-string text)))))))

(defun bndos-task-watch--consider (snapshot sessions)
  (let ((pending (append
                  (cl-loop for group in snapshot append
                           (mapcar (lambda (task) (plist-get task :session))
                                   (plist-get group :tasks)))
                  sessions))
        (seen (make-hash-table :test #'equal)))
    (dolist (session pending)
      (when-let* ((permission (plist-get session :pending))
                  (id (plist-get session :id))
                  (path (bndos-task-agent-permission-path id (plist-get permission :id))))
        (puthash path t seen)
        (unless (or (gethash path bndos-task-watch--claims)
                    (when-let* ((buffer (gethash id bndos-task-agent--shells)))
                      (get-buffer-window buffer t)))
          (puthash path t bndos-task-watch--claims)
          (bndos-task-api-request
           "POST" (concat path "/notification") nil
           :callback
           (lambda (claim problem)
             (cond
              (problem (remhash path bndos-task-watch--claims))
              ((plist-get claim :claimed)
               (bndos-task-watch--notify
                (format "%s is waiting for permission. Use ! on the task dashboard."
                        (or (plist-get session :title)
                            (file-name-nondirectory (directory-file-name (plist-get session :cwd)))
                            id))))))))))

    (maphash (lambda (path _)
               (unless (gethash path seen) (remhash path bndos-task-watch--claims)))
             bndos-task-watch--claims)))

(defun bndos-task-watch--stop-project ()
  (let ((stream bndos-task-watch--project-stream))
    (setq bndos-task-watch--project-stream nil)
    (when (process-live-p stream)
      (delete-process stream))))

(defun bndos-task-watch--reconnecting ()
  (unless bndos-task--problem
    (setq bndos-task--problem "Reconnecting to Scindo…")
    (bndos-task--schedule-view)))

(defun bndos-task-watch-project ()
  "Start the scoped event stream for a project or session history dashboard."
  (when (and (or bndos-task--project bndos-task--dashboard-view)
             (not (process-live-p bndos-task-watch--project-stream)))
    (let ((buffer (current-buffer)))
      (condition-case nil
          (setq bndos-task-watch--project-stream
                (bndos-task-dashboard-data-follow
                 (bndos-task--dashboard-path "/v1/dashboard/events" bndos-task--project bndos-task--dashboard-view)
                 (lambda (snapshot)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer (bndos-task-dashboard-queue-view snapshot))))
                 (lambda (process)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when (eq process bndos-task-watch--project-stream)
                         (setq bndos-task-watch--project-stream nil)
                         (bndos-task-watch--reconnecting)))))))
        (file-error nil)))
    (add-hook 'kill-buffer-hook #'bndos-task-watch--stop-project nil t)
    (add-hook 'change-major-mode-hook #'bndos-task-watch--stop-project nil t)))

(defun bndos-task-watch--sync-activity ()
  (dolist (buffer (bndos-task--dashboard-buffers))
    (with-current-buffer buffer (bndos-task-activity-sync))))

(defun bndos-task-watch-check ()
  "Connect to the dashboard event stream and refresh standalone sessions."
  (condition-case nil
      (progn
        (unless (process-live-p bndos-task-watch--stream)
          (bndos-task-api-check-version)
          (setq bndos-task-watch--stream
                (bndos-task-dashboard-data-follow
                 "/v1/dashboard/events" #'bndos-task-dashboard-accept-snapshot
                 (lambda (process)
                   (when (eq process bndos-task-watch--stream)
                     (setq bndos-task-watch--stream nil)
                     (when-let* ((buffer (get-buffer bndos-task-dashboard-buffer)))
                       (with-current-buffer buffer
                         (bndos-task-watch--reconnecting))))))))
        (unless (hash-table-p bndos-task--snapshot)
          (bndos-task-dashboard-refresh-sessions)))
    (file-error nil))
  (dolist (buffer (bndos-task--dashboard-buffers))
    (with-current-buffer buffer
      (bndos-task-watch-project)
      (bndos-task-activity-sync))))

(define-minor-mode bndos-task-watch-mode
  "Follow Scindo tasks and report pending permissions."
  :global t :group 'bndos-task
  (if bndos-task-watch-mode
      (unless bndos-task-watch--timer
        (add-hook 'bndos-task-dashboard-snapshot-hook #'bndos-task-watch--consider)
        (add-hook 'window-configuration-change-hook #'bndos-task-watch--sync-activity)
        (setq bndos-task-watch--timer (run-at-time 0 5 #'bndos-task-watch-check)))
    (remove-hook 'bndos-task-dashboard-snapshot-hook #'bndos-task-watch--consider)
    (remove-hook 'window-configuration-change-hook #'bndos-task-watch--sync-activity)
    (when bndos-task-watch--timer (cancel-timer bndos-task-watch--timer))
    (let ((stream bndos-task-watch--stream))
      (setq bndos-task-watch--stream nil)
      (when (process-live-p stream) (delete-process stream)))
    (dolist (buffer (bndos-task--dashboard-buffers))
      (with-current-buffer buffer
        (bndos-task-watch--stop-project)
        (bndos-task-activity-stop)))
    (setq bndos-task-watch--timer nil)))

(provide 'bndos-task-watch)
