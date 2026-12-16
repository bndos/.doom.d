;;; bndos-task-dashboard-session.el --- Session lifecycle commands -*- lexical-binding: t; -*-

(require 'bndos-task-dashboard)
(require 'bndos-task-dashboard-preview)
(require 'transient)

(defun bndos-task-session--path (id)
  (concat "/v1/sessions/" (bndos-task-api-segment id)))

(defun bndos-task-session--current ()
  (let ((id (plist-get (bndos-task--session-at-point) :id)))
    (unless id (user-error "No managed session on this row"))
    (bndos-task-api-request "GET" (bndos-task-session--path id))))

(defun bndos-task-session-action (action)
  "Perform lifecycle ACTION on the selected session."
  (let* ((session (bndos-task-session--current))
         (id (plist-get session :id))
         (title (or (plist-get session :title) id))
         (fields
          (pcase action
            ((or "stop" "restart")
             (when (plist-get session :active_prompt)
               (unless (yes-or-no-p (format "%s %s and cancel outstanding work? "
                                            (capitalize action) title))
                 (user-error "Cancelled"))
               '(:force t)))
            ("rename" (list :title (read-string "Session title: " title)))
            ("describe" (list :note (read-string "Session note: " (plist-get session :note))))
            ("remove"
             (unless (yes-or-no-p (format "Move %s to Trash? " title))
               (user-error "Cancelled")))
            ("purge"
             (unless (equal (plist-get session :state) "removed")
               (user-error "Move this session to Trash before purging"))
             (unless (yes-or-no-p (format "Permanently delete %s? " title))
               (user-error "Cancelled"))
             '(:purge t :confirm t))
            ("unbind"
             (unless (yes-or-no-p (format "Unbind %s from its task? " title))
               (user-error "Cancelled")))))
         (result (bndos-task-api-request
                  "POST" (concat (bndos-task-session--path id) "/lifecycle")
                  (cons :action (cons (if (equal action "purge") "remove" action) fields)))))
    (message "%s · %s" title (if (plist-get result :purged) "purged"
                              (plist-get result :state)))
    result))

(defun bndos-task-session-stop () (interactive) (bndos-task-session-action "stop"))
(defun bndos-task-session-resume () (interactive) (bndos-task-session-action "resume"))
(defun bndos-task-session-restart () (interactive) (bndos-task-session-action "restart"))
(defun bndos-task-session-rename () (interactive) (bndos-task-session-action "rename"))
(defun bndos-task-session-note () (interactive) (bndos-task-session-action "describe"))
(defun bndos-task-session-archive () (interactive) (bndos-task-session-action "archive"))
(defun bndos-task-session-unarchive () (interactive) (bndos-task-session-action "unarchive"))
(defun bndos-task-session-trash () (interactive) (bndos-task-session-action "remove"))
(defun bndos-task-session-restore () (interactive) (bndos-task-session-action "restore"))
(defun bndos-task-session-purge () (interactive) (bndos-task-session-action "purge"))
(defun bndos-task-session-unbind () (interactive) (bndos-task-session-action "unbind"))

(defun bndos-task-session--open-view (view)
  (require 'bndos-task-watch)
  (bndos-task-watch-mode 1)
  (let ((buffer (get-buffer-create (format "*tasks: %s*" view))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'bndos-task-dashboard-mode)
        (bndos-task-dashboard-mode)
        (setq bndos-task--dashboard-view view
              default-directory temporary-file-directory)
        (bndos-task-dashboard-accept-view nil))
      (bndos-task-watch-project)
      (bndos-task-dashboard-refresh))
    (pop-to-buffer-same-window buffer)
    buffer))

(defun bndos-task-session-archived-view ()
  (interactive)
  (bndos-task-session--open-view "archived"))

(defun bndos-task-session-trash-view ()
  (interactive)
  (bndos-task-session--open-view "trash"))

(defun bndos-task-session--bulk-apply (buffer request selection)
  (with-current-buffer buffer
    (bndos-task-preview-render "Applying bulk session action…" #'ignore))
  (bndos-task-api-request
   "POST" "/v1/sessions/bulk" (append request (list :selection selection))
   :callback
   (lambda (value problem)
     (when (buffer-live-p buffer)
       (with-current-buffer buffer
         (bndos-task-preview-render
          "Bulk session results"
          (lambda ()
            (if problem
                (insert (propertize problem 'face 'warning) "\n")
              (dolist (row (plist-get value :results))
                (insert (format "%s  %s\n" (plist-get row :id)
                                (or (plist-get row :error)
                                    (if (plist-get row :changed) "Changed" "Unchanged")))))))))))))

(defun bndos-task-session-bulk-preview (action filter)
  "Show the daemon's candidates for ACTION and FILTER."
  (let* ((request (list :action action :filter filter))
         (result (bndos-task-api-request "POST" "/v1/sessions/bulk" request))
         (candidates (plist-get result :candidates))
         (selection (vconcat (mapcar (lambda (row)
                                      (list :id (plist-get row :id) :cursor (plist-get row :cursor)))
                                    candidates))))
    (bndos-task-preview-open
     "*Bulk session preview*" (format "%s %d sessions" (if (equal action "remove") "Trash" "Archive")
                                     (length candidates))
     (lambda ()
       (unless candidates (insert "No matching sessions.\n"))
       (dolist (row candidates)
         (insert (propertize (bndos-task-view-line (or (plist-get row :title) (plist-get row :id)))
                             'face 'bold)
                 (format "  [%s]\n  %s\n  %s\n\n" (plist-get row :state)
                         (plist-get row :cwd) (plist-get row :id)))))
     (when candidates
       (lambda (buffer) (bndos-task-session--bulk-apply buffer request selection))))))

(defun bndos-task-session-bulk ()
  "Filter sessions and preview a bulk archive or move to Trash."
  (interactive)
  (let* ((action (completing-read "Bulk action: " '("archive" "remove") nil t))
         (current (or (bndos-task--project-at-point) bndos-task--project bndos-task--filter-project))
         (project (completing-read "Project: " (cons "Any project" (bndos-task-known-projects))
                                   nil t nil nil (or current "Any project")))
         (days (read-string "Stopped for at least N days (blank for any): "))
         (imported (y-or-n-p "Only imported legacy sessions? "))
         (filter (append (unless (equal project "Any project") (list :project (directory-file-name project)))
                         (unless (string-blank-p days)
                           (unless (string-match-p "\\`[0-9]+\\'" days)
                             (user-error "Days must be a nonnegative integer"))
                           (list :stopped_older_than_days (string-to-number days)))
                         (when imported '(:imported_legacy t)))))
    (unless filter (user-error "Specify at least one bulk filter"))
    (bndos-task-session-bulk-preview action filter)))

(transient-define-prefix bndos/task-dashboard-session-menu ()
  "Session actions"
  [["Run"
    ("s" "Stop" bndos-task-session-stop)
    ("r" "Resume" bndos-task-session-resume)
    ("R" "Restart" bndos-task-session-restart)]
   ["Edit"
    ("n" "Rename" bndos-task-session-rename)
    ("e" "Edit note" bndos-task-session-note)
    ("d" "Unbind from task" bndos-task-session-unbind)]
   ["File"
    ("a" "Archive" bndos-task-session-archive)
    ("u" "Unarchive" bndos-task-session-unarchive)
    ("x" "Move to Trash" bndos-task-session-trash)
    ("t" "Restore from Trash" bndos-task-session-restore)
    ("X" "Purge from Trash" bndos-task-session-purge)]
   ["Browse"
    ("A" "Archived view" bndos-task-session-archived-view)
    ("T" "Trash view" bndos-task-session-trash-view)
    ("L" "Active dashboards" bndos/task-dashboard-all)
    ("b" "Bulk actions" bndos-task-session-bulk)]])

(provide 'bndos-task-dashboard-session)
