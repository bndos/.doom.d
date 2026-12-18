;;; bndos-task-dashboard-data.el --- Compact Scindo dashboard transport -*- lexical-binding: t; -*-

(require 'bndos-task-api)

(defun bndos-task-dashboard-data--apply-changes (dashboard changes)
  (let ((next (copy-hash-table dashboard)))
    (dolist (kind '("projects" "tasks" "sessions"))
      (let* ((change (gethash kind changes))
             (upserts (gethash "upserts" change))
             (removals (gethash "removals" change)))
        (when (or (> (hash-table-count upserts) 0) (> (length removals) 0))
          (let ((rows (copy-hash-table (gethash kind dashboard))))
            (mapc (lambda (id) (remhash id rows)) removals)
            (maphash (lambda (id row) (puthash id row rows)) upserts)
            (puthash kind rows next)))))
    next))

(defun bndos-task-dashboard-data-follow (path receive disconnected)
  "Follow PATH, publishing complete compact projections to RECEIVE.
Each connection owns its revision. Close a gapped connection so its
owner can reconnect and get a fresh snapshot."
  (let (dashboard revision stream invalid)
    (setq stream
          (bndos-task-api-follow
           path
           (lambda (event)
             (unless invalid
               (cond
                ((vectorp event) (funcall receive (bndos-task-dashboard-data-plist event)))
                ((and (equal (gethash "revision" event) 0) (gethash "dashboard" event))
                 (setq dashboard (gethash "dashboard" event) revision 0)
                 (funcall receive dashboard))
                ((and revision (equal (gethash "base_revision" event) revision)
                      (equal (gethash "revision" event) (1+ revision)))
                 (setq dashboard (bndos-task-dashboard-data--apply-changes
                                  dashboard (gethash "changes" event))
                       revision (1+ revision))
                 (funcall receive dashboard))
                (t (setq invalid t)
                   (delete-process stream)))))
           disconnected t))))

(defun bndos-task-dashboard-data-plist (value)
  "Convert a row VALUE to the task module's JSON plist representation."
  (cond ((hash-table-p value)
         (let (fields)
           (maphash (lambda (key item)
                      (push (intern (concat ":" key)) fields)
                      ;; Git's dirty flag distinguishes clean (false) from unknown (null).
                      (push (if (and (equal key "dirty") (eq item :false))
                                :false
                              (bndos-task-dashboard-data-plist item))
                            fields))
                    value)
           (nreverse fields)))
        ((vectorp value) (mapcar #'bndos-task-dashboard-data-plist value))
        ((eq value :false) nil)
        (t value)))

(defun bndos-task-dashboard-data-sessions (dashboard)
  (mapcar #'bndos-task-dashboard-data-plist (hash-table-values (gethash "sessions" dashboard))))

(defun bndos-task-dashboard-data-task (task &optional session)
  "Adapt compact TASK, optionally joined to SESSION, for the task view."
  (let ((id (plist-get task :session_id)))
    (append (list :compact t
                  :session (or session
                               (when id
                                 (list :id id :title (plist-get task :title)
                                       :harness (plist-get task :agent)
                                       :state (plist-get task :state)))))
            task)))

(defun bndos-task-dashboard-data-groups (dashboard)
  "Return DASHBOARD grouped by project for the existing task renderer."
  (cond
   ((hash-table-p dashboard)
    (let ((by-project (make-hash-table :test #'equal))
          (sessions (gethash "sessions" dashboard)))
      (maphash (lambda (_ task)
                 (push (bndos-task-dashboard-data-task
                        (bndos-task-dashboard-data-plist task)
                        (bndos-task-dashboard-data-plist (gethash (gethash "session_id" task) sessions)))
                       (gethash (gethash "project_id" task) by-project)))
               (gethash "tasks" dashboard))
      (cl-loop for id being the hash-keys of (gethash "projects" dashboard) using (hash-values project)
               collect (list :project (bndos-task-dashboard-data-plist project)
                             :tasks (nreverse (gethash id by-project))))))
   ((vectorp dashboard) (bndos-task-dashboard-data-plist dashboard))
   (t dashboard)))

(defun bndos-task-dashboard-data-project-path (id suffix)
  (concat "/v1/dashboard/projects/" (bndos-task-api-segment id) suffix))

(defun bndos-task-dashboard-data-detail-path (task)
  (bndos-task-dashboard-data-project-path
   (plist-get task :project_id) (concat "/tasks/" (bndos-task-api-segment (plist-get task :id)))))

(provide 'bndos-task-dashboard-data)
