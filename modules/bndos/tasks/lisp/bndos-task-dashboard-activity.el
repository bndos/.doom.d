;;; bndos-task-dashboard-activity.el --- Live activity for dashboard rows -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'bndos-task-dashboard-attention)

(defvar bndos-task-watch-mode)
(defvar-local bndos-task-activity--entries nil)

(cl-defstruct (bndos-task-activity--entry (:constructor bndos-task-activity--entry))
  process positions sequence group text)

(defun bndos-task-activity--update (entry event)
  "Update ENTRY from an agent message chunk or tool title in EVENT."
  (let* ((sequence (plist-get event :seq))
         (update (plist-get event :update))
         (kind (plist-get update :sessionUpdate))
         (chunk (and (equal kind "agent_message_chunk")
                     (bndos-task-get update :content :text)))
         (title (and (member kind '("tool_call" "tool_call_update"))
                     (plist-get update :title)))
         (group (and (stringp chunk) (cons kind (plist-get update :messageId)))))
    (when (and (integerp sequence)
               (> sequence (or (bndos-task-activity--entry-sequence entry) 0)))
      (setf (bndos-task-activity--entry-sequence entry) sequence)
      (cond
       ((stringp chunk)
        (let ((previous (and (equal group (bndos-task-activity--entry-group entry))
                             (bndos-task-activity--entry-text entry))))
          (setf (bndos-task-activity--entry-text entry)
                (if (>= (length previous) 2048) previous
                  (concat previous (substring chunk 0 (min (length chunk) (- 2048 (length previous))))))
                (bndos-task-activity--entry-group entry) group)))
       ((and (stringp title) (not (string-blank-p title)))
        (setf (bndos-task-activity--entry-text entry) title
              (bndos-task-activity--entry-group entry) nil))
       ((or update (equal (plist-get event :type) "prompt_started"))
        (setf (bndos-task-activity--entry-group entry) nil))))))

(defun bndos-task-activity-text (id)
  (when-let* ((entry (and bndos-task-activity--entries (gethash id bndos-task-activity--entries))))
    (bndos-task-activity--entry-text entry)))

(defun bndos-task-activity--paint (id entry)
  (when-let* ((text (bndos-task-activity--entry-text entry))
              (line (bndos-task-view-line text))
              ((not (string-empty-p line))))
    (with-silent-modifications
      (pcase-dolist (`(,start ,end ,width) (bndos-task-activity--entry-positions entry))
        (when (and (< start (point-max))
                   (equal (car-safe (get-text-property start 'bndos-task-latest)) id))
          (let ((display (propertize (truncate-string-to-width line width nil nil t)
                                     'face 'bndos-task-view-idle)))
            (unless (equal display (get-text-property start 'display))
              (put-text-property start end 'display display))))))))

(defun bndos-task-activity--current-p (id entry)
  (and bndos-task-activity--entries
       (eq entry (gethash id bndos-task-activity--entries))))

(defun bndos-task-activity--start (id entry)
  (let ((buffer (current-buffer))
        (path (concat "/v1/sessions/" (bndos-task-api-segment id))))
    (bndos-task-api-request
     "GET" path nil
     :callback
     (lambda (session _problem)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when (bndos-task-activity--current-p id entry)
             (if-let* ((cursor (plist-get session :cursor)))
                 (progn
                   (setf (bndos-task-activity--entry-process entry)
                         (bndos-task-api-follow
                          (format "%s/events?after=%d" path cursor)
                          (lambda (event)
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (when (bndos-task-activity--current-p id entry)
                                  (let ((before (bndos-task-activity--entry-text entry)))
                                    (bndos-task-activity--update entry event)
                                    (unless (equal before (bndos-task-activity--entry-text entry))
                                      (bndos-task-activity--paint id entry)))))))
                          (lambda (_)
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (when (bndos-task-activity--current-p id entry)
                                  (remhash id bndos-task-activity--entries)))))))
                   (when (> cursor 0)
                     (bndos-task-api-request
                      "GET" (format "%s/transcript?after=%d" path (max 0 (- cursor 32))) nil :native 'ndjson
                      :callback
                      (lambda (events _problem)
                        (when (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (when (and (bndos-task-activity--current-p id entry)
                                       (not (bndos-task-activity--entry-sequence entry)))
                              (dolist (event events)
                                (when (<= (plist-get event :seq) cursor)
                                  (bndos-task-activity--update entry event)))
                              (bndos-task-activity--paint id entry))))))))
               (remhash id bndos-task-activity--entries)))))))))

(defun bndos-task-activity--remove (id entry)
  (remhash id bndos-task-activity--entries)
  (when-let* ((process (bndos-task-activity--entry-process entry)))
    (when (process-live-p process) (delete-process process))))

(defun bndos-task-activity-stop ()
  "Stop the current dashboard's activity feeds."
  (when bndos-task-activity--entries
    (maphash #'bndos-task-activity--remove bndos-task-activity--entries)
    (setq bndos-task-activity--entries nil)))

(defun bndos-task-activity-sync ()
  "Follow working sessions in displayed, unfolded dashboard rows."
  (if (and (bound-and-true-p bndos-task-watch-mode)
           (get-buffer-window (current-buffer) 'visible))
      (let ((positions (make-hash-table :test #'equal)))
        (cl-loop for pos = (point-min) then end
                 while (< pos (point-max))
                 for end = (next-single-property-change pos 'bndos-task-latest nil (point-max))
                 for slot = (get-text-property pos 'bndos-task-latest)
                 when (and slot (not (invisible-p pos)))
                 do (push (list pos end (cdr slot)) (gethash (car slot) positions)))
        (when bndos-task-activity--entries
          (maphash (lambda (id entry)
                     (unless (gethash id positions) (bndos-task-activity--remove id entry)))
                   bndos-task-activity--entries))
        (when (> (hash-table-count positions) 0)
          (unless bndos-task-activity--entries
            (setq bndos-task-activity--entries (make-hash-table :test #'equal)))
          (maphash
           (lambda (id ranges)
             (let ((entry (gethash id bndos-task-activity--entries)))
               (if entry
                   (progn
                     (setf (bndos-task-activity--entry-positions entry) ranges)
                     (bndos-task-activity--paint id entry))
                 (setq entry (bndos-task-activity--entry :positions ranges))
                 (puthash id entry bndos-task-activity--entries)
                 (bndos-task-activity--start id entry))))
           positions)))
    (bndos-task-activity-stop)))

(provide 'bndos-task-dashboard-activity)
