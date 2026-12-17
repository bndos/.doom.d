;;; bndos-task-dashboard-attention.el --- Session attention controls -*- lexical-binding: t; -*-

(require 'diff-mode)
(require 'magit-section)
(require 'vui)
(require 'bndos-task-agent)

(declare-function bndos-task-dashboard-refresh "bndos-task-dashboard")

(defface bndos-task-view-action
  '((((class color) (min-colors 88) (background light)) :foreground "#175574" :background "#edf3f6" :weight semibold)
    (((class color) (min-colors 88) (background dark)) :foreground "#b0d8eb" :background "#2a404d" :weight semibold)
    (t :inherit link))
  "Inline answer controls in the Sessions dashboard." :group 'bndos-task)

(defvar bndos-task-view-width 80
  "Available columns during a task dashboard render.")

(defvar-keymap bndos-task-view-action-map
  "TAB" #'magit-section-toggle
  "<backtab>" #'magit-section-cycle-global)

(defun bndos-task-view-line (text)
  "Make session metadata TEXT safe to occupy a single buffer line."
  (string-trim (replace-regexp-in-string "[[:cntrl:]]+" " " text)))

(defun bndos-task-view--send-answer (session request body)
  (let ((buffer (current-buffer)))
    (bndos-task-api-request
     "PUT" (bndos-task-agent-permission-path session request) body
     :callback (lambda (_result problem)
                 (when problem (message "%s" problem))
                 ;; A request can be answered in the console while this view
                 ;; is open. Re-read it even after a conflict.
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer (bndos-task-dashboard-refresh t)))))))

(defun bndos-task-view--button (label action)
  (vui-button (bndos-task-view-line label) :on-click action
              :max-width (max 8 (- bndos-task-view-width 5))
              :face 'bndos-task-view-action :keymap bndos-task-view-action-map))

(defun bndos-task-view--permit-button (session request label option)
  (bndos-task-view--button label
    (lambda () (bndos-task-view--send-answer session request (list :option_id option)))))

(defun bndos-task-view--question-button (session request label answer)
  (bndos-task-view--button label
    (lambda () (bndos-task-view--send-answer session request (list :answer answer)))))

(defun bndos-task-view--read-answer (content)
  "Read the structured answer for a canvas question's CONTENT."
  (let* ((options (mapcar (lambda (option)
                            (cons (format "%s [%s]" (plist-get option :label) (plist-get option :id))
                                  (plist-get option :id)))
                          (plist-get content :options)))
         (prompt (bndos-task-view-line (plist-get content :prompt))))
    (pcase (plist-get content :kind)
      ("form"
       (let ((answer (make-hash-table :test #'equal)))
         (dolist (field (plist-get content :fields))
           (let ((value (read-string (format "%s — %s: " prompt (plist-get field :label)))))
             (when (and (plist-get field :required) (string-blank-p value))
               (user-error "%s requires a value" (plist-get field :label)))
             (when (or (plist-get field :required) (not (string-empty-p value)))
               (puthash (plist-get field :id) value answer))))
         answer))
      ("rank"
       (vconcat (cl-loop while options
                         for choice = (completing-read (format "%s — next: " prompt) options nil t)
                         for option = (assoc choice options)
                         collect (cdr option)
                         do (setq options (delq option options)))))
      ((or "choice" "select_rows")
       (when (equal (plist-get content :kind) "select_rows")
         (setq options (mapcar (lambda (row)
                                 (cons (format "%s [%s]" (string-join (plist-get row :cells) " / ")
                                               (plist-get row :id))
                                       (plist-get row :id)))
                               (plist-get content :rows))))
       (vconcat (delete-dups (mapcar (lambda (label) (cdr (assoc label options)))
                                    (completing-read-multiple (concat prompt ": ") options nil t))))))))

(defun bndos-task-view--question-actions (session request content)
  (pcase (plist-get content :kind)
    ((and "choice" (guard (not (plist-get content :multiple))))
     (cl-loop for option in (plist-get content :options)
              collect (bndos-task-view--question-button session request
                                                        (plist-get option :label) (plist-get option :id))))
    ((or "confirm" "approve_plan" "accept_diff")
     (let ((kind (plist-get content :kind)))
       (append
        (when (equal kind "accept_diff")
          (list (bndos-task-view--button "View diff"
                   (lambda ()
                     (with-current-buffer (get-buffer-create "*Session question diff*")
                       (let ((inhibit-read-only t))
                         (erase-buffer)
                         (insert (plist-get content :patch))
                         (diff-mode)
                         (setq buffer-read-only t)
                         (goto-char (point-min))
                         (display-buffer (current-buffer))))))))
        (list (bndos-task-view--question-button session request
                                                (pcase kind ("approve_plan" "Approve")
                                                       ("accept_diff" "Accept") (_ "Yes")) t)
              (bndos-task-view--question-button session request
                                                (if (equal kind "confirm") "No" "Decline") :false)))))
    ((or "choice" "form" "rank" "select_rows")
     (list (bndos-task-view--button
            (pcase (plist-get content :kind)
              ("form" "Fill in") ("rank" "Rank options") (_ "Select answers"))
            (lambda ()
              (let ((answer (bndos-task-view--read-answer content)))
                (when (and (equal (plist-get content :kind) "choice") (seq-empty-p answer))
                  (user-error "Select at least one option"))
                (bndos-task-view--send-answer session request (list :answer answer)))))))))

(defun bndos-task-view--attention-text (text &optional face)
  (vui-text
   (with-temp-buffer
     (let ((fill-prefix "    ")
           (fill-column (max 20 bndos-task-view-width)))
       (insert fill-prefix (bndos-task-view-line text))
       (fill-region-as-paragraph (point-min) (point-max))
       (buffer-string)))
   :face face))

(defun bndos-task-view--attention-item (subject location title prompt buttons &optional steps)
  (vui-fragment
   (vui-text "    ")
   (vui-text (bndos-task-view-line subject) :face 'bold)
   (vui-text (concat "   " (bndos-task-view-line location)) :face 'shadow)
   (vui-newline)
   (bndos-task-view--attention-text title (when prompt 'bold))
   (vui-newline)
   (when prompt
     (vui-fragment (bndos-task-view--attention-text prompt) (vui-newline)))
   (cl-loop for step in steps
            collect (vui-fragment (vui-text (concat "      • " (bndos-task-view-line (plist-get step :label))))
                                  (vui-newline)))
   (vui-text "    ")
   (vui-flex :width bndos-task-view-width :indent 4 :spacing 2 :wrap t buttons)
   (vui-newline) (vui-newline)))

(defun bndos-task-view-attention (session fallback location)
  "Return VUI rows for SESSION's pending permission and canvas questions."
  (let ((id (plist-get session :id))
        (subject (or (plist-get session :title) fallback))
        (pending (plist-get session :pending)))
    (append
     (when-let* ((request (plist-get pending :id)))
       (list
        (bndos-task-view--attention-item
         subject location (or (bndos-task-get pending :tool_call :title) "Permission requested") nil
         (append
          (cl-loop for option in (plist-get pending :options)
                   collect (bndos-task-view--permit-button id request
                                                          (plist-get option :name) (plist-get option :optionId)))
          (list (bndos-task-view--permit-button id request "Dismiss" nil))))))
     (cl-loop for (_canvas entries) on (plist-get session :canvases) by #'cddr append
              (cl-loop for entry in entries
                       for request = (plist-get entry :question_id)
                       for component = (plist-get entry :component)
                       for content = (plist-get component :content)
                       when (and request (not (or (plist-member entry :answer)
                                                  (plist-get entry :withdrawn_at))))
                       append
                       (when-let* ((actions (bndos-task-view--question-actions id request content)))
                         (list (bndos-task-view--attention-item
                                subject location (plist-get component :title) (plist-get content :prompt)
                                actions (plist-get content :items)))))))))

(provide 'bndos-task-dashboard-attention)
