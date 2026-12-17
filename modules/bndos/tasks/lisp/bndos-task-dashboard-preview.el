;;; bndos-task-dashboard-preview.el --- Daemon operation previews -*- lexical-binding: t; -*-

(require 'button)

(defvar-local bndos-task-preview--apply nil)

(defvar-keymap bndos-task-preview-mode-map
  :parent special-mode-map
  "a" #'bndos-task-preview-apply
  "TAB" #'forward-button
  "<backtab>" #'backward-button
  "RET" #'push-button)

(define-derived-mode bndos-task-preview-mode special-mode "Task Preview"
  "Read a daemon preview and confirm its operation."
  (setq-local truncate-lines nil
              word-wrap t))

(defun bndos-task-preview-heading (text)
  (insert (propertize text 'face 'bndos-task-view-heading) "\n"))

(defun bndos-task-preview-button (label action)
  (insert-text-button label 'follow-link t 'action (lambda (_) (funcall action))))

(defun bndos-task-preview-render (title render &optional apply)
  "Render TITLE and call RENDER in the current preview buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (setq bndos-task-preview--apply apply
          header-line-format
          (propertize (if apply "  a Apply   TAB buttons   q close" "  TAB buttons   q close")
                      'face 'shadow))
    (insert (propertize title 'face 'bndos-task-view-title) "\n\n")
    (funcall render)
    (when apply
      (insert "\n")
      (bndos-task-preview-button "Apply (a)" #'bndos-task-preview-apply)
      (insert "\n"))
    (goto-char (point-min))))

(defun bndos-task-preview-open (name title render &optional apply mode)
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (funcall (or mode #'bndos-task-preview-mode))
      (bndos-task-preview-render title render apply))
    (pop-to-buffer buffer)
    buffer))

(defun bndos-task-preview-apply ()
  "Confirm and submit this preview once."
  (interactive)
  (unless bndos-task-preview--apply (user-error "No unapplied preview here"))
  (when (yes-or-no-p "Apply this plan? ")
    (let ((apply bndos-task-preview--apply))
      (setq bndos-task-preview--apply nil)
      (funcall apply (current-buffer)))))

(provide 'bndos-task-dashboard-preview)
