;;; bndos/ein/autoload/notebook.el -*- lexical-binding: t; -*-

;;;###autoload
(defun bndos-ein-notebook-evil-h ()
  "Start notebooks in normal state."
  (when (bound-and-true-p evil-mode)
    (evil-local-mode 1)
    (evil-normal-state)))


;;; Python cell buffers

;;;###autoload
(defun bndos-ein-python-cell-buffer-p ()
  "Non-nil in EIN's per-cell Python edit buffers."
  (and (derived-mode-p 'python-mode)
       (string-match-p "\\` \\*ein: .*\\[python\\]\\'" (buffer-name))))

;;;###autoload
(define-minor-mode bndos-ein-python-cell-mode
  "Keys for EIN Python cell buffers."
  :keymap (define-keymap "M-RET" #'bndos/ein-run-cell-and-next))

;;;###autoload
(defun bndos-ein-python-cell-setup-h ()
  (when (bndos-ein-python-cell-buffer-p)
    (bndos-ein-python-cell-mode 1)
    (bndos-ein-python-lsp-setup)))

(defun bndos-ein--delete-backing-file-h ()
  (when buffer-file-name
    (ignore-errors (delete-file buffer-file-name))))

;;;###autoload
(defun bndos-ein-kill-cell-without-saving-a (buffer)
  "Let EIN kill Python cell BUFFER without offering to save its backing file.
The file only exists for language servers; the content belongs to the notebook."
  (with-current-buffer buffer
    (bndos-ein-python-cell-buffer-p)))

(defun bndos-ein--copilot-reopen ()
  "Make Copilot reopen the cell under its new backing-file URI."
  (when (and buffer-file-name
             (bound-and-true-p copilot-mode)
             (fboundp 'copilot--ensure-doc-open))
    (when (boundp 'copilot--opened-buffers)
      (setq copilot--opened-buffers (delq (current-buffer) copilot--opened-buffers)))
    (copilot--ensure-doc-open)))

;;;###autoload
(defun bndos-ein-python-lsp-setup ()
  "Give this Python cell buffer a backing file and attach lsp-proxy to it."
  (when (and (bndos-ein-python-cell-buffer-p)
             (require 'lsp-proxy nil t))
    (let ((new-file (not buffer-file-name)))
      (when new-file
        (make-directory bndos-ein-lsp-temp-dir t)
        (setq-local buffer-file-name
                    (file-name-concat bndos-ein-lsp-temp-dir
                                      (concat (secure-hash 'sha1 (buffer-name)) ".py"))
                    buffer-offer-save nil
                    auto-save-default nil
                    create-lockfiles nil)
        (add-hook 'kill-buffer-hook #'bndos-ein--delete-backing-file-h nil t))
      (let ((write-region-inhibit-fsync t))
        (write-region (point-min) (point-max) buffer-file-name nil 'silent))
      (cond ((not (bound-and-true-p lsp-proxy-mode)) (lsp-proxy-mode 1))
            (new-file (lsp-proxy-mode -1) (lsp-proxy-mode 1)))
      (bndos-ein--copilot-reopen))))


;;; Locating cells and notebook buffers

(defun bndos-ein--notebook-name (&optional buffer)
  "Return the notebook buffer name that BUFFER (an edit or notebook buffer) belongs to."
  (let ((name (string-trim-left (buffer-name buffer))))
    (when (and (string-prefix-p "*ein: " name)
               (string-match "\\.ipynb\\*" name))
      (substring name 0 (match-end 0)))))

(defun bndos-ein--notebook-buffer ()
  "Return the notebook buffer owning the current edit or notebook buffer."
  (or (buffer-base-buffer)
      (when-let* ((name (bndos-ein--notebook-name)))
        (get-buffer name))))

;;; Navigation

(defun bndos-ein--close-duplicate-edit-windows (edit-buffer notebook-buffer keep-window)
  "Replace windows showing EDIT-BUFFER (other than KEEP-WINDOW) with NOTEBOOK-BUFFER."
  (dolist (window (window-list nil 'no-minibuf))
    (when (and (not (eq window keep-window))
               (eq (window-buffer window) edit-buffer))
      (if (one-window-p)
          (set-window-buffer window notebook-buffer)
        (delete-window window)))))

;;;###autoload
(defun bndos-ein-goto-next-input (&optional anchor-cell)
  "Move to the next input cell, from a notebook or a cell edit buffer.
With ANCHOR-CELL, move relative to that cell rather than the notebook's current
ewoc node, which can drift while an indirect edit buffer is rendering."
  (when-let* ((origin (current-buffer))
              (notebook (bndos-ein--notebook-buffer)))
    (ignore-errors
      (with-timeout (1 nil)
        (unless (eq origin notebook)
          (set-window-buffer (selected-window) notebook)
          (bndos-ein--close-duplicate-edit-windows origin notebook (selected-window)))
        (when-let* ((window (get-buffer-window notebook)))
          (select-window window))
        (with-current-buffer notebook
          (if anchor-cell
              (if-let* ((next (ein:cell-next anchor-cell)))
                  (ein:cell-goto next)
                (message "No next input"))
            (when-let* ((node (ein:worksheet-get-current-ewoc-node)))
              (ein:worksheet-goto-next-input node))))))))

(defvar ein:%worksheet%)

;;;###autoload
(defun bndos/ein-run-cell-and-next ()
  "Execute a code cell and advance, or advance from a Markdown cell."
  (interactive)
  (if (and (bndos-ein-python-cell-buffer-p) (not ein:%worksheet%))
      (progn
        (call-interactively #'ein:worksheet-execute-cell)
        (bndos-ein-goto-next-input))
    (call-interactively #'ein:worksheet-execute-cell-and-goto-next)))
