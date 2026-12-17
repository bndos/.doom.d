;;; bndos/ein/autoload/markdown.el -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ein-worksheet)
(require 'markdown-ts-appear)
(require 'markdown-ts-appear-mathjax)

(declare-function bndos-markdown-enable-image-fontification-h "bndos/markdown/autoload/mode")
(declare-function bndos-markdown-ensure-parsers "bndos/markdown/autoload/mode")
(declare-function markdown-ts-appear-table--render "markdown-ts-appear-table" (&optional width))

(cl-defstruct bndos-ein-markdown--rendering
  source appearance spans overlays)

(defvar-local bndos-ein-markdown--cache nil
  "Renderings by EIN cell, owned by the worksheet's base buffer.")
(defvar-local bndos-ein-markdown--snapshot nil
  "Last worksheet text, active cell, and display context.")

(defvar-local bndos-ein-markdown--timer nil
  "Pending refresh of this worksheet window outside redisplay.")

(defconst bndos-ein-markdown--properties
  '(face display invisible line-prefix wrap-prefix before-string after-string
    help-echo priority)
  "Display properties safe to transfer from a scratch Markdown buffer.")

(defun bndos-ein-markdown--formula-spans ()
  "Return relative spans for math recognized by the file renderer."
  (cl-loop for (kind beg end body-beg body-end)
           in (markdown-ts-appear-mathjax--scan (point-min) (point-max))
           for display = (not (eq kind 'inline))
           collect (list (1- beg) (1- end)
                         (append (list 'face 'markdown-ts-latex
                                       'priority 2
                                       'bndos-ein-markdown-formula
                                       (cons (buffer-substring-no-properties body-beg body-end)
                                             display))
                                 (when display '(line-prefix "    "))))))

(defun bndos-ein-markdown--preview-formula (overlay formula)
  "Request FORMULA without blocking and update OVERLAY if it is still valid."
  (when (and markdown-ts-appear-enable-math-preview
             (get-buffer-window (current-buffer) t)
             (display-images-p)
             (markdown-ts-appear-mathjax--bundle))
    (let* ((body (car formula))
           (display (cdr formula))
           (source (buffer-substring-no-properties (overlay-start overlay)
                                                   (overlay-end overlay)))
           (ready
            (lambda (entry)
              (when-let* ((buffer (overlay-buffer overlay)))
                (with-current-buffer buffer
                  (when (equal source (buffer-substring-no-properties
                                       (overlay-start overlay) (overlay-end overlay)))
                    (when-let* ((image (markdown-ts-appear-mathjax--image overlay entry)))
                      (overlay-put overlay 'display image))))))))
      (overlay-put overlay 'markdown-ts-appear-mathjax--key
                   (markdown-ts-appear-mathjax--key body display))
      (when-let* ((entry (markdown-ts-appear-mathjax-render body display ready)))
        (funcall ready entry)))))

(defun bndos-ein-markdown--spans (source directory width)
  "Render SOURCE in isolation and return its relative display spans."
  (with-temp-buffer
    (setq default-directory directory)
    (insert source)
    ;; Native ATX heading fontification excludes the node's final newline.
    ;; Give it the same terminator as the worksheet, but project only SOURCE.
    (let ((source-end (point))
          (markdown-ts-appear-auto-start nil)
          (markdown-ts-appear-enable-math-preview nil)
          (markdown-ts-appear-table-zebra-stripe nil)
          (markdown-ts-appear-diagram-renderers nil))
      (unless (bolp)
        (insert "\n"))
      (delay-mode-hooks (markdown-ts-mode))
      (font-lock-mode 1)
      (bndos-markdown-enable-image-fontification-h)
      (markdown-ts-appear-mode 1)
      (font-lock-ensure)
      (when (eq markdown-ts-appear-table-style 'wrapped)
        (markdown-ts-appear-table--render width))
      (let (spans)
        ;; Keep each display replacement whole even when face or other
        ;; properties change in the middle of its source.
        (dolist (property bndos-ein-markdown--properties)
          (let ((pos (point-min)))
            (while (< pos source-end)
              (let ((end (next-single-property-change pos property nil source-end)))
                (when-let* ((value (get-text-property pos property)))
                  (push (list (1- pos) (1- end) (list property value)) spans))
                (setq pos end)))))
        (dolist (overlay (overlays-in (point-min) source-end))
          (let (props)
            (dolist (property bndos-ein-markdown--properties)
              (when-let* ((value (overlay-get overlay property)))
                (push property props)
                (push value props)))
            (when (and props (< (overlay-start overlay) source-end))
              (push (list (1- (overlay-start overlay))
                          (1- (min (overlay-end overlay) source-end))
                          (nreverse props))
                    spans))))
        (nconc (nreverse spans) (bndos-ein-markdown--formula-spans))))))

(defun bndos-ein-markdown--clear (rendering)
  (mapc #'delete-overlay (bndos-ein-markdown--rendering-overlays rendering))
  (setf (bndos-ein-markdown--rendering-overlays rendering) nil))

(defun bndos-ein-markdown--project (rendering start)
  "Show RENDERING at START, accounting for EIN's overlay moves."
  (let ((spans (bndos-ein-markdown--rendering-spans rendering))
        (overlays (bndos-ein-markdown--rendering-overlays rendering)))
    (unless (and (= (length spans) (length overlays))
                 (cl-every (lambda (span overlay)
                             (and (eq (overlay-buffer overlay) (current-buffer))
                                  (= (overlay-start overlay) (+ start (nth 0 span)))
                                  (= (overlay-end overlay) (+ start (nth 1 span)))))
                           spans overlays))
      (bndos-ein-markdown--clear rendering)
      (setf (bndos-ein-markdown--rendering-overlays rendering)
            (mapcar (lambda (span)
                      (pcase-let ((`(,beg ,end ,properties) span))
                        (let ((overlay (make-overlay (+ start beg) (+ start end) nil t)))
                          (overlay-put overlay 'bndos-ein-markdown t)
                          (while properties
                            (overlay-put overlay (pop properties) (pop properties)))
                          (when-let* ((formula (overlay-get overlay 'bndos-ein-markdown-formula)))
                            (bndos-ein-markdown--preview-formula overlay formula))
                          overlay)))
                    spans)))))

(defun bndos-ein-markdown--render-cell (beg end appearance previous)
  (let* ((source (buffer-substring-no-properties beg end))
         (rendering
          (if (and previous
                   (equal source (bndos-ein-markdown--rendering-source previous))
                   (equal appearance (bndos-ein-markdown--rendering-appearance previous)))
              previous
            (when previous (bndos-ein-markdown--clear previous))
            (make-bndos-ein-markdown--rendering
             :source source :appearance appearance
             :spans (bndos-ein-markdown--spans source default-directory (car appearance))))))
    (bndos-ein-markdown--project rendering beg)
    rendering))

(defun bndos-ein-markdown--project-view (active appearance view old)
  "Update projected cells in VIEW, leaving ACTIVE editable."
  (let ((cache (make-hash-table :test #'eq)))
    (dolist (cell (ein:worksheet-get-cells ein:%worksheet%))
      (when (ein:markdowncell-p cell)
        (let ((previous (and old (gethash cell old)))
              (beg (ein:cell-input-pos-min cell))
              (end (ein:cell-input-pos-max cell)))
          (cond
           ((eq cell active)
            (when previous
              (bndos-ein-markdown--clear previous)
              (puthash cell previous cache)))
           ((and beg end (< beg end)
                 (or (null view) (and (< beg (cdr view)) (> end (car view)))))
            (puthash cell (bndos-ein-markdown--render-cell beg end appearance previous)
                     cache))))))
    (when old
      (maphash (lambda (cell rendering)
                 (unless (gethash cell cache)
                   (bndos-ein-markdown--clear rendering)))
               old))
    cache))

(defun bndos-ein-markdown--refresh (position width &optional view defer)
  "Project inactive Markdown cells in VIEW with source showing at POSITION.
VIEW is a buffer range, or nil to display the entire worksheet.
DEFER is the window to refresh after redisplay if its rendering is stale."
  (when (and ein:%worksheet% (ein:worksheet-get-ewoc))
    (save-restriction
      (widen)
      (let* ((base (or (buffer-base-buffer) (current-buffer)))
             (cell (ein:worksheet-get-current-cell :pos position :noerror t
                                                   :cell-p #'ein:markdowncell-p))
             (active (and cell (<= (ein:cell-input-pos-min cell) position
                                   (ein:cell-input-pos-max cell))
                          cell))
             (appearance (list width custom-enabled-themes
                               (face-background 'default nil t) default-directory))
             (key (list (current-buffer) (buffer-chars-modified-tick) appearance view))
             (snapshot (buffer-local-value 'bndos-ein-markdown--snapshot base))
             (old (buffer-local-value 'bndos-ein-markdown--cache base)))
        ;; Compare ACTIVE by identity.  Cell objects refer back to the worksheet.
        (unless (and (eq active (car snapshot)) (equal key (cdr snapshot)))
          (if defer
              (progn
                ;; Reveal at point immediately.  Rebuilding the surrounding
                ;; display can wait while the user is typing or scrolling.
                (when-let* ((active) (old) (rendering (gethash active old)))
                  (when (bndos-ein-markdown--rendering-overlays rendering)
                    (bndos-ein-markdown--clear rendering)
                    (with-current-buffer base
                      (setq bndos-ein-markdown--snapshot nil))))
                (unless (timerp bndos-ein-markdown--timer)
                  (setq bndos-ein-markdown--timer
                        (run-with-idle-timer 0.05 nil #'bndos-ein-markdown--refresh-window
                                             defer (current-buffer)))))
            (let ((cache (bndos-ein-markdown--project-view active appearance view old)))
              (with-current-buffer base
                (setq bndos-ein-markdown--cache cache
                      bndos-ein-markdown--snapshot (cons active key))))))))))

(defun bndos-ein-markdown--refresh-view (window &optional defer)
  (let* ((position (window-point window))
         (height (window-body-height window))
         (view (save-excursion
                 (save-restriction
                   (widen)
                   ;; Include room for automatic scrolling on this redisplay.
                   (goto-char (window-start window))
                   (let ((lines (+ height (/ height 4))))
                     (forward-line lines)
                     (unless (<= (window-start window) position (point))
                       (goto-char position)
                       (forward-line (/ height 2))))
                   (let ((end (point)))
                     (forward-line (- (+ height (/ height 2))))
                     (cons (point) end))))))
    (bndos-ein-markdown--refresh
     position (max 1 (window-max-chars-per-line window 'markdown-ts-appear-table))
     view defer)))

(defun bndos-ein-markdown--refresh-window (window buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq bndos-ein-markdown--timer nil)
      (when (and (window-live-p window) (eq (window-buffer window) buffer))
        (bndos-ein-markdown--refresh-view window)))))

(defun bndos-ein-markdown--redisplay (window)
  ;; Redisplay can follow an asynchronous output update or a window resize.
  ;; Creating and fontifying a scratch buffer here can reenter redisplay.
  (bndos-ein-markdown--refresh-view window window))

(defun bndos-ein-markdown--post-command ()
  (when (eq (window-buffer (selected-window)) (current-buffer))
    (bndos-ein-markdown--refresh-view (selected-window) (selected-window))))

(defun bndos-ein-markdown--teardown ()
  (when (timerp bndos-ein-markdown--timer)
    (cancel-timer bndos-ein-markdown--timer)
    (setq bndos-ein-markdown--timer nil))
  (when bndos-ein-markdown--cache
    (maphash (lambda (_cell rendering) (bndos-ein-markdown--clear rendering))
             bndos-ein-markdown--cache)
    (setq bndos-ein-markdown--cache nil
          bndos-ein-markdown--snapshot nil)))

;;;###autoload
(defun bndos-ein-markdown-setup-h ()
  "Render inactive Markdown cells in an EIN worksheet."
  (bndos-markdown-ensure-parsers)
  (unless (eq buffer-invisibility-spec t)
    (add-to-invisibility-spec 'markdown-ts--markup))
  (add-hook 'pre-redisplay-functions #'bndos-ein-markdown--redisplay nil t)
  (add-hook 'post-command-hook #'bndos-ein-markdown--post-command 90 t)
  (add-hook 'change-major-mode-hook #'bndos-ein-markdown--teardown nil t)
  (add-hook 'kill-buffer-hook #'bndos-ein-markdown--teardown nil t))
