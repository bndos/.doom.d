;;; bndos-task-canvas.el --- Render managed Scindo canvases -*- lexical-binding: t; -*-

(require 'agent-ui)
(require 'agent-ui-parts)
(require 'bndos-task-api)
(require 'seq)

(defvar-local bndos-task-canvas--session nil)
(defvar-local bndos-task-canvas--document nil)
(defvar-local bndos-task-canvas--cursor nil)
(defvar-local bndos-task-canvas--stream nil)
(defvar-local bndos-task-canvas--retry nil)
(defvar-local bndos-task-canvas--snapshot nil)
(defvar-local bndos-task-canvas--submitting nil)

(defun bndos-task-canvas--path (suffix)
  (concat "/v1/sessions/" (bndos-task-api-segment bndos-task-canvas--session) suffix))

(defun bndos-task-canvas--status (status)
  (setq header-line-format (list " " status)))

(defun bndos-task-canvas--section (name)
  ;; Scindo permits 64-character names. Reserve "." for renderer IDs.
  (if (<= (length name) 60) name
    (concat "." (substring (secure-hash 'sha256 name) 0 59))))

(defun bndos-task-canvas--steps (items)
  ;; Agent UI uses the step name as its identity. Scindo labels may repeat.
  (seq-map (lambda (item)
             (list :name (gethash "label" item) :status (gethash "state" item)))
           items))

(defun bndos-task-canvas--display (component &optional parent)
  "Translate a display COMPONENT. Scope its ID under PARENT in a panel."
  (let* ((id (concat parent (when parent ".") (gethash "id" component)))
         (title (gethash "title" component))
         (content (gethash "content" component))
         (kind (gethash "kind" content))
         (items (gethash "items" content)))
    (append
     (list :id id :title title)
     (pcase kind
       ("progress"
        (list :type "progress" :value (gethash "completed" content)
              :max (gethash "total" content) :label (gethash "detail" content)))
       ("steps" (list :type "steps" :steps (bndos-task-canvas--steps items)))
       ("table"
        (list :type "table" :columns (append (gethash "headings" content) nil)
              :rows (seq-map (lambda (row) (append row nil)) (gethash "rows" content))))
       ("stats"
        (list :type "stats"
              :figures (seq-map (lambda (item)
                                 (list :label (gethash "label" item) :value (gethash "value" item)
                                       :change (gethash "detail" item) :good "none"))
                               items)))
       ("gauge"
        (list :type "gauge" :value (gethash "value" content) :min (gethash "min" content)
              :max (gethash "max" content) :unit (gethash "unit" content)))
       ("chart"
        (let ((samples (gethash "samples" content)))
          (list :type "chart" :kind "bar"
                :labels (seq-map (lambda (sample) (gethash "label" sample)) samples)
                :values (seq-map (lambda (sample) (gethash "value" sample)) samples))))
       ("timeline"
        (list :type "table" :columns '("Time" "Milestone")
              :rows (seq-map (lambda (item) (list (gethash "at" item) (gethash "label" item))) items)))
       ("files"
        (list :type "table" :columns '("Path" "Detail")
              :rows (seq-map (lambda (item) (list (gethash "path" item) (gethash "detail" item))) items)))
       ("log"
        (let* ((lines (append (gethash "lines" content) nil))
               (count (max 1 (length lines))))
          (list :type "log" :lines lines :show count :keep count)))
       ("diff" (list :type "text" :text (gethash "patch" content)))
       ("markdown" (list :type "text" :text (gethash "source" content)))
       ("text" (list :type "text" :text (gethash "text" content)))
       ("code"
        (list :type "code" :code (gethash "text" content) :caption (gethash "language" content)))
       ("image"
        (list :type "text" :text (concat (gethash "alt" content) "\n" (gethash "url" content))))
       ("panel"
        (list :type "panel"
              :children (seq-map (lambda (child) (bndos-task-canvas--display child id))
                                 (gethash "children" content))))
       (_ (list :type "text" :text (format "Unsupported component: %s" kind)))))))

(defun bndos-task-canvas--question (entry)
  "Translate question ENTRY into display content and a local answer button."
  (let* ((component (gethash "component" entry))
         (content (gethash "content" component))
         (id (gethash "id" component))
         (question (gethash "question_id" entry))
         (answer (gethash "answer" entry))
         (detail
          (pcase (gethash "kind" content)
            ("approve_plan" (list :type "steps" :steps (bndos-task-canvas--steps (gethash "items" content))))
            ("accept_diff" (list :type "text" :text (gethash "patch" content)))
            ("select_rows"
             (list :type "table" :columns (append (gethash "headings" content) nil)
                   :rows (seq-map (lambda (row) (append (gethash "cells" row) nil))
                                  (gethash "rows" content)))))))
    (list :type "panel" :id id :title (gethash "title" component)
          :children
          (delq nil (list (list :id (concat id ".prompt") :type "text" :text (gethash "prompt" content))
                          (when detail (append (list :id (concat id ".detail")) detail))
                          (when answer
                            (list :id (concat id ".answer") :type "text" :face "muted"
                                  :text (concat "Answered: " (json-serialize answer))))))
          :actions
          (when (and (not answer)
                     (member (gethash "kind" content)
                             '("confirm" "choice" "form" "rank" "approve_plan" "accept_diff" "select_rows")))
            (list (list :label "Answer" :prompt question :help "Answer through Scindo"))))))

(defun bndos-task-canvas--component-id (entry)
  (gethash "id" (gethash "component" entry)))

(defun bndos-task-canvas--show (name entry)
  (let ((agent-ui-display-function #'ignore)
        (agent-ui-max-components (max 64 agent-ui-max-components))
        (section (bndos-task-canvas--section name)))
    (condition-case err
        (agent-ui-show
         (if (gethash "question_id" entry)
             (bndos-task-canvas--question entry)
           (bndos-task-canvas--display (gethash "component" entry)))
         :canvas (current-buffer) :section section)
      (agent-ui-error
       (agent-ui-show
        (list :type "text" :id (bndos-task-canvas--component-id entry)
              :title (gethash "title" (gethash "component" entry)) :text (error-message-string err))
        :canvas (current-buffer) :section section)))))

(defun bndos-task-canvas--make-section (name)
  (let ((agent-ui-display-function #'ignore))
    (agent-ui-section (current-buffer) (bndos-task-canvas--section name) :title name)))

(defun bndos-task-canvas--clear (name)
  ;; Retain the main section so clearing a document leaves its window open.
  (if (equal name "main")
      (agent-ui-clear :canvas (current-buffer) :section name)
    (agent-ui-remove-section (current-buffer) (bndos-task-canvas--section name)))
  (remhash name bndos-task-canvas--document))

(defun bndos-task-canvas--changed (name change)
  (let ((entries (gethash name bndos-task-canvas--document)))
    (pcase (gethash "op" change)
      ("put"
       (let* ((entry (gethash "entry" change))
              (id (bndos-task-canvas--component-id entry))
              (pos (cl-position id entries :test #'equal :key #'bndos-task-canvas--component-id)))
         (unless entries (bndos-task-canvas--make-section name))
         (bndos-task-canvas--show name entry)
         (if pos (setf (nth pos entries) entry)
           (puthash name (append entries (list entry)) bndos-task-canvas--document))))
      ("remove"
       (let ((id (gethash "id" change)))
         (agent-ui-remove id :canvas (current-buffer) :section (bndos-task-canvas--section name))
         (puthash name (cl-remove id entries :test #'equal :key #'bndos-task-canvas--component-id)
                  bndos-task-canvas--document)))
      ("clear"
       (unless (eq (gethash name bndos-task-canvas--document 'absent) 'absent)
         (bndos-task-canvas--clear name))))))

(defun bndos-task-canvas--find-question (id)
  (catch 'found
    (maphash (lambda (name entries)
               (when-let* ((entry (cl-find id entries :test #'equal
                                           :key (lambda (item) (gethash "question_id" item)))))
                 (throw 'found (cons name entry))))
             bndos-task-canvas--document)
    nil))

(defun bndos-task-canvas--event (event)
  (let ((seq (gethash "seq" event)))
    (when (> seq bndos-task-canvas--cursor)
      (pcase (gethash "type" event)
        ("canvas_changed" (bndos-task-canvas--changed (gethash "canvas" event) (gethash "change" event)))
        ("canvas_answered"
         (let ((id (gethash "question_id" event)))
           (when-let* ((location (bndos-task-canvas--find-question id)))
             (puthash "answer" (gethash "answer" event) (cdr location))
             (bndos-task-canvas--show (car location) (cdr location)))
           (remhash id bndos-task-canvas--submitting))))
      (setq bndos-task-canvas--cursor seq))))

(defun bndos-task-canvas--reset (snapshot)
  (dolist (name (hash-table-keys bndos-task-canvas--document))
    (bndos-task-canvas--clear name))
  (maphash (lambda (name entries)
             (bndos-task-canvas--make-section name)
             (puthash name (append entries nil) bndos-task-canvas--document)
             (seq-do (lambda (entry) (bndos-task-canvas--show name entry)) entries))
           (gethash "canvases" snapshot))
  (setq bndos-task-canvas--cursor (gethash "cursor" snapshot)))

(defun bndos-task-canvas--stop ()
  (when bndos-task-canvas--retry (cancel-timer bndos-task-canvas--retry))
  (let ((stream bndos-task-canvas--stream))
    (setq bndos-task-canvas--stream nil bndos-task-canvas--retry nil)
    (when (and stream (process-live-p stream)) (delete-process stream))))

(defun bndos-task-canvas--disconnected (buffer process)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq process bndos-task-canvas--stream)
        (setq bndos-task-canvas--stream nil)
        (bndos-task-canvas--status "Reconnecting to Scindo…")
        (setq bndos-task-canvas--retry
              (run-at-time 1 nil (lambda ()
                                   (when (buffer-live-p buffer)
                                     (with-current-buffer buffer
                                       (setq bndos-task-canvas--retry nil)
                                       (bndos-task-canvas--follow))))))))))

(defun bndos-task-canvas--follow ()
  (let ((buffer (current-buffer)))
    (condition-case err
        (progn
          (setq bndos-task-canvas--stream
                (bndos-task-api-follow
                 (bndos-task-canvas--path (format "/events?after=%d" bndos-task-canvas--cursor))
                 (lambda (event)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer (bndos-task-canvas--event event))))
                 (lambda (process) (bndos-task-canvas--disconnected buffer process))
                 t))
          (bndos-task-canvas--status "Scindo session canvas"))
      (error (bndos-task-canvas--status (error-message-string err))))))

(defun bndos-task-canvas-refresh ()
  "Reload this canvas from Scindo and resume following its journal."
  (interactive)
  (bndos-task-canvas--stop)
  (bndos-task-canvas--status "Loading Scindo canvas…")
  (let ((buffer (current-buffer))
        (request (setq bndos-task-canvas--snapshot (cons nil nil))))
    (condition-case err
        (bndos-task-api-request
         "GET" (bndos-task-canvas--path "/canvases") nil :native t
         :callback
         (lambda (value problem)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (when (eq request bndos-task-canvas--snapshot)
                 (if problem
                     (bndos-task-canvas--status problem)
                   (bndos-task-canvas--reset value)
                   (bndos-task-canvas--follow)))))))
      (error (bndos-task-canvas--status (error-message-string err))))))

(defun bndos-task-canvas--choices (items label)
  (seq-map (lambda (item)
             (let ((id (gethash "id" item)))
               (cons (format "%s [%s]" (funcall label item) id) id)))
           items))

(defun bndos-task-canvas--pick-many (prompt choices minimum &optional all)
  "Read distinct CHOICES in order. Require MINIMUM choices, or ALL."
  (let (selected done)
    (while (and choices (not done))
      (let* ((done-option (when (and (not all) (>= (length selected) minimum)) "Done"))
             (choice (completing-read prompt (append choices (when done-option '(("Done"))))
                                      nil t nil nil done-option)))
        (cond ((and done-option (equal choice done-option)) (setq done t))
              ((assoc choice choices)
               (push (cdr (assoc choice choices)) selected)
               (setq choices (assoc-delete-all choice choices)))
              (t (user-error "Choose an option")))))
    (vconcat (nreverse selected))))

(defun bndos-task-canvas--read-answer (content)
  (let* ((question (gethash "prompt" content))
         (prompt (concat question " "))
         (kind (gethash "kind" content))
         (choices (bndos-task-canvas--choices
                   (gethash "options" content) (lambda (item) (gethash "label" item)))))
    (pcase kind
      ("choice"
       (if (eq (gethash "multiple" content) t)
           (bndos-task-canvas--pick-many prompt choices 1)
         (or (cdr (assoc (completing-read prompt choices nil t) choices))
             (user-error "Choose an option"))))
      ("rank" (bndos-task-canvas--pick-many prompt choices 0 t))
      ("select_rows"
       (bndos-task-canvas--pick-many
        prompt (bndos-task-canvas--choices
                (gethash "rows" content) (lambda (row) (string-join (gethash "cells" row) " | "))) 0))
      ((or "confirm" "approve_plan" "accept_diff") (if (yes-or-no-p question) t :false))
      ("form"
       (let ((answer (make-hash-table :test #'equal)))
         (seq-doseq (field (gethash "fields" content))
           (let* ((label (gethash "label" field))
                  (required (eq (gethash "required" field) t))
                  (field-prompt (format "%s%s: " label (if required " (required)" "")))
                  (value (read-string field-prompt)))
             (while (and required (string-blank-p value))
               (setq value (read-string field-prompt)))
             (puthash (gethash "id" field) value answer)))
         answer))
      (_ (user-error "Unsupported Scindo question: %s" kind)))))

(defun bndos-task-canvas--answer (id _submit _key)
  "Handle the local Agent UI button for Scindo question ID."
  (let* ((buffer (current-buffer))
         (entry (cdr (bndos-task-canvas--find-question id))))
    (unless (and entry (not (gethash "answer" entry))
                 (not (gethash id bndos-task-canvas--submitting)))
      (user-error "Scindo question is no longer available"))
    (let ((answer (bndos-task-canvas--read-answer (gethash "content" (gethash "component" entry)))))
      ;; The stream can resolve the question while the minibuffer is open.
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((current (cdr (bndos-task-canvas--find-question id))))
            (unless (and current (not (gethash "answer" current))
                         (not (gethash id bndos-task-canvas--submitting)))
              (user-error "Scindo question was answered while you were editing")))
          (puthash id t bndos-task-canvas--submitting)
          (condition-case err
              (bndos-task-api-request
               "PUT" (bndos-task-canvas--path (concat "/permissions/" (bndos-task-api-segment id)))
               (list :answer answer)
               :callback
               (lambda (_value problem)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (remhash id bndos-task-canvas--submitting)
                     (when problem
                       (message "%s" problem)
                       (when (string-prefix-p "Scindo HTTP 409:" problem)
                         (bndos-task-canvas-refresh)))))))
            (error
             (remhash id bndos-task-canvas--submitting)
             (signal (car err) (cdr err)))))))))

(defun bndos-task-canvas-buffer (id)
  "Return the live Agent UI buffer for Scindo session ID, starting it if needed."
  (let ((buffer (agent-ui-canvas (concat "Scindo session " id))))
    (with-current-buffer buffer
      (unless bndos-task-canvas--session
        (setq-local bndos-task-canvas--session id
                    bndos-task-canvas--document (make-hash-table :test #'equal)
                    bndos-task-canvas--submitting (make-hash-table :test #'equal)
                    agent-ui-answer-function #'bndos-task-canvas--answer)
        (add-hook 'kill-buffer-hook #'bndos-task-canvas--stop nil t)
        (use-local-map (copy-keymap (current-local-map)))
        (keymap-local-set "g" #'bndos-task-canvas-refresh)
        (bndos-task-canvas--make-section "main")
        (bndos-task-canvas-refresh)))
    buffer))

;;;###autoload
(defun bndos/task-canvas (id)
  "Open the live canvas for Scindo session ID."
  (interactive
   (list (completing-read "Scindo session: "
                          (mapcar (lambda (session) (plist-get session :id))
                                  (bndos-task-api-request "GET" "/v1/sessions"))
                          nil t)))
  (pop-to-buffer (bndos-task-canvas-buffer id)))

(provide 'bndos-task-canvas)
;;; bndos-task-canvas.el ends here
