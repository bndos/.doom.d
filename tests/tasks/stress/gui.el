;;; gui.el --- Instrument the disposable Doom GUI -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'server)

(defvar stress-root (or (getenv "BNDOS_STRESS_ROOT") (error "Missing stress root")))
(defvar stress-gui-frames nil)
(defvar stress-gui-input nil)
(defvar stress-gui-last-key nil)

(defun stress-record (name data)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region (concat (json-serialize data) "\n") nil
                  (expand-file-name name stress-root) t 'silent)))

(defun stress-open-dashboards (&optional graphical)
  "Open a dashboard per project. With GRAPHICAL, give each its own frame."
  (let ((repos (json-parse-string
                (with-temp-buffer
                  (insert-file-contents (expand-file-name "projects.json" stress-root))
                  (buffer-string))
                :array-type 'list)))
    (cl-loop for repo in repos for i from 1
             collect
             (let ((frame (if graphical
                              (make-frame (list (cons 'name (format "Stress project %d" i))
                                                '(width . 120) '(height . 35)))
                            (selected-frame))))
               (with-selected-frame frame
                 (switch-to-buffer (get-buffer-create (format "*Stress project %d*" i)))
                 (setq default-directory (file-name-as-directory repo))
                 (let ((default-directory (file-name-as-directory repo)))
                   (call-interactively #'bndos/task-dashboard))
                 (list frame (current-buffer)
                       (when (fboundp 'get-current-persp) (get-current-persp)))))
             into frames
             finally (setq stress-gui-frames frames)))
  (mapcar (lambda (entry)
            (list (frame-parameter (nth 0 entry) 'name)
                  (buffer-name (nth 1 entry))
                  (when (nth 2 entry) (safe-persp-name (nth 2 entry)))))
          stress-gui-frames))

(defun stress-resource-sample ()
  (stress-record
   "soak.jsonl"
   (list :time (float-time) :pid (emacs-pid) :buffers (length (buffer-list))
         :dashboards (length (bndos-task--dashboard-buffers))
         :timers (length timer-list) :idle_timers (length timer-idle-list)
         :processes (length (process-list))
         :streams (cl-count-if (lambda (process)
                                 (string-prefix-p "scindo-events" (process-name process)))
                               (process-list))
         :gc gcs-done :gc_seconds gc-elapsed)))

(defun stress-answer-prompts (command answers)
  "Invoke COMMAND interactively and enter ANSWERS into its minibuffers."
  (let ((prepare
         (lambda ()
           (unless answers (error "Unexpected prompt: %s" (minibuffer-prompt)))
           (delete-minibuffer-contents)
           (insert (pop answers))
           (push ?\r unread-command-events))))
    (add-hook 'minibuffer-setup-hook prepare)
    (unwind-protect
        (call-interactively command)
      (remove-hook 'minibuffer-setup-hook prepare))
    (when answers (error "Unused minibuffer answers: %S" answers))))

(defun stress-show-buffer (name)
  (unless (get-buffer name) (error "Missing buffer: %s" name))
  (switch-to-buffer name))

(defun stress-press-row (text key)
  "Press KEY on the first dashboard line containing TEXT."
  (goto-char (point-min))
  (unless (search-forward text nil t) (error "No row matching %s" text))
  (goto-char (match-beginning 0))
  (execute-kbd-macro (kbd key))
  (buffer-name))

(defvar stress-key-probe nil)
(defvar stress-input-frame nil)

(defun stress-probe-handle ()
  (interactive)
  (let ((latency (float-time)))
    (if (eq (current-buffer) stress-gui-input)
        (let ((last-command-event ?s)) (self-insert-command 1))
      (forward-line (if (eobp) -1 1)))
    (push (list :scheduled (car stress-gui-last-key)
                :enqueued (cdr stress-gui-last-key)
                :handled latency
                :dashboard (if (derived-mode-p 'bndos-task-dashboard-mode) t :false))
          stress-key-probe)
    (setq stress-gui-last-key nil)))

(defun stress-probe-tick (deadline period remaining input-window dashboard-window)
  (when (> remaining 0)
    (when (and (not stress-gui-last-key)
               (window-live-p input-window) (window-live-p dashboard-window))
      (select-window (if (zerop (% remaining 5)) dashboard-window input-window))
      (setq stress-gui-last-key (cons deadline (float-time)))
      (setq unread-command-events (append unread-command-events (list 'stress-probe-key))))
    (let ((next (+ deadline period)))
      (run-at-time (max 0 (- next (float-time))) nil #'stress-probe-tick
                   next period (1- remaining) input-window dashboard-window)))
  (when (= remaining 0)
    (stress-record "latency.jsonl" (vconcat (reverse stress-key-probe)))))

(defun stress-run-key-probe (count period)
  (unless stress-gui-frames (error "Open the project dashboards first"))
  (setq stress-key-probe nil stress-gui-last-key nil)
  (global-set-key [stress-probe-key] #'stress-probe-handle)
  (let* ((input-buffer (get-buffer-create "*Stress input*"))
         (input-window
          (frame-selected-window
           (if (frame-live-p stress-input-frame)
               stress-input-frame
             (setq stress-input-frame
                   (make-frame '((name . "Stress input") (width . 85) (height . 25)))))))
         (dashboard-frame (caar stress-gui-frames))
         (dashboard-window (frame-selected-window dashboard-frame))
         (started (+ (float-time) 0.1)))
    (set-window-buffer input-window input-buffer)
    (setq stress-gui-input input-buffer)
    (run-at-time 0.1 nil #'stress-probe-tick started period count input-window dashboard-window)))

(defun stress-reopen-dashboard ()
  "Kill and reopen one dashboard in its workspace."
  (when (and stress-gui-frames (not (bndos-task--input-busy-p)))
    (let* ((entry (car stress-gui-frames))
           (frame (car entry))
           (old (nth 1 entry))
           (repo (buffer-local-value 'bndos-task--project old)))
      (when (and (frame-live-p frame) (buffer-live-p old) repo)
        (with-selected-frame frame
          (kill-buffer old)
          (let ((origin (get-buffer-create " *stress reopen*")))
            (switch-to-buffer origin)
            (setq default-directory repo)
            (setf (nth 1 entry) (call-interactively #'bndos/task-dashboard))
            (kill-buffer origin)))
        (run-at-time 7 nil #'stress-resource-sample)))))

(defun stress-select-session (buffer id)
  (stress-show-buffer buffer)
  (goto-char (or (bndos-task--heading-position id 'bndos-task-session-id)
                 (bndos-task--heading-position id 'bndos-task-bound-session-id)
                 (error "Session %s is missing from %s" id buffer))))
