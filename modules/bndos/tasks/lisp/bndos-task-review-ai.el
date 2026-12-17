;;; bndos-task-review-ai.el --- Managed AI review runs -*- lexical-binding: t; -*-

(require 'bndos-task-store)

(declare-function bndos-task-review--refs "bndos-task-review")
(declare-function bndos-task-review--require-thread "bndos-task-review")
(declare-function bndos-task-review--ensure "bndos-task-review")
(declare-function bndos-task-review-render "bndos-task-review")
(declare-function bndos-task-draft "bndos-task-review")
(declare-function bndos-task-read-harness "bndos-task-dashboard")
(declare-function bndos-task--agent-options "bndos-task-dashboard")
(declare-function bndos-task--read-option "bndos-task-dashboard")
(defvar bndos-task-review-key)
(defvar bndos-task-review--base)
(defvar bndos-task-review--ai)

(defcustom bndos-task-review-ai-instructions nil
  "Instructions to include in managed AI reviews."
  :type '(choice (const nil) string) :group 'bndos-task)

(defcustom bndos-task-review-ai-harness "codex"
  "Default read-only harness for AI review runs."
  :type 'string :group 'bndos-task)

(defun bndos-task-review-ai--run (key)
  (seq-find (lambda (run) (equal (bndos-task-get run :plan :kind) "ai"))
            (sort (bndos-task-store-run key '(:action "list"))
                  (lambda (a b) (string> (plist-get a :created_at) (plist-get b :created_at))))))

(defun bndos-task-review-ai--show (run)
  (when run
    (let ((buffer (get-buffer-create (format "*Scindo review %s*" (plist-get run :id)))))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "Review %s\n%s\n\n" (plist-get run :id) (plist-get run :state)))
          (when-let* ((err (plist-get run :error))) (insert err "\n"))
          (when-let* ((summary (bndos-task-get run :result :summary))) (insert summary "\n\n"))
          (cl-loop for finding in (bndos-task-get run :result :findings)
                   for i from 1 do
                   (insert (format "%d. %s:%s\n%s\n\n" i (plist-get finding :path)
                                   (plist-get finding :start_line) (plist-get finding :body))))
          (special-mode)))
      (display-buffer buffer))))

(defun bndos-task-review-ai--watch (review key id)
  (when (buffer-live-p review)
    (bndos-task-store-run
     key (list :action "get" :id id)
     (lambda (run problem)
       (when (buffer-live-p review)
         (if problem
             (message "%s" problem)
           (with-current-buffer review
             (let ((state (plist-get run :state)))
               (setq bndos-task-review--ai (list :id id :agent (bndos-task-get run :plan :harness)
                                                 :status state :message state))
               (bndos-task-review-render)
               (if (member state '("preparing" "queued" "working" "waiting"))
                   (run-at-time 2 nil #'bndos-task-review-ai--watch review key id)
                 (bndos-task-review-ai--show run))))))))))

(defun bndos/task-review-ai-review (&optional edit)
  "Run a managed review of the task's committed changes. With EDIT, edit instructions."
  (interactive "P")
  (let* ((review (bndos-task-review--ensure))
         (key (buffer-local-value 'bndos-task-review-key review))
         (row (bndos-task-store-row key))
         (base (or (plist-get (buffer-local-value 'bndos-task-review--base review) :merge-base)
                   (user-error "Choose a parent before running an AI review")))
         (current (bndos-task-review-ai--run key)))
    (if (member (plist-get current :state) '("preparing" "queued" "working" "waiting"))
        (bndos-task-review-ai--watch review key (plist-get current :id))
      (let* ((harness (read-string "Read-only review harness: " bndos-task-review-ai-harness))
             (choices (bndos-task--agent-options harness (plist-get row :repo)))
             (model (bndos-task--read-option "Model" (plist-get choices :models) "configured default"))
             (start (lambda (instructions)
                      (let* ((id (bndos-task-new-id "ai"))
                             (plan (list :kind "ai" :base base :harness harness :model model
                                         :instructions instructions :paths [])))
                        (bndos-task-store-run
                         key (list :action "start" :id id :plan plan)
                         (lambda (_run problem)
                           (if problem
                               (message "%s" problem)
                             (bndos-task-review-ai--watch review key id))))))))
        (if edit
            (bndos-task-draft "AI review instructions" nil start bndos-task-review-ai-instructions t)
          (funcall start (or bndos-task-review-ai-instructions "")))))))

(defun bndos/task-review-ai-review-with-instructions ()
  (interactive)
  (bndos/task-review-ai-review t))

(defun bndos/task-review-ai-cancel ()
  "Cancel the latest AI review for this task."
  (interactive)
  (let* ((key (buffer-local-value 'bndos-task-review-key (bndos-task-review--ensure)))
         (run (or (bndos-task-review-ai--run key) (user-error "No AI review found"))))
    (bndos-task-store-run key (list :action "cancel" :id (plist-get run :id)))))

(defun bndos/task-review-apply-suggestion ()
  "Apply a suggestion from the latest AI review after Scindo checks its revision."
  (interactive)
  (let* ((review (bndos-task-review--ensure))
         (key (buffer-local-value 'bndos-task-review-key review))
         (run (bndos-task-review-ai--run key))
         (choices (cl-loop for finding in (bndos-task-get run :result :findings)
                           for index from 0
                           when (plist-get finding :suggestion)
                           collect (cons (format "%s:%d [%d] %s" (plist-get finding :path)
                                                 (plist-get finding :start_line) (1+ index)
                                                 (car (split-string (plist-get finding :body) "\n")))
                                         index))))
    (unless choices (user-error "No suggestions in the latest managed AI review"))
    (let ((selection (completing-read "Apply suggestion: " choices nil t)))
      (when (yes-or-no-p (format "Apply %s? " selection))
        (bndos-task-store-run key (list :action "apply_suggestion" :id (plist-get run :id)
                                       :finding (cdr (assoc selection choices))
                                       :expected_head (plist-get run :head)))
        (with-current-buffer review (revert-buffer t t t))))))

(provide 'bndos-task-review-ai)
