;;; bndos-task-dashboard-session.el --- Session lifecycle commands -*- lexical-binding: t; -*-

(require 'bndos-task-dashboard)
(require 'bndos-task-dashboard-preview)
(require 'bndos-task-watch)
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
         (path (concat (bndos-task-session--path id) "/lifecycle"))
         (request (cons :action (cons (if (equal action "purge") "remove" action) fields)))
         (result (condition-case nil
                     (bndos-task-api-request "POST" path request)
                   (bndos-task-api-children-running
                    (let ((choice (completing-read "Running child sessions: " '("keep" "stop") nil t)))
                      (bndos-task-api-request "POST" path (append request (list :children choice))))))))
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

(defun bndos-task-session--model-ids (catalog)
  (let ((models (plist-get catalog :models))
        (options (seq-find (lambda (option) (equal (plist-get option :category) "model"))
                           (plist-get catalog :config_options))))
    (delete-dups
     (delq nil
           (mapcar (lambda (row)
                     (or (plist-get row :model) (plist-get row :modelId)
                         (plist-get row :value) (plist-get row :id)))
                   (append (if (keywordp (car-safe models))
                               (plist-get models :availableModels) models)
                           (cl-mapcan (lambda (option)
                                        (copy-sequence (or (plist-get option :options) (list option))))
                                      (plist-get options :options))))))))

(defun bndos-task-session--read-model (catalog &optional default optional)
  (let ((model (completing-read (if optional "Model (blank for harness default): " "Model: ")
                                (bndos-task-session--model-ids catalog) nil nil nil nil default)))
    (cond ((not (string-blank-p model)) model)
          (optional nil)
          (t (user-error "Enter a model")))))

(defun bndos-task-session-change-model (&optional one-turn)
  "Save a model for this session, or with ONE-TURN send a prompt with an override."
  (interactive)
  (let* ((session (bndos-task-session--current))
         (path (bndos-task-session--path (plist-get session :id)))
         (catalog (bndos-task-api-request "GET" (concat path "/models")))
         (model (bndos-task-session--read-model catalog (plist-get session :model))))
    (if one-turn
        (let ((prompt (read-string (format "Prompt for %s: " model))))
          (when (string-blank-p prompt) (user-error "Enter a prompt"))
          (bndos-task-api-request "POST" (concat path "/prompts")
                                  (list :text prompt :config (list :model model))))
      (let ((result (bndos-task-api-request "PUT" (concat path "/config")
                                            (list :model model) :headers '("X-Session-Client: Emacs"))))
        (bndos-task-agent-report-result
         (format "%s · %s" model
                 (if (member "model" (plist-get result :applies_on_resume))
                     "takes effect on resume" "saved for future turns"))
         result)
        result))))

(defun bndos-task-session-model-next-prompt ()
  "Send a single prompt with a model override."
  (interactive)
  (bndos-task-session-change-model t))

(defun bndos-task-session--child (reviewer)
  (let* ((session (bndos-task-session--current))
         (task (bndos-task--key-at-point-or-nil))
         (path (bndos-task-session--path (plist-get session :id)))
         (role (if reviewer "reviewer"
                 (completing-read "Helper role: " '("explorer" "fixer" "second-opinion" "custom") nil t)))
         (context (completing-read "Context: " '("fresh" "read-parent") nil t nil nil "fresh"))
         (caps (bndos-task-api-request "GET" "/v1/harnesses"))
         (harnesses (cl-loop for cap in caps
                             when (and (or (not reviewer) (plist-get cap :read_only))
                                       (or (equal context "fresh") (plist-get cap :read_parent)))
                             collect (plist-get cap :id)))
         (parent-harness (plist-get session :harness))
         (cwd (plist-get session :cwd)))
    (unless harnesses (user-error "No harness supports this role and context"))
    (let* ((harness (completing-read "Harness: " harnesses nil t nil nil
                                     (or (car (member parent-harness harnesses)) (car harnesses))))
           (catalog (if (equal harness parent-harness)
                        (bndos-task-api-request "GET" (concat path "/models"))
                      (when-let* ((repo (or (bndos-task--project-at-point)
                                            (locate-dominating-file cwd ".git"))))
                        (bndos-task-api-project "models" repo :harness harness :refresh :false))))
           (model (bndos-task-session--read-model catalog nil t))
           (instructions (read-string (if reviewer "What should the reviewer check? " "Helper instructions: ")))
           (child (bndos-task-api-request
                   "POST" (concat path "/children")
                   (list :role role :context context :harness harness :model model
                         :inputs (list :instructions instructions)))))
      (when (and reviewer task) (bndos-task-review-watch-findings task))
      (message "Started %s · %s" role (plist-get child :id))
      child)))

(defun bndos-task-session-ask-reviewer ()
  "Ask a reviewer to review the session's task."
  (interactive)
  (bndos-task-session--child t))

(defun bndos-task-session-spawn-helper ()
  "Start a linked helper session."
  (interactive)
  (bndos-task-session--child nil))

(defun bndos-task-session-fork (&optional at-turn)
  "Fork the selected session. With AT-TURN, choose a completed turn."
  (interactive "P")
  (let* ((path (bndos-task-session--path (plist-get (bndos-task-session--current) :id)))
         (turns (when at-turn
                  (delete-dups (cl-loop for event in (bndos-task-api-request
                                                     "GET" (concat path "/transcript") nil :native 'ndjson)
                                        when (equal (plist-get event :type) "prompt_finished")
                                        collect (plist-get event :prompt_id)))))
         (turn (when at-turn
                 (unless turns (user-error "This session has no completed turns"))
                 (completing-read "Fork through turn: " turns nil t)))
         (child (bndos-task-api-request "POST" (concat path "/fork")
                                        (if turn (list :turn turn) (make-hash-table)))))
    (message "Forked session · %s" (plist-get child :id))
    child))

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
   ["Models and helpers"
    ("m" "Change model" bndos-task-session-change-model :inapt-if bndos-task-api-outdated-p)
    ("M" "Model for next prompt" bndos-task-session-model-next-prompt :inapt-if bndos-task-api-outdated-p)
    ("h" "Spawn helper" bndos-task-session-spawn-helper :inapt-if bndos-task-api-outdated-p)
    ("p" "Ask a reviewer" bndos-task-session-ask-reviewer :inapt-if bndos-task-api-outdated-p)
    ("f" "Fork session" bndos-task-session-fork :inapt-if bndos-task-api-outdated-p)]
   ["Browse"
    ("A" "Archived view" bndos-task-session-archived-view)
    ("T" "Trash view" bndos-task-session-trash-view)
    ("L" "Active dashboards" bndos/task-dashboard-all)
    ("b" "Bulk actions" bndos-task-session-bulk)]])

(provide 'bndos-task-dashboard-session)
