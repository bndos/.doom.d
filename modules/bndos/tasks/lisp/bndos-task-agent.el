;;; bndos-task-agent.el --- Attach agent-shell to Scindo sessions -*- lexical-binding: t; -*-

(require 'agent-shell)
(require 'bndos-task-store)

(autoload 'bndos-task-canvas-buffer "bndos-task-canvas")
(autoload 'bndos/task-canvas "bndos-task-canvas" nil t)
(defvar agent-ui-system-prompt)
(defvar-local bndos-task-agent--session-id nil)

(defvar bndos-task-agent--shells (make-hash-table :test #'equal)
  "Agent-shell buffers by managed session ID.")

(defun bndos-task-agent-lifecycle (record)
  (pcase (bndos-task-get record :scindo :state)
    ((or "launching" "starting" "working") 'busy)
    ("waiting" 'blocked)
    ("limited" 'limited)
    ("idle" 'idle)
    ("stopped" 'stopped)
    ((or "missing" "failed") 'missing)
    (_ 'none)))

(defun bndos-task-agent-summary (record)
  (string-join (delq nil (list (bndos-task-get record :scindo :state)
                              (bndos-task-get record :agent :provider)
                              (bndos-task-get record :agent :mode-actual)
                              (bndos-task-get record :agent :model-actual)))
               " · "))

(defun bndos-task-agent-permission-line (event)
  "Return the transcript line for a permission EVENT, if it has one."
  (pcase (plist-get event :type)
    ((or "permission_level_set" "permission_warning")
     (let ((warning (plist-get event :warning)))
       (and (stringp warning) warning)))
    ("automatic_permission"
     (when (and (equal (plist-get event :policy) "full_auto")
                (stringp (plist-get event :option_id)))
       (let ((title (bndos-task-get event :tool_call :title)))
         (format "Approved automatically: %s"
                 (if (and (stringp title) (not (string-blank-p title))) title "Tool call")))))))

(defun bndos-task-agent-report-result (text result)
  "Display TEXT and any permission warnings in RESULT.
The ACP bridge delivers the corresponding journal lines to the shell."
  (message "%s" (string-join (cons text (plist-get result :warnings)) "\n")))

(defun bndos-task-agent--config (id)
  (agent-shell-make-agent-config
   :identifier 'scindo-sessions :mode-line-name "Scindo" :buffer-name "Scindo"
   :shell-prompt "Scindo> " :shell-prompt-regexp "Scindo> "
   :client-maker
   (lambda (buffer)
     ;; A user can enable Agent UI globally for their unmanaged shells.
     ;; The daemon supplies the tools and instructions for this shell.
     (with-current-buffer buffer
       (setq-local agent-ui-system-prompt nil
                   agent-shell-mcp-servers
                   (seq-remove (lambda (server)
                                 (equal (alist-get 'name server) "agent-ui"))
                               (default-value 'agent-shell-mcp-servers))))
     (let ((process-environment (copy-sequence process-environment)))
       (setenv "SCINDO_SESSIONS_TOKEN" nil)
       (agent-shell--make-acp-client
        :command bndos-task-session-program
        :command-params
        (list "--state-dir" (expand-file-name bndos-task-service-state-directory)
              "--url" (bndos-task-api--url "") "acp" "--session" id)
        :context-buffer buffer)))))

(defun bndos-task-agent-attach (id directory)
  "Attach to managed session ID in DIRECTORY, or return its existing buffer."
  (let ((existing (gethash id bndos-task-agent--shells))
        draft)
    (when (buffer-live-p existing)
      (with-current-buffer existing
        (let ((transport (map-nested-elt (agent-shell--state) '(:client :process))))
          (when (and (processp transport) (not (process-live-p transport)))
            ;; A fresh client must do the ACP handshake again after Scindo
            ;; closes the old bridge. Carry over input the user hasn't sent.
            (setq draft (agent-shell--input))
            (let ((shell-maker-prompt-before-killing-buffer nil))
              (unless (kill-buffer existing)
                (user-error "Reconnect cancelled")))))))
    (if (buffer-live-p existing)
        existing
      (let* ((default-directory (file-name-as-directory directory))
             (agent-shell-cwd-function (lambda () default-directory))
             (agent-shell-session-strategy 'new)
             (process-environment (copy-sequence process-environment))
             (buffer (progn
                       (setenv "SCINDO_SESSIONS_TOKEN" nil)
                       (save-window-excursion
                         (agent-shell-start :config (bndos-task-agent--config id) :session-id id)))))
        (puthash id buffer bndos-task-agent--shells)
        (let ((cleanup (lambda (&rest _)
                         (when (eq (gethash id bndos-task-agent--shells) buffer)
                           (remhash id bndos-task-agent--shells)))))
          (with-current-buffer buffer
            (setq-local bndos-task-agent--session-id id)
            (add-hook 'kill-buffer-hook cleanup nil t)
            (use-local-map (copy-keymap (current-local-map)))
            (keymap-local-set "C-c C-v" #'bndos/task-agent-canvas))
          (agent-shell-subscribe-to :shell-buffer buffer :event 'clean-up :on-event cleanup))
        (when draft (bndos-task-agent-insert buffer draft))
        buffer))))

(defun bndos/task-agent-canvas ()
  "Open the canvas of the managed agent-shell in this buffer."
  (interactive)
  (bndos/task-canvas (or bndos-task-agent--session-id (user-error "No Scindo session in this buffer"))))

(defun bndos-task-agent-show (id directory &optional action)
  "Show and return the shell for ID in DIRECTORY, with its live canvas below."
  (prog1 (pop-to-buffer (bndos-task-agent-attach id directory) action)
    (display-buffer (bndos-task-canvas-buffer id)
                    '((display-buffer-reuse-window display-buffer-in-direction)
                      (direction . below) (window-height . 0.4)))))

(defun bndos-task-agent-open (key)
  "Show the managed session for task KEY, offering to start one if needed."
  (bndos-task-store-refresh key)
  (let* ((row (bndos-task-store-row key))
         (directory (plist-get row :worktree))
         (id (bndos-task-get row :session :id)))
    (unless (file-directory-p directory)
      (user-error "Worktree no longer exists: %s" directory))
    (when (and (not (plist-get row :session))
               (not (plist-get row :review-only))
               (y-or-n-p (format "Start an agent for %s? " (plist-get row :branch))))
      (setq id (plist-get (bndos-task-store-operation key "start"
                                                      :config (make-hash-table :test #'equal))
                          :session_id)))
    (when id
      (bndos-task-agent-show
       id directory '((display-buffer-reuse-window display-buffer-in-direction)
                      (direction . right) (window-width . 0.45))))))

(defun bndos-task-agent-insert (buffer text)
  "Put TEXT in BUFFER's input once its ACP session has initialized."
  (if (agent-shell-initialized-p :shell-buffer buffer)
      (agent-shell-insert :text text :shell-buffer buffer)
    (let (subscription)
      (setq subscription
            (agent-shell-subscribe-to
             :shell-buffer buffer :event 'init-finished
             :on-event (lambda (_)
                         (agent-shell-unsubscribe :subscription subscription)
                         (agent-shell-insert :text text :shell-buffer buffer)))))))

(defun bndos-task-agent-send (key text)
  (bndos-task-store-operation key "send" :text text))

(defun bndos-task-agent-submit (key ids mode)
  "Send selected review threads to KEY's session as a managed review run."
  (let ((document (bndos-task-store-review key "local")))
    (bndos-task-store-run
     key (list :action "start" :id (bndos-task-new-id "review")
               :plan (list :kind "request" :expected_revision (plist-get document :revision)
                           :thread_ids (vconcat ids)
                           :instructions
                           (if (equal mode "explain")
                               "Discuss the selected threads. Do not edit files."
                             "Address the selected threads in the worktree."))))))


(defun bndos-task-agent-permission-path (session permission)
  (format "/v1/sessions/%s/permissions/%s"
          (bndos-task-api-segment session) (bndos-task-api-segment permission)))

(defun bndos-task-agent-answer (session)
  "Choose an option for SESSION's current pending permission."
  (let* ((id (plist-get session :id))
         (pending (or (plist-get session :pending) (user-error "No permission pending")))
         (choices (mapcar (lambda (option)
                            (let ((value (plist-get option :optionId)))
                              (cons (format "%s [%s]" (plist-get option :name) value) value)))
                          (plist-get pending :options)))
         (choice (completing-read (format "%s: "
                                          (or (bndos-task-get pending :tool_call :title) "Permission"))
                                  (append choices '(("Cancel request"))) nil t)))
    (bndos-task-api-request "PUT"
                            (bndos-task-agent-permission-path id (plist-get pending :id))
                            (list :option_id (cdr (assoc choice choices))))))

(provide 'bndos-task-agent)
