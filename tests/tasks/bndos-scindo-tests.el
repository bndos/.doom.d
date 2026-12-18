;;; bndos-scindo-tests.el --- Emacs and a private Scindo daemon -*- lexical-binding: t; -*-

(require 'test-helper)
(require 'bndos-task-watch)

(defvar persp-mode nil)

(setq bndos-task-session-program (getenv "SCINDO_SESSIONS_BIN")
      bndos-task-forge-approval-file (getenv "BNDOS_TEST_FORGE_APPROVAL"))

(defun bndos-test-scindo-start (repo branch &optional prompt base)
  (let ((result (bndos-test-await
                 (lambda (callback)
                   (bndos-task-start repo branch (or base "main") :prompt prompt :callback callback)))))
    (when-let* ((problem (plist-get result :error))) (ert-fail problem))
    result))

(defun bndos-test-scindo-status (id)
  (bndos-task-api-request "GET" (concat "/v1/sessions/" id)))

(defun bndos-test-scindo-register (repo)
  (pcase-let ((`(,project ,problem)
               (bndos-test-await (lambda (callback) (bndos/task-add-project repo callback)))))
    (should-not problem)
    (should (equal (plist-get project :repo) (directory-file-name repo)))))

(ert-deftest bndos-scindo-permission-limits-and-transcript ()
  (skip-unless (member "permission_ceilings"
                       (plist-get (bndos-task-api-request "GET" "/v1/version") :features)))
  (bndos-test-with-repo repo
    (let ((agent-shell-session-restore-verbosity 'full)
          dashboard shell)
      (cl-labels
          ((choose-limit (scope level)
             (let ((answers (list scope level)))
               (cl-letf (((symbol-function 'bndos-task--current-repo) (lambda () repo))
                         ((symbol-function 'completing-read) (lambda (&rest _) (pop answers))))
                 (call-interactively #'bndos/scindo-permission-limit))
               (should-not answers)))
           (has-text (buffer text)
             (bndos-proc-wait
              (lambda ()
                (with-current-buffer buffer
                  (string-search text (buffer-string)))) 12))
           (wait-for-turn (path)
             (pcase-let ((`(,session ,problem)
                          (bndos-test-await
                           (lambda (callback)
                             (bndos-task-api-request "GET" (concat path "?wait=done&timeout=8")
                                                     nil :callback callback)))))
               (should-not problem)
               session)))
        (unwind-protect
            (save-window-excursion
              (bndos-test-scindo-register repo)
              (setq dashboard (bndos-task--open-dashboard repo))
              (should (bndos-proc-wait
                       (lambda ()
                         (with-current-buffer dashboard
                           (equal (cdr (gethash repo bndos-task--permission-limits)) "guarded"))) 12))
              (with-current-buffer dashboard
                (should-not (string-search "Guarded limit" (buffer-string))))
              (choose-limit "global" "full")
              (should (has-text dashboard "Full limit"))
              (let* ((task (bndos-test-await
                            (lambda (callback)
                              (bndos-task-start repo "permissions" "main" :agent "permission"
                                                 :config (json-parse-string "{\"permissions\":\"full\"}")
                                                 :prompt "permission" :callback callback))))
                     (session-id (plist-get task :session_id))
                     (path (concat "/v1/sessions/" session-id)))
                (should session-id)
                (should (member "full access: actions run without asking" (plist-get task :warnings)))
                (wait-for-turn path)
                (choose-limit "project" "ask")
                (should (equal (plist-get (bndos-task-api-permission-settings repo) :global_max_permissions)
                               "full"))
                (should (has-text dashboard "Ask limit"))
                (should (has-text dashboard "Full access limited"))
                (let* ((snapshot (bndos-task-api-request "GET" (bndos-task--dashboard-path "/v1/dashboard" repo)
                                                          nil :native t))
                       (task-row (gethash (plist-get task :id) (gethash "tasks" snapshot)))
                       (session-row (gethash session-id (gethash "sessions" snapshot))))
                  (dolist (row (list task-row session-row))
                    (should (equal (gethash "permission_level" row) "full"))
                    (should (equal (gethash "permission_ceiling" row) "ask"))))
                (let ((clamped (bndos-task-api-request "POST" "/v1/sessions"
                                                        (list :cwd repo :harness "permission" :permissions "full"))))
                  (should (equal (plist-get clamped :permission_level) "ask"))
                  (should (seq-some (lambda (warning) (string-prefix-p "owner limit: ask" warning))
                                    (plist-get clamped :warnings))))
                (let ((configured (bndos-task-api-request "PUT" (concat path "/config")
                                                           '(:permissions "full"))))
                  (should (seq-some (lambda (warning) (string-prefix-p "owner limit: ask" warning))
                                    (plist-get configured :warnings))))
                (bndos-task-api-request "POST" (concat path "/prompts")
                                         '(:text "inspect-model" :config (:mode "agent")))
                (should (equal (plist-get (wait-for-turn path) :permission_level) "ask"))
                (let ((events (bndos-task-api-request "GET" (concat path "/transcript") nil :native 'ndjson)))
                  (should (seq-some (lambda (event)
                                      (equal (bndos-task-agent-permission-line event)
                                             "Approved automatically: Edit fixture"))
                                    events))
                  (dolist (kind '("permission_level_set" "permission_warning"))
                    (should (seq-some (lambda (event)
                                        (and (equal (plist-get event :type) kind)
                                             (bndos-task-agent-permission-line event)))
                                      events))))
                (setq shell (bndos-task-agent-attach session-id (plist-get task :worktree)))
                (should (has-text shell "Approved automatically: Edit fixture"))
                (should (has-text shell "owner limit: ask"))
                (with-temp-buffer
                  (insert-file-contents (buffer-local-value 'agent-shell--transcript-file shell))
                  (should (string-search "Approved automatically: Edit fixture" (buffer-string)))
                  (should (string-search "owner limit: ask" (buffer-string)))))
              (choose-limit "project" "inherit")
              (should (has-text dashboard "Full limit")))
          (bndos-task-watch-mode -1)
          (dolist (buffer (list dashboard shell))
            (when (buffer-live-p buffer) (kill-buffer buffer)))
          (bndos-task-api-set-permission-limit (directory-file-name repo) nil)
          (bndos-task-api-set-permission-limit nil nil))))))

(ert-deftest bndos-scindo-dashboard-shows-streaming-latest ()
  (bndos-test-with-repo repo
    (bndos-test-scindo-register repo)
    (let* ((session (bndos-task-api-request "POST" "/v1/sessions"
                                           (list :cwd repo :harness "fault" :title "Streaming checks")))
           (id (plist-get session :id))
           (base (concat "/v1/sessions/" id))
           dashboard)
      (unwind-protect
          (save-window-excursion
            (setq dashboard (bndos-task--open-dashboard repo))
            (bndos-task-api-request "POST" (concat base "/prompts") '(:text "stress-stream 32"))
            (should
             (bndos-proc-wait
              (lambda ()
                (with-current-buffer dashboard
                  (when-let* ((text (bndos-task-activity-text id))
                              ((string-search "Update " text))
                              (row (bndos-task--heading-position id 'bndos-task-session-id)))
                    (save-excursion
                      (goto-char row)
                      (when-let* ((slot (text-property-search-forward 'bndos-task-latest)))
                        (string-search "Update " (get-text-property (prop-match-beginning slot) 'display)))))))
              15))
            (bndos-task-api-request "POST" (concat base "/lifecycle") '(:action "stop" :force t))
            (should (bndos-proc-wait
                     (lambda ()
                       (with-current-buffer dashboard
                         (and (string-search "Stopped" (buffer-string))
                              (not (bndos-task-activity-text id))))) 12)))
        (bndos-task-watch-mode -1)
        (when (buffer-live-p dashboard) (kill-buffer dashboard))))))

(ert-deftest bndos-scindo-synchronous-actions-time-out-on-a-stalled-manager ()
  ;; The kernel accepts connections, but this server sends no HTTP response.
  (let* ((server (make-network-process :name "scindo-stalled-fixture"
                                      :server t :host "127.0.0.1" :service t :noquery t))
         (bndos-task-service-url (format "http://127.0.0.1:%s" (process-contact server :service)))
         (started (float-time)))
    (unwind-protect
        (let ((err (should-error (bndos-task-api-request "POST" "/v1/projects/operations"
                                                         '(:action "register"))
                                 :type 'user-error)))
          (should (< (- (float-time) started) (+ bndos-task-api--sync-timeout 1)))
          (should (string-match-p "Refresh to check whether the action completed"
                                  (error-message-string err))))
      (delete-process server))))

(ert-deftest bndos-scindo-dashboard-retains-one-compatibility-warning ()
  (let ((bndos-task-api--outdated-manager nil)
        (bndos-task-api--version-probe nil)
        (bndos-task-api-compatibility-hook bndos-task-api-compatibility-hook)
        (changes 0)
        (replies '("{}\n200" "\n404" "\n404"
                   "{\"api_revision\":1,\"daemon_version\":\"fixture\",\"features\":[]}\n200"
                   "{\"api_revision\":0,\"daemon_version\":\"fixture\",\"features\":[]}\n200"
                   "\n404" "[]\n200"))
        calls)
    (add-hook 'bndos-task-api-compatibility-hook (lambda () (cl-incf changes)))
    (cl-letf (((symbol-function 'bndos-proc-run)
               (cl-function (lambda (_program args &key callback &allow-other-keys)
                              (push (cadr (member "--url" args)) calls)
                              (funcall callback (list :stdout (pop replies) :exit 0))))))
      (with-temp-buffer
        (bndos-task-dashboard-mode)
        (bndos-task-api-check-version)
        (should-not (bndos-task-api-outdated-p))
        (should (= changes 0))
        (bndos-task-api-check-version)
        (should (bndos-task-api-outdated-p))
        (should (= changes 1))
        (should (string-suffix-p "/v1/version" (cadr calls)))
        (should (string-suffix-p "/v1/harnesses" (car calls)))
        (bndos-task-dashboard-accept-view nil)
        (should (string-search bndos-task-api-outdated-message header-line-format))
        (should-error (bndos-task-api-request "GET" "/v1/sessions/id/models") :type 'user-error)
        (should (= (length calls) 3))
        (should (= changes 1))
        (bndos-task-api-check-version)
        (should-not (bndos-task-api-outdated-p))
        (should (= changes 2))
        (bndos-task-dashboard-accept-view nil)
        (should (string-search "Task / session" header-line-format))
        (bndos-task-api-check-version)
        (should (bndos-task-api-outdated-p))
        (should (= changes 3))
        (bndos-task-api-check-version)
        (should-not (bndos-task-api-outdated-p))
        (should (= changes 4))))))

(ert-deftest bndos-scindo-role-route-distinguishes-a-missing-session ()
  (let ((bndos-task-api--outdated-manager nil)
        (path "/v1/sessions/missing/models")
        (manager (bndos-task-api--manager)))
    (should-error (bndos-task-api--decode "{\"error\":\"session not found\"}\n404" 0 nil path manager)
                  :type 'user-error)
    (should-not (bndos-task-api-outdated-p))
    (should-error (bndos-task-api--decode "\n404" 0 nil path manager) :type 'user-error)
    (should (bndos-task-api-outdated-p))))

(defun bndos-test-scindo-forge (repo branch state &optional base)
  (with-temp-file (getenv "SCINDO_TEST_FORGE")
    (insert (json-serialize (list :head (bndos-test-git repo "rev-parse" "HEAD")
                                  :base (or base (bndos-test-git repo "rev-parse" "main"))
                                  :branch branch :state state)))))

(ert-deftest bndos-scindo-reattach-after-acp-transport-exits ()
  (bndos-test-with-repo repo
    (let* ((opened (bndos-task-api-request "POST" "/v1/sessions" (list :cwd repo :harness "stub")))
           (id (plist-get opened :id))
           old shell)
      (unwind-protect
          (save-window-excursion
            (setq old (bndos-task-agent-attach id repo))
            (should (bndos-proc-wait (lambda () (agent-shell-initialized-p :shell-buffer old)) 15))
            (with-current-buffer old
              (agent-shell-insert :text "Unsent draft" :shell-buffer old)
              (should (equal (string-trim (or (agent-shell--input) "")) "Unsent draft"))
              (delete-process (map-nested-elt (agent-shell--state) '(:client :process))))
            (setq shell (bndos-task-agent-attach id repo))
            (should-not (eq shell old))
            (should (bndos-proc-wait (lambda () (agent-shell-initialized-p :shell-buffer shell)) 15))
            (with-current-buffer shell
              (should (equal (string-trim (or (agent-shell--input) "")) "Unsent draft")))
            (should (equal id (agent-shell-session-id :shell-buffer shell)))
            (switch-to-buffer shell)
            (goto-char (point-max))
            (call-interactively #'agent-shell-submit)
            (should (bndos-proc-wait
                     (lambda () (with-current-buffer shell
                                  (string-match-p "Echo:[[:space:]]+Unsent draft" (buffer-string))))
                     15)))
        (dolist (buffer (list old shell))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest bndos-scindo-workflow ()
  (should-not (executable-find "bndos-task"))
  (should-not (executable-find "hydra-acp"))
  (bndos-test-with-repo repo
    (bndos-test-scindo-register repo)
    (bndos-task-api-project
     "register" repo :defaults '(:mcp_servers (:docs (:transport "http" :url "https://fixture.example/mcp"))))
    (let* ((task (bndos-test-scindo-start repo "feature" "Écho \"quoted\" \\ path\nsecond line"))
           (id (plist-get task :session_id))
           (key (plist-get task :id))
           (worktree (plist-get task :worktree))
           (default-directory repo)
           dash review shell)
      (unwind-protect
          (progn
            (should (file-directory-p worktree))
            (should (bndos-proc-wait
                     (lambda () (equal (plist-get (bndos-test-scindo-status id) :state) "idle")) 10))
            (should (equal (bndos-task-get (bndos-test-scindo-status id) :mcp_servers :docs :transport)
                           "http"))
            (setq dash (bndos/task-dashboard))
            (should (bndos-proc-wait
                     (lambda () (with-current-buffer dash (bndos-task--heading-position key))) 10))
            (with-current-buffer dash
              (goto-char (bndos-task--heading-position key))
              (bndos/task-dashboard-review)
              (setq review (bndos-task-review-buffer key)))
            (should (buffer-live-p review))
            (bndos-test-scindo-forge worktree "feature" "OPEN")
            (with-current-buffer review
              (bndos-review-github-refresh review t))
            (should (bndos-proc-wait
                     (lambda () (equal 17 (plist-get (buffer-local-value 'bndos-review-github--state review)
                                                     :number))) 30))
            (with-current-buffer review
              (cl-letf (((symbol-function 'bndos-review-outbox--read-body)
                         (lambda (&rest _) "A draft from Emacs")))
                (bndos-review-outbox-comment review))
              (let* ((store (bndos-review-outbox-store review))
                     (draft (car (bndos-review-outbox-load store))))
                (should (equal (plist-get draft :body) "A draft from Emacs"))
                (should (plist-get draft :revision))
                (should-not (bndos-review-outbox-change store (plist-get draft :id)
                                                        (plist-get draft :revision) "Edited in Emacs"))
                (should (equal (plist-get (car (bndos-review-outbox-load store)) :body) "Edited in Emacs"))))
            (setq shell (bndos-task-agent-attach id worktree))
            (should (bndos-proc-wait (lambda () (agent-shell-initialized-p :shell-buffer shell)) 10))
            (should (equal (agent-shell-session-id :shell-buffer shell) id))
            (let ((transcript (bndos-task-api-request "GET" (concat "/v1/sessions/" id "/transcript") nil :native 'ndjson)))
              (should (seq-some (lambda (event)
                                  (equal (plist-get event :text) "Écho \"quoted\" \\ path\nsecond line"))
                                transcript)))
            (agent-shell-insert :text "from Emacs" :submit t :shell-buffer shell)
            (should (bndos-proc-wait
                     (lambda () (with-current-buffer shell
                                  (string-match-p "Echo: from Emacs" (buffer-string)))) 10))
            (bndos-task-agent-send key "permission")
            (should (bndos-proc-wait
                     (lambda () (bndos-task-get (bndos-task-store-row key) :session :pending)) 10))
            (with-current-buffer dash
              (goto-char (bndos-task--heading-position key))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Deny [no]")))
                (bndos/task-dashboard-permission)))
            (should (bndos-proc-wait
                     (lambda () (equal (plist-get (bndos-test-scindo-status id) :state) "idle")) 10)))
        (bndos-task-watch-mode -1)
        (dolist (buffer (list shell review dash))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest bndos-scindo-adopt-and-stack ()
  (bndos-test-with-repo repo
    (bndos-test-scindo-register repo)
    (let* ((layer (bndos-test-scindo-start repo "layer"))
           (worktree (bndos-test-worktree repo "top" "layer"))
           (key (bndos-task-ensure-record (bndos-task--common-dir-sync repo) worktree "top"))
           (native (car (plist-get (bndos-task-store-operation key "sessions" :harness "stub") :sessions)))
           (adopted (bndos-task-adopt key "stub" (plist-get native :id))))
      (should (equal (plist-get adopted :upstream_session_id) (plist-get native :id)))
      (should (plist-get adopted :session_id))
      (let ((top (bndos-task-store-operation key "set_parent" :base "layer")))
        (should (equal (plist-get top :parent_task_id) (plist-get layer :id)))))))

(ert-deftest bndos-scindo-standalone-session-and-review-revisions ()
  (bndos-test-with-repo repo
    (let* ((session (bndos-task-api-request "POST" "/v1/sessions" (list :cwd repo :harness "stub")))
           (id (plist-get session :id))
           (worktree (bndos-test-worktree repo "review-test" "main"))
           (key (bndos-task-ensure-record (bndos-task--common-dir-sync repo) worktree "review-test"))
           (initial (bndos-task-store-review key "local"))
           (doc (plist-get initial :document)))
      (should id)
      (let ((bndos-task--sessions (bndos-task-api-request "GET" "/v1/sessions")))
        (with-temp-buffer
          (bndos-task-dashboard-mode)
          (setq bndos-task--project repo)
          (bndos-task--update-visible-sessions)
          (bndos-task--print)
          (goto-char (bndos-task--heading-position id 'bndos-task-session-id))
          (should (equal (plist-get (bndos-task--session-at-point) :id) id))
          (bndos-task--print)
          (should (equal (plist-get (bndos-task--session-at-point) :id) id))))
      (let* ((saved (bndos-task-store-review key "save_local" :document doc :expected nil))
             (rev (plist-get saved :revision)))
        (should rev)
        (should-error (bndos-task-store-review key "save_local" :document doc :expected nil)
                      :type 'user-error)))))

(defun bndos-test-dashboard-worktree (repo branch)
  (let ((path (bndos-test-worktree repo branch "main")))
    ;; Scindo groups branches already merged into main as earlier.
    (bndos-test-commit path branch branch branch)
    path))

(ert-deftest bndos-scindo-project-dashboards ()
  (bndos-test-with-repo repo-a
    ;; Both checkouts have the same basename.
    (bndos-test-with-repo repo-b
      (let* ((alpha (bndos-test-dashboard-worktree repo-a "alpha"))
             (zulu (bndos-test-dashboard-worktree repo-a "zulu"))
             (bravo (bndos-test-dashboard-worktree repo-b "bravo"))
             (key-a (plist-get (bndos-task-api-project "status" repo-a :target alpha) :id))
             (key-z (plist-get (bndos-task-api-project "status" repo-a :target zulu) :id))
             (key-b (plist-get (bndos-task-api-project "status" repo-b :target bravo) :id))
             dash-a dash-b all)
        (cl-labels ((heading (buffer key)
                      (with-current-buffer buffer (bndos-task--heading-position key))))
          (unwind-protect
              (save-window-excursion
                (delete-other-windows)
                (let* ((left (selected-window))
                       (right (split-window-right))
                       (default-directory alpha))
                  (cl-letf (((symbol-function 'doom-project-root)
                             (lambda () temporary-file-directory)))
                    (setq dash-a (bndos/task-dashboard)))
                  (select-window right)
                  (let ((default-directory repo-b))
                    (setq dash-b (bndos/task-dashboard)))
                  (should (eq (window-buffer left) dash-a))
                  (should (eq (window-buffer right) dash-b))
                  (should-not (equal (buffer-name dash-a) (buffer-name dash-b)))
                  (should (bndos-proc-wait (lambda () (and (heading dash-a key-a)
                                                          (heading dash-b key-b))) 10))
                  (should-not (heading dash-a key-b))
                  (should-not (heading dash-b key-a))
                  (with-selected-window left
                    (goto-char (heading dash-a key-a))
                    (magit-section-toggle (magit-current-section))
                    (bndos/task-dashboard-toggle-sort)
                    (bndos/task-dashboard-toggle-gone))
                  (goto-char (heading dash-b key-b))
                  (should (< (heading dash-a key-z) (heading dash-a key-a)))
                  (should-not (buffer-local-value 'bndos-task--reverse-sort dash-b))
                  (should-not (buffer-local-value 'bndos-task--hide-gone dash-b))
                  (let ((root-b (buffer-local-value 'magit-root-section dash-b))
                        ;; This Git-only change has to arrive through the event stream.
                        (new (bndos-test-dashboard-worktree repo-a "charlie")))
                    (let ((key (plist-get (bndos-task-api-project "status" repo-a :target new) :id)))
                      ;; Git-only discovery also waits for the daemon's Git cache.
                      (should (bndos-proc-wait (lambda () (heading dash-a key)) 30))
                      (should-not (heading dash-b key)))
                    (should (eq root-b (buffer-local-value 'magit-root-section dash-b))))
                  (should (eq (selected-window) right))
                  (should (eq (current-buffer) dash-b))
                  (should (= (window-point left) (heading dash-a key-a)))
                  (should (= (point) (heading dash-b key-b)))
                  (with-current-buffer dash-a
                    (should-not (oref (bndos-task--section-for key-a) hidden)))
                  (should (oref (bndos-task--section-for key-b) hidden))
                  (setq all (bndos/task-dashboard-all))
                  (should (bndos-proc-wait (lambda () (and (heading all key-a)
                                                          (heading all key-b))) 10))
                  (goto-char (oref (oref (bndos-task--section-for key-b) parent) start))
                  (bndos/task-dashboard-toggle-filter)
                  (should-not (heading all key-a))
                  (should (heading dash-a key-a))
                  (bndos/task-dashboard-toggle-filter)
                  (goto-char (oref (oref (bndos-task--section-for key-b) parent) start))
                  (bndos/task-dashboard-review)
                  (should (eq (current-buffer) dash-b))
                  (should (= (point) (heading dash-b key-b)))
                  (let ((stream (buffer-local-value 'bndos-task-watch--project-stream dash-a)))
                    (should (process-live-p stream))
                    (kill-buffer dash-a)
                    (should-not (process-live-p stream))
                    (should (process-live-p
                             (buffer-local-value 'bndos-task-watch--project-stream dash-b))))
                  ;; With event streams stopped, only the manual refresh can pick up this worktree.
                  (bndos-task-watch-mode -1)
                  (let* ((new (bndos-test-scindo-start repo-b "delta"))
                         (key (plist-get new :id)))
                    (bndos-test-commit (plist-get new :worktree) "delta" "delta" "delta")
                    (bndos/task-dashboard-refresh)
                    (should (bndos-proc-wait (lambda () (heading dash-b key)) 30)))))
            (bndos-task-watch-mode -1)
            (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer)))
                  (list all dash-b dash-a))))))))

(ert-deftest bndos-scindo-dashboard-uses-project-workspace ()
  (bndos-test-with-repo repo
    (let ((default-directory (bndos-test-worktree repo "linked" "main"))
          (persp-mode t)
          workspace attached dash)
      (cl-letf (((symbol-function '+workspaces-switch-to-project-h)
                 (lambda (root) (setq workspace root)))
                ((symbol-function 'get-current-persp) (lambda () workspace))
                ((symbol-function 'persp-add-buffer)
                 (lambda (buffer persp &rest _) (setq attached (cons buffer persp)))))
        (unwind-protect
            (save-window-excursion
              (setq dash (bndos/task-dashboard))
              (should (equal workspace repo))
              (should (equal attached (cons dash repo)))
              (should (eq dash (bndos/task-dashboard))))
          (bndos-task-watch-mode -1)
          (when (buffer-live-p dash) (kill-buffer dash)))))))

(ert-deftest bndos-scindo-dashboard-registers-without-waiting ()
  (bndos-test-with-repo repo
    (let ((default-directory repo)
          (request (symbol-function 'bndos-task-api-request))
          registration dash)
      (cl-letf (((symbol-function 'bndos-task-api-request)
                 (lambda (method path &optional body &rest options)
                   (when (equal (plist-get body :action) "register")
                     (should (plist-get options :callback))
                     (setq registration t))
                   (apply request method path body options))))
        (unwind-protect
            (save-window-excursion
              (setq dash (bndos/task-dashboard))
              (should registration)
              (should (bndos-proc-wait
                       (lambda () (member repo (bndos-task-known-projects))) 10)))
          (bndos-task-watch-mode -1)
          (when (buffer-live-p dash) (kill-buffer dash)))))))


(ert-deftest bndos-scindo-dashboard-opens-before-manager-credential-exists ()
  (bndos-test-with-repo repo
    (let ((default-directory repo)
          (private-state bndos-task-service-state-directory)
          (bndos-task-service-state-directory (expand-file-name "missing-state" repo))
          dash)
      (unwind-protect
          (save-window-excursion
            (setq dash (bndos/task-dashboard))
            (should (bndos-proc-wait
                     (lambda ()
                       (with-current-buffer dash
                         (and bndos-task--problem
                              (string-prefix-p "Scindo credential unavailable" bndos-task--problem))))
                     10))
            (setq bndos-task-service-state-directory private-state)
            (with-current-buffer dash (bndos/task-dashboard-refresh))
            (should (bndos-proc-wait
                     (lambda ()
                       (with-current-buffer dash
                         (and (hash-table-p bndos-task--view-source) (not bndos-task--problem))))
                     10)))
        (bndos-task-watch-mode -1)
        (when (buffer-live-p dash) (kill-buffer dash))))))

(ert-deftest bndos-scindo-dashboard-updates-after-a-command-quits ()
  (bndos-test-with-repo repo
    (let ((default-directory repo)
          dash)
      (unwind-protect
          (save-window-excursion
            (setq dash (bndos/task-dashboard))
            (should (bndos-proc-wait
                     (lambda () (with-current-buffer dash (hash-table-p bndos-task--view-source)))
                     10))
            (condition-case nil
                (execute-kbd-macro (kbd "C-g"))
              (quit nil))
            (let ((task (bndos-test-scindo-start repo "after-quit")))
              (should (bndos-proc-wait
                       (lambda ()
                         (with-current-buffer dash
                           (bndos-task--heading-position (plist-get task :id))))
                       10))))
        (bndos-task-watch-mode -1)
        (when (buffer-live-p dash) (kill-buffer dash))))))

(ert-deftest bndos-scindo-dashboard-indicates-feed-loss-and-recovery ()
  (bndos-test-with-repo repo
    (let ((default-directory repo)
          dash)
      (unwind-protect
          (save-window-excursion
            (setq dash (bndos/task-dashboard))
            (should (bndos-proc-wait
                     (lambda ()
                       (with-current-buffer dash
                         (and (process-live-p bndos-task-watch--project-stream)
                              (hash-table-p bndos-task--view-source))))
                     10))
            (with-current-buffer dash
              (let ((stream bndos-task-watch--project-stream))
                ;; A recent keepalive keeps an unchanged dashboard connected.
                (bndos-task-api--expire-stream stream)
                (should (process-live-p stream))
                (process-put stream 'scindo-last-read
                             (- (float-time) bndos-task-api--stream-timeout 1))
                (bndos-task-api--expire-stream stream))
              (should (equal bndos-task--problem "Reconnecting to Scindo…")))
            (should (bndos-proc-wait
                     (lambda ()
                       (with-current-buffer dash
                         (and (process-live-p bndos-task-watch--project-stream)
                              (not bndos-task--problem))))
                     10)))
        (bndos-task-watch-mode -1)
        (when (buffer-live-p dash) (kill-buffer dash))))))

(ert-deftest bndos-scindo-import-legacy-copy ()
  (bndos-test-with-repo repo
    (let* ((worktree (bndos-test-worktree repo "legacy" "main"))
           (common (bndos-task--common-dir-sync repo))
           (source (expand-file-name "../legacy-source" repo))
           (copy (expand-file-name "../legacy-copy" repo))
           (script (expand-file-name "../../modules/bndos/tasks/bin/import-legacy-projects" bndos-test-dir)))
      (bndos-test-git repo "config" "branch.legacy.bndos-base" "main")
      (bndos-test-git repo "config" "branch.legacy.bndos-session" "legacy-session")
      (bndos-test-write source "projects.json" (json-serialize (vector repo)))
      (bndos-test-write
       source "tasks/source.json"
       (json-serialize (list :repo (list :common-dir common) :worktree (list :path worktree)
                             :branch "legacy" :key "source"
                             :threads [(:id "old" :body "Imported comment" :state "open")])))
      (copy-directory source copy)
      (cl-labels ((import (mode)
                    (with-temp-buffer
                      (should (zerop (call-process script nil t nil mode "--legacy-state" copy)))
                      (json-parse-string (buffer-string) :object-type 'plist :array-type 'list))))
        (let ((preview (import "--dry-run")))
          (should (equal (plist-get preview :status) "planned"))
          (should (equal (plist-get (car (plist-get preview :projects)) :status) "planned"))
          (should-not (file-exists-p (expand-file-name "review/legacy.json" common))))
        (let ((result (import "--apply")))
          (should (equal (plist-get result :status) "imported"))
          (should (equal (plist-get (car (plist-get result :projects)) :status) "imported"))
          (let* ((key (bndos-task-ensure-record common worktree "legacy"))
                 (row (bndos-task-store-row key))
                 (record (bndos-task-store-load key)))
            (should (equal (plist-get row :legacy_session_id) "legacy-session"))
            (should-not (plist-get row :session_id))
            (should (equal (bndos-task-get (car (plist-get record :threads)) :body)
                           "Imported comment"))))))))

(ert-deftest bndos-scindo-preview-apply-and-restore-teardown ()
  (bndos-test-with-repo repo
    (let* ((worktree (bndos-test-worktree repo "finished" "main"))
           (key (bndos-task-ensure-record (bndos-task--common-dir-sync repo) worktree "finished")))
      (bndos-task-store-operation key "set_parent" :base "main")
      (bndos-test-scindo-forge worktree "finished" "MERGED")
      (let ((plan (bndos-task-store-operation key "teardown" :apply :false)))
        (should (equal (plist-get plan :status) "planned"))
        (should (file-directory-p worktree)))
      (bndos-task-store-operation key "teardown" :apply t)
      (should-not (file-directory-p worktree))
      (should (equal (bndos-test-git repo "rev-parse" "finished") (bndos-test-git repo "rev-parse" "main")))
      (let ((restored (bndos-task-store-operation key "restore")))
        (should (file-directory-p (plist-get restored :worktree)))))))

(defun bndos-test-scindo-cli (status &rest args)
  (with-temp-buffer
    (should (eql (apply #'call-process bndos-task-session-program nil '(t nil) nil "task" args)
                 status))
    (json-parse-string (buffer-string) :object-type 'plist :array-type 'list)))

(ert-deftest bndos-scindo-leader-cli-exit-contract ()
  (bndos-test-with-repo repo
    (let ((started (bndos-test-scindo-cli
                    2 "start" "--repo" repo "leader" "--base" "main"
                    "--prompt" "permission" "--wait" "--timeout" "1")))
      (should (equal (plist-get started :protocol) "bndos-task/1"))
      (should (plist-get started :session_id))
      ;; The one-second CLI wait can expire before the harness asks permission.
      (should (bndos-proc-wait
               (lambda () (plist-get (bndos-test-scindo-status (plist-get started :session_id)) :pending))
               15))
      (let ((status (bndos-test-scindo-cli 0 "status" "--repo" repo "leader")))
        (should (equal (plist-get status :protocol) "bndos-task-status/2"))
        (should (equal (plist-get status :state) "waiting")))
      (should (equal (plist-get (bndos-test-scindo-cli 1 "status" "--repo" repo "absent") :status)
                     "failed"))
      (should (equal (plist-get (bndos-test-scindo-cli 3 "status" "--repo" repo
                                                      "--url" "http://127.0.0.1:0" "leader")
                                :status)
                     "failed"))
      (let* ((session (bndos-test-scindo-status (plist-get started :session_id)))
             (pending (plist-get session :pending)))
        (bndos-task-api-request "PUT"
                                (bndos-task-agent-permission-path (plist-get session :id)
                                                                  (plist-get pending :id))
                                '(:option_id "no"))))))

(ert-deftest bndos-scindo-managed-review-runs ()
  (bndos-test-with-repo repo
    (let* ((task (bndos-test-scindo-start repo "review-worker"))
           (key (plist-get task :id))
           (root (plist-get task :worktree))
           (thread (bndos-task-make-thread :kind "comment" :author "reviewer" :body "Check wording")))
      (bndos-task-store-update key (lambda (record) (bndos-task-add-thread record thread)))
      (let* ((run (bndos-task-agent-submit key (list (plist-get thread :id)) "explain"))
             (operation (list :action "get" :id (plist-get run :id)))
             result)
        (should (bndos-proc-wait
                 (lambda () (equal (plist-get (setq result (bndos-task-store-run key operation)) :state)
                                   "completed")) 10))
        (should (string-match-p "Check wording" (plist-get result :response))))
      (bndos-test-commit root "Change the wording" "test.txt" "changed\n")
      (let ((op (list :action "get" :id "fixture-ai"))
            result)
        (bndos-task-store-run
         key (list :action "start" :id "fixture-ai"
                   :plan '(:kind "ai" :base "main" :harness "reviewer" :paths ["test.txt"]
                           :instructions "Check wording")))
        (should (bndos-proc-wait
                 (lambda () (equal (plist-get (setq result (bndos-task-store-run key op)) :state)
                                   "completed")) 10))
        (should (= 1 (length (bndos-task-get result :result :findings))))
        (should (equal (plist-get
                        (bndos-task-store-run key (list :action "apply_suggestion" :id "fixture-ai"
                                                        :finding 0 :expected_head (plist-get result :head)))
                        :status)
                       "applied"))))))

(ert-deftest bndos-scindo-draft-submission-and-reconciliation ()
  (bndos-test-with-repo repo
    (let* ((root (bndos-test-worktree repo "draft-receipt" "main"))
           (key (bndos-task-ensure-record (bndos-task--common-dir-sync repo) root "draft-receipt"))
           (forge (getenv "SCINDO_TEST_FORGE"))
           (posts (concat (file-name-sans-extension forge) ".posts"))
           review store)
      (bndos-test-scindo-forge root "draft-receipt" "OPEN")
      (let ((fixture (with-temp-buffer
                       (insert-file-contents forge)
                       (json-parse-buffer))))
        (puthash "drop_response" t fixture)
        (with-temp-file forge (insert (json-serialize fixture))))
      (unwind-protect
          (progn
            (setq review (bndos-task-review-open key :select nil))
            (bndos-review-github-refresh review t)
            (should (bndos-proc-wait
                     (lambda () (setq store (bndos-review-outbox-store review))) 10))
            (with-current-buffer review
              (cl-letf (((symbol-function 'bndos-review-outbox--read-body)
                         (lambda (&rest _) "One fixture draft"))
                        ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (bndos-review-outbox-comment review)
                (let ((bndos-review-outbox-choose-function (lambda (_ drafts) drafts)))
                  (bndos-review-send)
                  (should (bndos-proc-wait
                           (lambda () (and (not bndos-review-outbox--sending)
                                           (equal (plist-get (car (bndos-review-outbox-load store)) :state)
                                                  "sending"))) 10))
                  (bndos-review-send)
                  (should (bndos-proc-wait
                           (lambda () (and (not bndos-review-outbox--sending)
                                           (equal (plist-get (car (bndos-review-outbox-load store)) :state)
                                                  "sent"))) 10)))))
            (with-temp-buffer
              (insert-file-contents posts)
              (should (= 1 (length (json-parse-buffer))))))
        (when (buffer-live-p review) (kill-buffer review))
        (when (file-exists-p posts) (delete-file posts))))))

(provide 'bndos-scindo-tests)
