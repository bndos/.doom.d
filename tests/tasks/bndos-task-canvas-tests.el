;;; bndos-task-canvas-tests.el --- Canvas rendering against a private daemon -*- lexical-binding: t; -*-

(require 'test-helper)
(require 'bndos-task-dashboard)
(require 'bndos-task-watch)
(require 'bndos-task-canvas)

(defun bndos-test-canvas-text (buffer text)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (search-forward text nil t))))

(defun bndos-test-canvas-json (value)
  (json-parse-string (json-serialize value)))

(ert-deftest bndos-task-canvas-replays-settlement-and-legacy-withdrawal ()
  (let ((canvas (agent-ui-canvas "Settlement fixture"))
        (updated "2026-12-16T20:08:00Z")
        (answered "2026-12-16T20:08:15Z")
        (question-at "2026-12-16T20:08:30Z")
        (settled "2026-12-16T20:09:00Z"))
    (unwind-protect
        (with-current-buffer canvas
          (setq-local bndos-task-canvas--document (make-hash-table :test #'equal)
                      bndos-task-canvas--submitting (make-hash-table :test #'equal))
          (cl-letf (((symbol-function 'bndos-task-canvas--schedule-metadata) #'ignore))
            (bndos-task-canvas--reset
             (bndos-test-canvas-json
              '(:cursor 0 :state "waiting"
                :canvases (:main [(:component (:id "old" :title "Old progress"
                                               :content (:kind "progress" :completed 1 :total 2)))]))))
            (cl-flet ((event (value) (bndos-task-canvas--event (bndos-test-canvas-json value)))
                      (put-question (seq id time)
                        (bndos-task-canvas--event
                         (bndos-test-canvas-json
                          `(:seq ,seq :time ,time :type "canvas_changed" :canvas "questions"
                            :change (:op "put" :entry
                                     (:question_id ,id :component
                                      (:id ,id :title ,id :content (:kind "confirm" :prompt "Ship?")))))))))
              (event `(:seq 1 :time ,updated :type "canvas_changed" :canvas "main"
                       :change (:op "put" :entry (:component
                               (:id "work" :title "Work" :content (:kind "panel" :children
                                [(:id "steps" :title "Checks" :content (:kind "steps" :items
                                  [(:id "build" :label "Compile" :state "done")
                                   (:id "check" :label "Verify" :state "running")]))
                                 (:id "progress" :title "Results" :content
                                  (:kind "progress" :completed 88 :total 121 :detail "Reports collected"))
                                 (:id "complete" :title "Complete" :content
                                  (:kind "progress" :completed 2 :total 2))]))))))
              (put-question 2 "accepted" updated)
              (event `(:seq 3 :time ,answered :type "canvas_answered" :question_id "accepted"
                       :answer :false :prompt_id "reply"))
              (should (equal bndos-task-canvas--updated-at answered))
              (put-question 4 "pending" question-at)
              (should (bndos-test-canvas-text canvas "Running"))
              (should (bndos-test-canvas-text canvas "⏵ Answer"))
              (should (string-prefix-p " Last update " header-line-format))
              (cl-letf (((symbol-function 'bndos-task-canvas--read-answer)
                         (lambda (_)
                           (event `(:seq 5 :type "canvas_settled" :time ,settled :reason "turn_finished"))
                           t))
                        ((symbol-function 'bndos-task-api-request)
                         (lambda (&rest _) (ert-fail "Withdrawn answer should not be sent"))))
                (should-error (bndos-task-canvas--answer "pending" nil nil) :type 'user-error))
              (event `(:seq 6 :type "state" :state "idle" :time ,settled))
              (dolist (text '("Done" "Not finished" "Stopped at 88/121" "Stopped at 1/2"
                              "Reports collected" "Withdrawn" "Answered: No"))
                (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas text)) 2)))
              (should-not (bndos-test-canvas-text canvas "Stopped at 2/2"))
              (should-not (bndos-test-canvas-text canvas "⏵ Answer"))
              (let* ((main (gethash "main" bndos-task-canvas--document))
                     (old (gethash "content" (gethash "component" (car main))))
                     (panel (gethash "content" (gethash "component" (cadr main))))
                     (children (gethash "children" panel))
                     (step (aref (gethash "items" (gethash "content" (aref children 0))) 1))
                     (progress (gethash "content" (aref children 1)))
                     (question (cdr (bndos-task-canvas--find-question "pending"))))
                (should (equal (gethash "stopped_at" old) settled))
                (should (equal (gethash "stopped_at" step) updated))
                (should (equal (gethash "stopped_at" progress) updated))
                (should (equal (gethash "withdrawn_at" question) settled)))
              (should (equal header-line-format
                             (concat " Agent stopped, last update "
                                     (format-time-string "%H:%M" (date-to-time question-at)))))
              (bndos-task-canvas--status "Reconnecting to Scindo…")
              (should (equal header-line-format '(" " "Reconnecting to Scindo…")))
              (bndos-task-canvas--status nil)
              (event `(:seq 7 :type "prompt_started" :time ,settled))
              (should (string-prefix-p " Last update " header-line-format))
              (put-question 8 "legacy" settled)
              (event `(:seq 9 :type "canvas_withdrawn" :question_id "legacy" :time ,settled))
              (should-not (bndos-task-canvas--find-question "legacy"))
              (should (bndos-proc-wait (lambda () (not (bndos-test-canvas-text canvas "⏵ Answer"))) 2)))))
      (kill-buffer canvas))))

(ert-deftest bndos-task-canvas-preview-follows-settled-session ()
  (let ((dashboard (generate-new-buffer " *dashboard preview test*"))
        (bndos-task--snapshot nil)
        (bndos-task--sessions '((:id "a" :title "First" :cwd "/test/")
                                (:id "b" :title "Second" :cwd "/test/")
                                (:id "c" :title "Third" :cwd "/test/")))
        (run-timer (symbol-function 'run-at-time))
        canvases shown)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer dashboard)
          (bndos-task-dashboard-mode)
          (bndos-task-dashboard-accept-view nil)
          (cl-flet ((visit (id)
                      (goto-char (bndos-task--heading-position id 'bndos-task-session-id))
                      (run-hooks 'post-command-hook))
                    (repaint ()
                      (setq bndos-task--sessions (copy-tree bndos-task--sessions))
                      (let ((first (car bndos-task--sessions))
                            (root magit-root-section))
                        (setf (plist-get first :title) (concat (plist-get first :title) " updated"))
                        (bndos-task-dashboard-accept-view nil)
                        (should-not (eq root magit-root-section))))
                    (tick ()
                      (cancel-timer bndos-task-canvas--preview-timer)
                      (bndos-task-canvas--follow-preview dashboard)))
            (cl-letf (((symbol-function 'bndos-task-canvas-buffer)
                       (lambda (id &rest _)
                         (let ((buffer (generate-new-buffer " *preview test canvas*")))
                           (push id shown)
                           (push buffer canvases)
                           (with-current-buffer buffer
                             (setq-local bndos-task-canvas--session id
                                         bndos-task-canvas--preview-owned t))
                           buffer)))
                      ((symbol-function 'run-at-time)
                       (lambda (delay repeat function &rest args)
                         (apply run-timer
                                (if (eq function #'bndos-task-canvas--follow-preview) 60 delay)
                                repeat function args))))
              (visit "a")
              (call-interactively (key-binding (kbd "c")))
              (repaint)
              (should-not bndos-task-canvas--preview-timer)
              (should (equal shown '("a")))
              (visit "b")
              (let ((timer bndos-task-canvas--preview-timer))
                (should (timerp timer))
                (repaint)
                (should (eq timer bndos-task-canvas--preview-timer))
                (visit "c")
                (should-not (eq timer bndos-task-canvas--preview-timer)))
              (cl-letf (((symbol-function 'bndos-task--input-busy-p) (lambda () t)))
                (tick))
              (should (equal shown '("a")))
              (tick)
              (should (equal shown '("c" "a")))
              (should-not bndos-task-canvas--preview-timer))))
      (dolist (buffer (cons dashboard canvases))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest bndos-task-canvas-dashboard-reveals-folded-earlier-row ()
  (let ((bndos-task--sessions nil)
        (bndos-task--snapshot nil)
        (bndos-task-store--rows (make-hash-table :test #'equal)))
    (with-temp-buffer
      (bndos-task-dashboard-mode)
      (bndos-task-dashboard-accept-view
       '((:project (:repo "/test/")
          :tasks ((:id "earlier" :repo "/test/" :worktree "/test-earlier/" :branch "earlier"
                   :archived t :session_id "session" :session (:id "session"))))))
      (should-not (bndos-task--heading-position "earlier"))
      (let ((row (bndos-task-canvas--reveal-dashboard-row "earlier" "session" "/test")))
        (should row)
        (goto-char row)
        (should (equal (bndos-task--key-at-point) "earlier"))))))

(ert-deftest bndos-task-canvas-resolves-earlier-task-by-session ()
  (let ((bndos-task-canvas--buffers (make-hash-table :test #'equal))
        (bndos-task-store--rows (make-hash-table :test #'equal))
        (snapshot (json-parse-string
                   "{\"projects\":{\"other\":{\"id\":\"other\",\"repo\":\"/other\",\"earlier_count\":0},\"doom\":{\"id\":\"doom\",\"repo\":\"/doom\",\"earlier_count\":1}},\"tasks\":{},\"sessions\":{\"unbound\":{\"id\":\"unbound\",\"standalone\":true}}}"))
        earlier standalone requests)
    (unwind-protect
        (cl-letf (((symbol-function 'bndos-task-canvas-refresh) #'ignore)
                  ((symbol-function 'bndos-task-api-request)
                   (lambda (_method path _body &rest args)
                     (push path requests)
                     (let ((reply (plist-get args :callback)))
                       (pcase path
                         ("/v1/sessions/earlier" (funcall reply '(:id "earlier" :harness "codex" :state "idle") nil))
                         ("/v1/sessions/unbound" (funcall reply '(:id "unbound" :harness "codex" :state "idle") nil))
                         ("/v1/dashboard" (funcall reply snapshot nil))
                         ("/v1/dashboard/projects/other/tasks/earlier" (funcall reply nil "Scindo HTTP 404: not found"))
                         ("/v1/dashboard/projects/doom/tasks/earlier"
                          (funcall reply '(:id "task" :session_id "earlier" :repo "/doom"
                                           :branch "feat/dashboard-vui" :archived t) nil))
                         (_ (ert-fail path)))))))
          (setq earlier (bndos-task-canvas-buffer "earlier" nil nil "/other/"))
          (should (equal (buffer-name earlier) "*canvas: doom/feat/dashboard-vui*"))
          (let ((header (buffer-local-value 'bndos-task-canvas--header earlier)))
            (should (equal (plist-get header :title) "feat/dashboard-vui"))
            (should (string-prefix-p "doom · Codex · Idle" (plist-get header :text))))
          (should (equal (nreverse requests)
                         '("/v1/sessions/earlier" "/v1/dashboard"
                           "/v1/dashboard/projects/other/tasks/earlier"
                           "/v1/dashboard/projects/doom/tasks/earlier")))
          (setq requests nil
                standalone (bndos-task-canvas-buffer "unbound"))
          (should (string-prefix-p "Standalone · Codex · Idle"
                                   (plist-get (buffer-local-value 'bndos-task-canvas--header standalone) :text)))
          (should (equal (nreverse requests) '("/v1/sessions/unbound" "/v1/dashboard"))))
      (dolist (buffer (list earlier standalone))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest bndos-scindo-canvas-round-trip ()
  (bndos-test-with-repo repo
    (let* ((session (bndos-task-api-request
                     "POST" "/v1/sessions" (list :cwd repo :harness "canvas" :title "Inspect deployment")))
           (id (plist-get session :id))
           (base (concat "/v1/sessions/" id))
           (main (concat base "/canvases/main"))
           (checks (concat base "/canvases/checks"))
           project-dashboard all-dashboard canvas task-canvas shell)
      (cl-labels
          ((ask (name)
             (plist-get (bndos-task-api-request
                         "POST" checks
                         (list :op "ask" :component
                               (list :id (replace-regexp-in-string " " "-" name) :title name
                                     :content '(:kind "confirm" :prompt "Run the checks?"))))
                        :question_id))
           (external-answer (question)
             (bndos-task-api-request "PUT" (concat base "/permissions/" question) '(:answer t)))
           (session-heading (dashboard)
             (with-current-buffer dashboard
               (bndos-task--heading-position id 'bndos-task-session-id)))
           (press-answer ()
             (with-current-buffer canvas
               ;; Locate the control after any pending redraw moves its text.
               (agent-ui--flush-before-press)
               (goto-char (point-min))
               (should (search-forward "⏵ Answer" nil t))
               (backward-char)
               (should (get-text-property (point) 'agent-ui-action))
               (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
                 (agent-ui-button-press)))))
        (unwind-protect
            (save-window-excursion
              (bndos-task-api-request "POST" (concat base "/prompts") '(:text "canvas-fixture"))
              ;; The stub creates a component through MCP, then updates it through the CLI.
              (should (bndos-proc-wait
                       (lambda ()
                         (equal "CLI works"
                                (bndos-task-get
                                 (car (plist-get (plist-get (bndos-task-api-request
                                                             "GET" (concat base "/canvases"))
                                                            :canvases)
                                                 :main))
                                 :component :content :text)))))
              (let ((default-directory repo))
                (setq project-dashboard (bndos/task-dashboard)))
              (let* ((task (bndos-test-await
                            (lambda (callback)
                              (bndos-task-start repo "docs/changes" "main" :agent "stub"
                                                :prompt "Review the docs" :callback callback))))
                     (key (plist-get task :id))
                     (task-session (plist-get task :session_id)))
                (should task-session)
                (should (bndos-proc-wait
                         (lambda ()
                           (with-current-buffer project-dashboard (bndos-task--heading-position key))) 30))
                (goto-char (session-heading project-dashboard))
                (call-interactively (key-binding (kbd "c")))
                (should (eq project-dashboard (current-buffer)))
                (let ((preview bndos-task-canvas--preview-window))
                  (should (eq 'right (window-parameter preview 'window-side)))
                  (setq canvas (window-buffer preview))
                  (goto-char (bndos-task--heading-position key))
                  (run-hooks 'post-command-hook)
                  (should (bndos-proc-wait
                           (lambda ()
                             (equal task-session
                                    (buffer-local-value 'bndos-task-canvas--session (window-buffer preview))))))
                  (setq task-canvas (window-buffer preview))
                  (should (equal "*canvas: repo/docs/changes*" (buffer-name task-canvas)))
                  (should (bndos-proc-wait (lambda () (bndos-test-canvas-text task-canvas "No canvas yet."))))
                  (should (bndos-test-canvas-text task-canvas "repo · stub"))
                  (should (bndos-test-canvas-text task-canvas "Last active"))
                  (with-selected-window preview
                    (let (reviewed)
                      (cl-letf (((symbol-function 'bndos-task-review-open)
                                 (lambda (task-key &rest _) (setq reviewed task-key))))
                        (call-interactively (key-binding (kbd "R"))))
                      (should (equal key reviewed)))
                    (call-interactively (key-binding (kbd "D")))
                    (should (equal key (bndos-task--key-at-point))))))
              ;; The preview can release a buffer that was only shown while following point.
              (should-not (buffer-live-p canvas))
              (setq canvas nil)
              (setq all-dashboard (bndos/task-dashboard-all))
              (should-not (eq project-dashboard all-dashboard))
              (should (equal repo (buffer-local-value 'bndos-task--project project-dashboard)))
              (should-not (buffer-local-value 'bndos-task--project all-dashboard))
              (should (bndos-proc-wait (lambda () (and (session-heading project-dashboard)
                                                      (session-heading all-dashboard))) 30))
              (dolist (dashboard (list project-dashboard all-dashboard))
                (switch-to-buffer dashboard)
                (goto-char (session-heading dashboard))
                (call-interactively (key-binding (kbd "c")))
                (should (eq dashboard (current-buffer)))
                (if canvas
                    (should (eq canvas (window-buffer bndos-task-canvas--preview-window)))
                  (setq canvas (window-buffer bndos-task-canvas--preview-window))))
              (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "CLI works"))))
              (should (equal "*canvas: Inspect deployment*" (buffer-name canvas)))
              (should-not (bndos-test-canvas-text canvas "Overview"))
              (let ((agent-shell-mcp-servers '(((name . "agent-ui"))))
                    (agent-ui-system-prompt t))
                (setq shell (bndos-task-agent-show id repo))
                (should (eq shell (current-buffer)))
                (should (eq (key-binding (kbd "C-c C-v")) #'bndos/task-agent-canvas))
                (should (local-variable-p 'agent-ui-system-prompt))
                (should-not agent-ui-system-prompt)
                (should-not agent-shell-mcp-servers))
              (should (eq canvas (bndos-task-canvas-buffer id)))

              ;; A put replaces the existing entry in place.
              (bndos-task-api-request "POST" main
                                      '(:op "update" :id "peer" :content (:text "Replaced live")))
              (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "Replaced live"))))
              (should-not (bndos-test-canvas-text canvas "CLI works"))

              (let ((question (ask "From Emacs")))
                (should question)
                (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "⏵ Answer"))))
                (should (bndos-proc-wait (lambda () (and (bndos-test-canvas-text canvas "Overview")
                                                        (bndos-test-canvas-text canvas "Checks")))))
                (press-answer)
                (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "Answered: No"))))
                (should-not (bndos-test-canvas-text canvas "⏵ Answer"))
                (let* ((snapshot (bndos-task-api-request "GET" (concat base "/canvases") nil :native t))
                       (entry (aref (gethash "checks" (gethash "canvases" snapshot)) 0)))
                  (should (equal question (gethash "question_id" entry)))
                  (should (eq :false (gethash "answer" entry)))))

              (let ((question (ask "From another client")))
                (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "From another client"))))
                ;; Drop the connection before the other client's answer. Replay must catch it.
                (let ((stream (buffer-local-value 'bndos-task-canvas--stream canvas)))
                  (delete-process stream)
                  (should (plist-get (external-answer question) :prompt_id))
                  (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "Answered: Yes"))))
                  (should-not (bndos-test-canvas-text canvas "⏵ Answer"))
                  (should-not (eq stream (buffer-local-value 'bndos-task-canvas--stream canvas)))))

              (let ((question (ask "Racing answer")))
                (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "Racing answer"))))
                (with-current-buffer canvas (bndos-task-canvas--stop))
                (external-answer question)
                (press-answer)
                ;; The stale button receives HTTP 409 and reloads the document.
                (should (bndos-proc-wait
                         (lambda ()
                           (and (buffer-local-value 'bndos-task-canvas--stream canvas)
                                (not (bndos-test-canvas-text canvas "⏵ Answer")))))))

              (bndos-task-api-request "POST" checks '(:op "clear"))
              (bndos-task-api-request "POST" main '(:op "remove" :id "peer"))
              (should (bndos-proc-wait
                       (lambda ()
                         (and (bndos-test-canvas-text canvas "No canvas yet.")
                              (not (bndos-test-canvas-text canvas "Racing answer"))
                              (not (bndos-test-canvas-text canvas "Replaced live")))))))
          (bndos-task-watch-mode -1)
          (dolist (buffer (list canvas task-canvas shell project-dashboard all-dashboard))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

(ert-deftest bndos-scindo-canvas-settles-on-turn-end-and-stop ()
  (bndos-test-with-repo repo
    (let* ((session (bndos-task-api-request "POST" "/v1/sessions"
                                            (list :cwd repo :harness "stub" :title "Canvas lifecycle")))
           (base (concat "/v1/sessions/" (plist-get session :id)))
           canvas)
      (cl-labels
          ((request (method suffix &optional body)
             (pcase-let ((`(,value ,problem)
                          (bndos-test-await
                           (lambda (callback)
                             (bndos-task-api-request method (concat base suffix) body
                                                     :native t :callback callback)))))
               (should-not problem)
               value))
           (rendered (text)
             (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas text)) 20))
           (progress (completed)
             (request "POST" "/canvases/main"
                      `(:op "show" :component (:id "progress" :title "Results"
                                                :content (:kind "progress" :completed ,completed :total 121)))))
           (pane-state (state)
             (bndos-proc-wait (lambda ()
                               (equal (buffer-local-value 'bndos-task-canvas--state canvas) state)) 20)))
        (let ((supported (gethash "state" (request "GET" "/canvases"))))
          (if (getenv "BNDOS_REQUIRE_CANVAS_SETTLEMENT")
              (should supported)
            (skip-unless supported)))
        (unwind-protect
            (progn
              (setq canvas (bndos-task-canvas-buffer (plist-get session :id) session))
              (request "POST" "/prompts" '(:text "permission"))
              (should (pane-state "waiting"))
              (request "POST" "/canvases/main"
                       '(:op "show" :component
                         (:id "checks" :title "Checks" :content
                          (:kind "steps" :items [(:id "test" :label "Verify" :state "running")]))))
              (progress 88)
              (request "POST" "/canvases/questions"
                       '(:op "ask" :component
                         (:id "later" :title "Ship?" :content (:kind "confirm" :prompt "Ship this build?"))))
              (should (rendered "Running"))
              (should (rendered "⏵ Answer"))
              (let* ((before (request "GET" "/canvases"))
                     (permission (gethash "pending" (request "GET" "")))
                     (route (concat "/permissions/" (gethash "id" permission))))
                (request "PUT" route '(:option_id "yes"))
                (should (pane-state "idle"))
                (should (rendered "Not finished"))
                (should (rendered "Stopped at 88/121"))
                (should (rendered "Withdrawn"))
                (should-not (bndos-test-canvas-text canvas "⏵ Answer"))
                (let* ((after (request "GET" "/canvases"))
                       (entries (gethash "canvases" after))
                       (progress (aref (gethash "main" entries) 1))
                       (question (aref (gethash "questions" entries) 0)))
                  (should (equal (gethash "canvas_updated_at" after) (gethash "canvas_updated_at" before)))
                  (should (equal (gethash "updated_at" progress)
                                 (gethash "stopped_at" (gethash "content" (gethash "component" progress)))))
                  (should (gethash "withdrawn_at" question))))
              (progress 90)
              (should (rendered "90/121"))
              (should-not (bndos-test-canvas-text canvas "Stopped at 88/121"))
              (request "POST" "/lifecycle" '(:action "stop" :force t))
              (should (pane-state "stopped"))
              (should (rendered "Stopped at 90/121"))
              (with-current-buffer canvas
                (should (string-prefix-p " Agent stopped, last update " header-line-format))
                (bndos-task-canvas-refresh))
              (should (bndos-proc-wait (lambda ()
                                        (process-live-p
                                         (buffer-local-value 'bndos-task-canvas--stream canvas))) 20))
              (should (bndos-test-canvas-text canvas "Stopped at 90/121"))
              (should-not (bndos-test-canvas-text canvas "⏵ Answer")))
          (when (buffer-live-p canvas) (kill-buffer canvas)))))))

(ert-deftest bndos-scindo-canvas-answer-shapes ()
  (cl-labels ((answer (json &rest choices)
                (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop choices)))
                          ((symbol-function 'read-string) (lambda (&rest _) (pop choices))))
                  (json-serialize (bndos-task-canvas--read-answer (json-parse-string json))))))
    (let ((options "\"options\":[{\"id\":\"a\",\"label\":\"A\"},{\"id\":\"b\",\"label\":\"B\"}]"))
      (should (equal "\"a\"" (answer (concat "{\"kind\":\"choice\"," options "}") "A [a]")))
      (should-error (answer (concat "{\"kind\":\"choice\"," options "}") "") :type 'user-error)
      (should (equal "[\"b\"]" (answer (concat "{\"kind\":\"choice\",\"multiple\":true," options "}") "B [b]" "Done")))
      (should (equal "[\"b\",\"a\"]" (answer (concat "{\"kind\":\"rank\"," options "}") "B [b]" "A [a]"))))
    (should (equal "[]" (answer "{\"kind\":\"select_rows\",\"rows\":[{\"id\":\"a\",\"cells\":[\"A\"]}]}" "Done")))
    (should (equal "{\"name\":\"Selected\"}"
                   (answer "{\"kind\":\"form\",\"fields\":[{\"id\":\"name\",\"label\":\"Name\",\"required\":true}]}"
                           " " "Selected")))))

(provide 'bndos-task-canvas-tests)
;;; bndos-task-canvas-tests.el ends here
