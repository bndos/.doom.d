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

(ert-deftest bndos-scindo-canvas-round-trip ()
  (bndos-test-with-repo repo
    (let* ((session (bndos-task-api-request "POST" "/v1/sessions" (list :cwd repo :harness "canvas")))
           (id (plist-get session :id))
           (base (concat "/v1/sessions/" id))
           (main (concat base "/canvases/main"))
           (checks (concat base "/canvases/checks"))
           project-dashboard all-dashboard canvas shell)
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
               (goto-char (point-min))
               (should (search-forward "⏵ Answer" nil t))
               (backward-char)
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
                (if canvas
                    (should (eq canvas (current-buffer)))
                  (setq canvas (current-buffer))))
              (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "CLI works"))))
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
                (press-answer)
                (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "Answered: false"))))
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
                  (should (bndos-proc-wait (lambda () (bndos-test-canvas-text canvas "Answered: true"))))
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
                         (and (not (bndos-test-canvas-text canvas "Racing answer"))
                              (not (bndos-test-canvas-text canvas "Replaced live")))))))
          (bndos-task-watch-mode -1)
          (dolist (buffer (list canvas shell project-dashboard all-dashboard))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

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
