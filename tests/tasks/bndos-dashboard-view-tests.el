;;; bndos-dashboard-view-tests.el --- Sessions dashboard view -*- lexical-binding: t; -*-

(require 'ert)
(require 'bndos-task-dashboard)

(defun bndos-test-view-task (id repo branch parent &optional session)
  (list :id id :repo repo :worktree (expand-file-name branch repo)
        :branch branch :parent parent :session_id (plist-get session :id)
        :session session :state (plist-get session :state)))

(defun bndos-test-view-accept (snapshot)
  (cl-letf (((symbol-function 'bndos-task-store-common-dir) #'ignore))
    (bndos-task-dashboard-accept-view snapshot)))

(ert-deftest bndos-dashboard-view-attention-and-answers ()
  (let* ((repo "/gateway/")
         (permission '(:id "edit" :tool_call (:title "Upload release notes")
                      :options ((:name "Allow once" :optionId "allow")
                                (:name "Deny" :optionId "deny"))))
         (session `(:id "release" :title "Prepare the gateway release" :cwd ,repo
                        :state "waiting" :pending ,permission
                        :canvases
                        (:main ((:question_id "region"
                                 :component (:title "Choose a rollout region"
                                             :content (:kind "choice" :prompt "Where should the first canary go?"
                                                       :options ((:id "ca" :label "Canada Central")
                                                                 (:id "eu" :label "Europe West")))))
                                (:question_id "rollback" :component
                                 (:title "Rollback now?" :content (:kind "confirm" :prompt "Roll back?")))
                                (:question_id "answered" :answer nil
                                 :component (:title "Answered already"
                                             :content (:kind "confirm" :prompt "Continue?")))))))
         (bndos-task--sessions (list session))
         (bndos-task--snapshot nil)
         (bndos-task-store--rows (make-hash-table :test #'equal))
         calls)
    (with-temp-buffer
      (bndos-task-dashboard-mode)
      (bndos-test-view-accept
       (list (list :project (list :repo repo)
                   :tasks (list (bndos-test-view-task "task" repo "release/gateway" "main" session)))))
      (goto-char (point-min))
      (should (search-forward "Needs your attention  3" nil t))
      (should (< (point) (bndos-task--heading-position "task")))
      (should-not (bndos-task--heading-position "release" 'bndos-task-session-id))
      (should-not (string-search "Answered already" (buffer-string)))
      (cl-letf (((symbol-function 'bndos-task-api-request)
                 (lambda (method path body &rest _)
                   (push (list method path (json-serialize body :null-object nil)) calls))))
        (dolist (label '("[Allow once]" "[Dismiss]" "[Canada Central]" "[No]"))
          (goto-char (point-min))
          (search-forward label)
          (goto-char (match-beginning 0))
          (should (button-at (point)))
          (bndos/task-dashboard-review)))
      (should (equal (nreverse calls)
                     '(("PUT" "/v1/sessions/release/permissions/edit" "{\"option_id\":\"allow\"}")
                       ("PUT" "/v1/sessions/release/permissions/edit" "{\"option_id\":null}")
                       ("PUT" "/v1/sessions/release/permissions/region" "{\"answer\":\"ca\"}")
                       ("PUT" "/v1/sessions/release/permissions/rollback" "{\"answer\":false}")))))))

(ert-deftest bndos-dashboard-view-groups-stacks-and-standalone-sessions ()
  (let ((root (make-temp-file "bndos-dashboard-view-" t)))
    (unwind-protect
      (let* ((gateway (expand-file-name "gateway/" root))
             (handbook (expand-file-name "handbook/" root))
             (bound `(:id "bound" :cwd ,gateway :title "Gateway release" :harness "codex" :state "working"))
             (bndos-task--sessions
              (list bound
                    (list :id "local" :cwd handbook :title "Read the handbook")
                    '(:id "other" :cwd "/elsewhere/" :title "Inspect queue metrics")))
             (bndos-task--snapshot nil)
             (bndos-task-store--rows (make-hash-table :test #'equal))
             (snapshot (list (list :project (list :repo handbook)
                                   :tasks (list (bndos-test-view-task "docs" handbook "docs/examples" "main")))
                             (list :project (list :repo gateway)
                                   :tasks (list (bndos-test-view-task "retry" gateway "test/retry" "release")
                                                (bndos-test-view-task "release" gateway "release" "main" bound))))))
        (make-directory gateway)
        (make-directory handbook)
        (with-temp-buffer
          (bndos-task-dashboard-mode)
          (bndos-test-view-accept snapshot)
          (let* ((release (bndos-task--heading-position "release"))
                 (retry (bndos-task--heading-position "retry"))
                 (docs (bndos-task--heading-position "docs"))
                 (local (bndos-task--heading-position "local" 'bndos-task-session-id))
                 (other (bndos-task--heading-position "other" 'bndos-task-session-id)))
            (should (< release retry docs local other))
            (goto-char release)
            (should (equal (bndos-task--project-at-point) gateway))
            (should (looking-at "    └─ release +Gateway release +Codex +Working"))
            (save-excursion
              (search-forward "Working")
              (should (eq (get-text-property (1- (point)) 'font-lock-face) 'bndos-task-view-working)))
            (let ((session-column (save-excursion (search-forward "Gateway release")
                                                  (- (current-column) (length "Gateway release")))))
              (goto-char retry)
              (should (looking-at "       └─ test/retry"))
              (move-to-column session-column)
              (should (looking-at "—")))
            (goto-char local)
            (should (equal (bndos-task--project-at-point) handbook))
            (goto-char other)
            (should-not (bndos-task--project-at-point))
            (should-not (bndos-task--heading-position "bound" 'bndos-task-session-id))
            (goto-char local)
            (bndos/task-dashboard-toggle-filter)
            (should-not (bndos-task--heading-position "release"))
            (should-not (bndos-task--heading-position "other" 'bndos-task-session-id))
            (should (bndos-task--heading-position "local" 'bndos-task-session-id)))))
      (delete-directory root t))))
