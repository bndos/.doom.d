;;; bndos-dashboard-roles-tests.el --- Session roles against private Scindo -*- lexical-binding: t; -*-

(require 'bndos-task-dashboard-session)
(load "bndos-dashboard-actions-tests" nil t)

(defun bndos-test-role-child (command context harness model instructions)
  (cl-letf (((symbol-function 'completing-read)
             (lambda (prompt &rest _)
               (cond ((string-prefix-p "Context" prompt) context)
                     ((string-prefix-p "Harness" prompt) harness)
                     ((string-prefix-p "Model" prompt) model)
                     ((string-prefix-p "Helper role" prompt) "explorer")
                     (t (ert-fail prompt)))))
            ((symbol-function 'read-string) (lambda (&rest _) instructions)))
    (funcall command)))

(defun bndos-test-role-transcript (id)
  (bndos-task-api-request "GET" (concat (bndos-task-session--path id) "/transcript") nil :native 'ndjson))

(ert-deftest bndos-dashboard-roles-model-helper-and-fork ()
  (bndos-test-with-repo repo
    (let* ((task (bndos-test-scindo-start repo "feature"))
           (key (plist-get task :id))
           (id (plist-get task :session_id))
           (worktree (plist-get task :worktree))
           (bndos-task--global-children nil)
           dashboard helper fork once)
      (unwind-protect
          (save-window-excursion
            (bndos-test-commit worktree "Feature" "test.txt" "changed\n")
            (setq dashboard (bndos-task--open-dashboard repo))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select dashboard key t)) 25))
            (should (bndos-test-actions-state id "idle"))
            (with-current-buffer dashboard
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "fixture-live")))
                (let ((result (bndos-task-session-change-model)))
                  (should-not (plist-get result :applies_on_resume))))
              (should (equal "fixture-live" (plist-get (bndos-test-scindo-status id) :model)))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "fixture-once"))
                        ((symbol-function 'read-string) (lambda (&rest _) "inspect-model")))
                (setq once (bndos-task-session-model-next-prompt)))
              (should (bndos-proc-wait
                       (lambda ()
                         (seq-some (lambda (event)
                                     (and (equal (plist-get event :type) "prompt_finished")
                                          (equal (plist-get event :prompt_id) (plist-get once :prompt_id))))
                                   (bndos-test-role-transcript id))) 45))
              (should (equal "fixture-live" (plist-get (bndos-test-scindo-status id) :model)))
              (should (seq-some (lambda (event)
                                  (and (equal (plist-get event :type) "update")
                                       (string-match-p "inspect-model:fixture-once"
                                                       (prin1-to-string (plist-get event :update)))))
                                (bndos-test-role-transcript id)))
              (should (seq-some (lambda (event)
                                  (and (equal (plist-get event :type) "config_changed")
                                       (string-match-p "Emacs" (or (plist-get event :message) ""))))
                                (bndos-test-role-transcript id)))
              (setq helper (bndos-test-role-child #'bndos-task-session-spawn-helper
                                                 "read-parent" "stub" "" "Summarize the parent"))
              (should (equal (plist-get helper :parent_session_id) id))
              (should (equal (bndos-task-get helper :origin :context) "read-parent"))
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt turns &rest _)
                           (should (member (plist-get once :prompt_id) turns))
                           (plist-get once :prompt_id))))
                (setq fork (bndos-task-session-fork t)))
              (should (equal (bndos-task-get fork :origin :kind) "fork")))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select dashboard (plist-get helper :id))) 25))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select dashboard (plist-get fork :id))) 25))
            (with-current-buffer dashboard
              (let ((parent (bndos-task--heading-position key))
                    (child (bndos-task--heading-position (plist-get helper :id) 'bndos-task-session-id)))
                (should (< parent child))
                (goto-char child)
                (should (equal (plist-get (bndos-task--session-at-point) :id) (plist-get helper :id)))
                (should (equal (get-text-property child 'bndos-task-review-parent) key)))
              (should (string-match-p "Fork" (buffer-string)))
              (should (= 2 (length (bndos-task-api-request
                                    "GET" (concat (bndos-task-session--path id) "/children")))))
              (let ((state (plist-get (bndos-test-scindo-status (plist-get helper :id)) :state)))
                (should (member state '("starting" "resuming" "working" "waiting" "idle" "limited"))))
              (bndos-test-actions-select dashboard key t)
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (prompt &rest _)
                           (should (string-prefix-p "Running child sessions" prompt))
                           "keep")))
                (should (equal "stopped" (plist-get (bndos-task-session-stop) :state))))
              (should-not (equal "stopped" (plist-get (bndos-test-scindo-status (plist-get helper :id)) :state)))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "fixture-deferred")))
                (should (member "model" (plist-get (bndos-task-session-change-model) :applies_on_resume))))))
        (bndos-test-actions-cleanup dashboard)))))

(defun bndos-test-role-findings (key)
  (append (gethash "comments" (plist-get (bndos-task-store-review key "local") :document)) nil))

(ert-deftest bndos-dashboard-roles-reviewer-threads-update-in-place ()
  (bndos-test-with-repo repo
    (let* ((task (bndos-test-scindo-start repo "feature"))
           (key (plist-get task :id))
           (id (plist-get task :session_id))
           (worktree (plist-get task :worktree))
           dashboard review reviewer finding)
      (unwind-protect
          (save-window-excursion
            (bndos-test-commit worktree "First change" "test.txt" "first\nold\n")
            (setq dashboard (bndos-task--open-dashboard repo))
            (should (bndos-proc-wait (lambda () (bndos-test-actions-select dashboard key t)) 25))
            (setq review (bndos-task-review-open key :select nil))
            (switch-to-buffer review)
            (should (bndos-test-actions-state id "idle"))
            (with-current-buffer dashboard
              (setq reviewer (bndos-test-role-child #'bndos-task-session-ask-reviewer
                                                   "fresh" "reviewer" "stub" "role findings first")))
            (should (equal (plist-get reviewer :role) "reviewer"))
            (should (bndos-proc-wait
                     (lambda ()
                       (with-current-buffer review
                         (setq finding (seq-find (lambda (comment)
                                                   (equal (gethash "body" comment) "Original wording"))
                                                 diff-review--comments))))
                     45))
            (bndos-test-write worktree "test.txt" "second\nnew\n")
            (bndos-test-git worktree "add" "--" "test.txt")
            (bndos-test-git worktree "commit" "-q" "-m" "Revise")
            (with-current-buffer dashboard
              (bndos-test-actions-select dashboard key t)
              (should (equal (plist-get reviewer :id)
                             (plist-get (bndos-test-role-child #'bndos-task-session-ask-reviewer
                                                               "fresh" "reviewer" "stub" "role findings second") :id))))
            (should (bndos-proc-wait
                     (lambda ()
                       (with-current-buffer review
                         (seq-some (lambda (comment) (equal "withdrawn" (gethash "reviewer_state" comment)))
                                   diff-review--comments)))
                     45))
            (with-current-buffer review
              (let ((updated (diff-review--comment (gethash "id" finding))))
                (should (equal (gethash "body" updated) "Revised wording"))
                (should (equal (gethash "lines" updated) [2 2]))
                (should (string-match-p "Reviewer" (bndos-task-review--thread-label updated))))))
        (bndos-test-actions-cleanup dashboard review)))))
