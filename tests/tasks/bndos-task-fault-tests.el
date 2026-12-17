;;; bndos-task-fault-tests.el --- ACP fault cases against private Scindo -*- lexical-binding: t; -*-

(require 'test-helper)
(require 'bndos-task-canvas)
(require 'bndos-task-dashboard-session)

(defun bndos-test-fault-request (method path &optional body native)
  (pcase-let ((`(,value ,problem)
               (bndos-test-await
                (lambda (callback)
                  (bndos-task-api-request method path body :native native :callback callback)))))
    (should-not problem)
    value))

(defun bndos-test-fault-session (path &optional state)
  (if (not state)
      (bndos-test-fault-request "GET" path)
    (should
     (bndos-proc-wait
      (lambda ()
        (let ((session (bndos-test-fault-session path)))
          (and (equal (plist-get session :state) state) session)))
      10))))

(defun bndos-test-fault-marker (path stage)
  (let ((file (expand-file-name (concat (file-name-nondirectory path) "." stage)
                                 (getenv "BNDOS_TEST_FAULTS"))))
    (should (bndos-proc-wait (lambda () (file-exists-p file)) 10))
    (with-temp-buffer
      (insert-file-contents file)
      (json-parse-buffer :object-type 'plist))))

(defun bndos-test-fault-process-exited-p (pid)
  (let ((attributes (process-attributes pid)))
    (or (null attributes) (equal (alist-get 'state attributes) "Z"))))

(defun bndos-test-fault-reaped (pid)
  (should (bndos-proc-wait (lambda () (bndos-test-fault-process-exited-p pid)) 5)))

(defun bndos-test-fault-prompt (path text)
  (plist-get (bndos-test-fault-request "POST" (concat path "/prompts") (list :text text))
             :prompt_id))

(defun bndos-test-fault-events (path type)
  (seq-filter (lambda (event) (equal (plist-get event :type) type))
              (bndos-test-fault-request "GET" (concat path "/transcript") nil 'ndjson)))

(defun bndos-test-fault-text (event)
  (bndos-task-get event :update :content :text))

(defun bndos-test-fault-assert-turn (path prompt reason)
  (let ((event (car (bndos-test-fault-events path "prompt_finished"))))
    (should (equal (plist-get event :prompt_id) prompt))
    (should (equal (plist-get event :stop_reason) reason))))

(defun bndos-test-fault-stop (path)
  (bndos-test-fault-request "POST" (concat path "/lifecycle") '(:action "stop" :force t))
  (bndos-test-fault-session path "stopped"))

(defmacro bndos-test-with-fault-session (path harness &rest body)
  "Run BODY with PATH bound to a disposable session route using HARNESS."
  (declare (indent 2))
  `(progn
     (should (file-directory-p (getenv "BNDOS_TEST_FAULTS")))
     (should-not (string-suffix-p ":7358" bndos-task-service-url))
     (let* ((cwd (make-temp-file (expand-file-name "fault-" (getenv "BNDOS_TEST_WORKSPACES")) t))
            (session (bndos-test-fault-request
                      "POST" "/v1/sessions" (list :cwd cwd :harness ,harness :permissions "ask")))
            (,path (concat "/v1/sessions/" (plist-get session :id))))
       (unwind-protect
           (progn ,@body)
         (ignore-errors (bndos-test-fault-stop ,path))))))

(ert-deftest bndos-fault-agent-reaps-peer-that-ignores-eof ()
  (bndos-test-with-fault-session path "fault"
    (let* ((prompt (bndos-test-fault-prompt path "fault:ignore-eof"))
           (pid (plist-get (bndos-test-fault-marker path "turn") :pid)))
      (bndos-test-fault-session path "idle")
      (bndos-test-fault-assert-turn path prompt "end_turn")
      (bndos-test-fault-stop path)
      (should (= pid (plist-get (bndos-test-fault-marker path "eof") :pid)))
      (bndos-test-fault-reaped pid))))

(ert-deftest bndos-fault-agent-reaps-stdout-holding-grandchild ()
  (bndos-test-with-fault-session path "fault"
    (bndos-test-fault-prompt path "fault:grandchild")
    (let* ((marker (bndos-test-fault-marker path "grandchild"))
           (parent (plist-get marker :pid))
           (child (plist-get marker :child)))
      (bndos-test-fault-reaped parent)
      (when (equal (plist-get (bndos-test-fault-session path) :state) "working")
        (message "Fault observation: exited parent still appears working while its grandchild holds stdout"))
      (bndos-test-fault-stop path)
      (bndos-test-fault-reaped child))))

(ert-deftest bndos-fault-agent-preserves-partial-output-on-crash ()
  (bndos-test-with-fault-session path "fault"
    (let* ((prompt (bndos-test-fault-prompt path "fault:crash"))
           (failed (bndos-test-fault-session path "failed"))
           (updates (bndos-test-fault-events path "update")))
      (should (string-match-p "exited or closed" (plist-get failed :state_reason)))
      (should (equal (mapcar #'bndos-test-fault-text updates) '("Partial turn before the crash")))
      (bndos-test-fault-assert-turn path prompt "failed")
      (should (= 1 (length (bndos-test-fault-events path "prompt_started")))))))

(ert-deftest bndos-fault-agent-cancels-a-silent-turn ()
  (bndos-test-with-fault-session path "fault"
    (let* ((prompt (bndos-test-fault-prompt path "fault:hang"))
           (pid (plist-get (bndos-test-fault-marker path "turn") :pid)))
      (should (equal "working" (plist-get (bndos-test-fault-session path) :state)))
      (should-not (bndos-test-fault-events path "update"))
      (should (hash-table-p (bndos-test-fault-request "GET" "/v1/dashboard" nil t)))
      (bndos-test-fault-request "POST" (concat path "/prompts/" prompt "/cancel"))
      (bndos-test-fault-session path "stopped")
      (bndos-test-fault-assert-turn path prompt "cancelled")
      (bndos-test-fault-reaped pid))))

(ert-deftest bndos-fault-agent-reports-malformed-json ()
  (bndos-test-with-fault-session path "fault"
    (let* ((prompt (bndos-test-fault-prompt path "fault:malformed"))
           (failed (bndos-test-fault-session path "failed")))
      (should (string-match-p "invalid JSON" (plist-get failed :state_reason)))
      (bndos-test-fault-assert-turn path prompt "failed"))))

(ert-deftest bndos-fault-agent-ignores-out-of-order-and-foreign-frames ()
  (bndos-test-with-fault-session path "fault"
    (let ((prompt (bndos-test-fault-prompt path "fault:out-of-order")))
      (bndos-test-fault-session path "idle")
      (bndos-test-fault-assert-turn path prompt "end_turn")
      (should (equal '("Correct response follows")
                     (mapcar #'bndos-test-fault-text (bndos-test-fault-events path "update")))))))

(ert-deftest bndos-fault-agent-delivers-a-megabyte-of-chunks-in-order ()
  (bndos-test-with-fault-session path "fault"
    (let ((prompt (bndos-test-fault-prompt path "fault:large-output")))
      (bndos-test-fault-session path "idle")
      (bndos-test-fault-assert-turn path prompt "end_turn")
      (let ((texts (mapcar #'bndos-test-fault-text (bndos-test-fault-events path "update"))))
        (should (equal (append (make-list 32 32768) '(21)) (mapcar #'length texts)))
        (should (equal (car (last texts)) "Large output finished"))))))

(ert-deftest bndos-fault-agent-keeps-large-tool-call-data ()
  (bndos-test-with-fault-session path "fault"
    (let ((prompt (bndos-test-fault-prompt path "fault:large-tool-call")))
      (bndos-test-fault-session path "idle")
      (bndos-test-fault-assert-turn path prompt "end_turn")
      (let* ((event (car (bndos-test-fault-events path "update")))
             (bytes (length (bndos-task-get event :update :rawInput :preview))))
        (should (equal "large-tool" (bndos-task-get event :update :toolCallId)))
        (should (= bytes (* 512 1024)))))))

(defun bndos-test-fault-assert-frame-limit (fault)
  (bndos-test-with-fault-session path "fault"
    (let* ((prompt (bndos-test-fault-prompt path fault))
           (failed (bndos-test-fault-session path "failed")))
      (should (string-match-p "larger than 4 MiB" (plist-get failed :state_reason)))
      (should-not (bndos-test-fault-events path "update"))
      (bndos-test-fault-assert-turn path prompt "failed"))))

(ert-deftest bndos-fault-agent-rejects-an-oversized-output-frame ()
  (bndos-test-fault-assert-frame-limit "fault:oversized-output"))

(ert-deftest bndos-fault-agent-rejects-an-oversized-tool-call-frame ()
  (bndos-test-fault-assert-frame-limit "fault:oversized-tool-call"))

(ert-deftest bndos-fault-agent-clears-orphaned-permission-and-canvas-on-stop ()
  (bndos-test-with-fault-session path "fault"
    (let ((snapshot (bndos-test-fault-request "GET" (concat path "/canvases") nil t)))
      (if (getenv "BNDOS_REQUIRE_CANVAS_SETTLEMENT")
          (should (gethash "state" snapshot))
        (skip-unless (gethash "state" snapshot))))
    (let* ((canvas (bndos-task-canvas-buffer (file-name-nondirectory path)))
           (prompt (bndos-test-fault-prompt path "fault:permission-exit"))
           (pid (plist-get (bndos-test-fault-marker path "turn") :pid)))
      (unwind-protect
          (progn
            (bndos-test-fault-reaped pid)
            (should (bndos-proc-wait
                     (lambda () (bndos-test-fault-events path "permission_requested")) 10))
            (when (equal (plist-get (bndos-test-fault-session path) :state) "waiting")
              (message "Fault observation: exited peer leaves a permission pending until cancellation"))
            (let ((state (bndos-test-fault-stop path)))
              (should-not (plist-get state :pending)))
            (let ((document (gethash "canvases" (bndos-test-fault-request
                                                "GET" (concat path "/canvases") nil t))))
              (should (gethash "withdrawn_at" (aref (gethash "main" document) 1))))
            (with-current-buffer canvas
              (should (bndos-proc-wait (lambda () (string-search "Withdrawn" (buffer-string))) 10))
              (should-not (string-search "⏵ Answer" (buffer-string))))
            (should (equal prompt (plist-get (car (last (bndos-test-fault-events
                                                         path "prompt_started"))) :prompt_id))))
        (kill-buffer canvas)))))

(ert-deftest bndos-fault-agent-accepts-unlisted-model-and-mode-as-labels ()
  (bndos-test-with-fault-session path "fault-selection"
    (let* ((session (bndos-test-fault-session path "idle"))
           (catalog (bndos-test-fault-request "GET" (concat path "/models")))
           (prompt (bndos-test-fault-prompt path "Still usable")))
      (should (equal (plist-get session :model) "unlisted-model"))
      (should (equal (plist-get session :mode) "unlisted-mode"))
      (should-not (member "unlisted-model" (bndos-task-session--model-ids catalog)))
      (bndos-test-fault-session path "idle")
      (bndos-test-fault-assert-turn path prompt "end_turn")
      (should (equal '("Echo: Still usable")
                     (mapcar #'bndos-test-fault-text (bndos-test-fault-events path "update")))))))

(ert-deftest bndos-fault-agent-keeps-dashboard-responsive-during-slow-start ()
  (bndos-test-with-fault-session path "fault-slow"
    (bndos-test-fault-marker path "initialize")
    (should (member (plist-get (bndos-test-fault-session path) :state) '("starting" "launching")))
    (let ((start (float-time)))
      (should (hash-table-p (bndos-test-fault-request "GET" "/v1/dashboard" nil t)))
      (should (< (- (float-time) start) 2)))
    (write-region "" nil (expand-file-name (concat (file-name-nondirectory path) ".start")
                                            (getenv "BNDOS_TEST_FAULTS")) nil 'silent)
    (bndos-test-fault-session path "idle")
    (let ((prompt (bndos-test-fault-prompt path "Started")))
      (bndos-test-fault-session path "idle")
      (bndos-test-fault-assert-turn path prompt "end_turn"))))

(provide 'bndos-task-fault-tests)
