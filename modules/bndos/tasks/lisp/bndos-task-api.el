;;; bndos-task-api.el --- Scindo session manager transport -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'bndos-proc)

(defgroup bndos-task nil
  "Worktrees, sessions and reviews."
  :group 'tools)

(defcustom bndos-task-service-url
  (or (getenv "SCINDO_SESSIONS_URL") "http://127.0.0.1:7358")
  "Loopback URL of the Scindo session manager."
  :type 'string)

(defcustom bndos-task-service-state-directory
  (or (getenv "SCINDO_SESSIONS_DIR") "~/.scindo/sessions")
  "Directory containing the local manager token."
  :type 'directory)

(defcustom bndos-task-session-program
  (expand-file-name "~/.local/bin/scindo-sessions")
  "Scindo executable used for agent-shell's ACP connection."
  :type 'file)

(defun bndos-task-api--secret (file)
  (with-temp-buffer
    (insert-file-contents-literally file)
    (let ((value (string-trim (buffer-string))))
      (unless (and (not (string-empty-p value)) (not (string-match-p "[\r\n\0]" value)))
        (user-error "Invalid credential in %s" file))
      value)))

(defun bndos-task-api--url (path)
  (let ((url (url-generic-parse-url bndos-task-service-url)))
    (unless (and (equal (url-type url) "http")
                 (member (url-host url) '("127.0.0.1" "[::1]" "::1" "localhost"))
                 (not (url-user url))
                 (member (url-filename url) '("" "/")))
      (user-error "Scindo needs a loopback HTTP URL"))
    (concat (string-remove-suffix "/" bndos-task-service-url) path)))

(defun bndos-task-api--config-value (value)
  "Quote VALUE for curl's stdin configuration."
  (concat "\"" (replace-regexp-in-string
                 "[\\\"\r\n\t]" (lambda (s)
                                    (concat "\\" (pcase s
                                                    ("\r" "r") ("\n" "n") ("\t" "t")
                                                    (_ s))))
                 value t t) "\""))

(defun bndos-task-api--input (body headers)
  ;; Send secrets and request bodies through stdin, outside process arguments.
  (concat
   (mapconcat (lambda (header) (concat "header = " (bndos-task-api--config-value header) "\n"))
              (cons (concat "Authorization: Bearer "
                            (bndos-task-api--secret
                             (expand-file-name "token" bndos-task-service-state-directory)))
                    headers))
   (when body
     (concat "header = \"Content-Type: application/json\"\ndata-binary = "
             (bndos-task-api--config-value
              (decode-coding-string (json-serialize body :null-object nil) 'utf-8))
             "\n"))))

(defun bndos-task-api--args (method path)
  (list "--disable" "--silent" "--show-error" "--noproxy" "*" "--connect-timeout" "3"
        "--config" "-" "--request" method "--url" (bndos-task-api--url path)))

(define-error 'bndos-task-api-children-running "Child sessions are running" 'user-error)

(defconst bndos-task-api--sync-timeout 2
  "Maximum seconds curl may block a command waiting for Scindo.")

(defconst bndos-task-api--async-timeout 45
  "Maximum seconds for a Scindo request running in the background.")

(defun bndos-task-api--check-timeout (status method)
  (when (equal status 28)
    (user-error "%s"
                (if (equal method "GET")
                    "Session manager timed out. Try again when it responds."
                  "Session manager timed out. Refresh to check whether the action completed."))))

(defconst bndos-task-api-outdated-message
  "Session manager is outdated. Update Scindo and restart its service.")

(defconst bndos-task-api--minimum-revision 1
  "Lowest API revision accepted from the Scindo version endpoint.")

(defvar bndos-task-api-compatibility-hook nil
  "Run when the session manager's compatibility warning changes.")

(defvar bndos-task-api-features-hook nil
  "Run when the session manager advertises a different set of features.")

(defvar bndos-task-api--outdated-manager nil)
(defvar bndos-task-api--version-probe nil)
(defvar bndos-task-api--features nil)

(defun bndos-task-api--manager ()
  (cons bndos-task-service-url (expand-file-name bndos-task-service-state-directory)))

(defun bndos-task-api-outdated-p ()
  (equal bndos-task-api--outdated-manager (bndos-task-api--manager)))

(defun bndos-task-api-feature-p (feature)
  (and (equal (car bndos-task-api--features) (bndos-task-api--manager))
       (member feature (cdr bndos-task-api--features))))

(defun bndos-task-api--set-outdated (manager outdated)
  (when (and (equal manager (bndos-task-api--manager))
             (not (eq outdated (bndos-task-api-outdated-p))))
    (setq bndos-task-api--outdated-manager (and outdated manager))
    (run-hooks 'bndos-task-api-compatibility-hook)))

(defun bndos-task-api--role-route-p (path)
  (or (equal path "/v1/harnesses")
      (and path
           (string-match-p
            (rx string-start "/v1/sessions/" (+ (not (any "/"))) "/"
                (or "models" "config" "children" "fork" "findings") string-end)
            path))))

(defun bndos-task-api--decode (raw status &optional native path manager)
  (unless (and (equal status 0) (string-match "\n\\([0-9][0-9][0-9]\\)\\'" raw))
    (user-error "Scindo request failed to reach the manager (curl %s)" status))
  (let* ((code (string-to-number (match-string 1 raw)))
         (body (substring raw 0 (match-beginning 0)))
         (success (<= 200 code 299))
         (value
          (unless (string-empty-p body)
            (condition-case err
                (cond ((and (eq native 'ndjson) success)
                       (mapcar (lambda (line) (json-parse-string line :object-type 'plist))
                               (split-string body "\n" t)))
                      ((eq native t) (json-parse-string body :null-object nil))
                      (t (json-parse-string body :object-type 'plist :array-type 'list
                                            :null-object nil :false-object nil)))
              (json-parse-error (when success (signal (car err) (cdr err))))))))
    (unless success
      ;; A missing Axum route has an empty body. A session missing from an
      ;; existing route has a JSON explanation and does not imply old code.
      (when (and (= code 404) (string-empty-p body)
                 (bndos-task-api--role-route-p path))
        (bndos-task-api--set-outdated manager t)
        (user-error "%s" bndos-task-api-outdated-message))
      (when (and (= code 409)
                 (equal (if (hash-table-p value) (gethash "code" value) (plist-get value :code))
                        "children_running"))
        (signal 'bndos-task-api-children-running nil))
      (user-error "Scindo HTTP %d: %s" code (or (if (eq native t) (and (hash-table-p value) (gethash "error" value))
                                (plist-get value :error)) body)))
    value))

(cl-defun bndos-task-api-request (method path &optional body &key headers callback native probe)
  "Request JSON at PATH using METHOD and BODY.
With CALLBACK, call it asynchronously with (VALUE ERROR)."
  (when (and (not probe) (bndos-task-api--role-route-p path) (bndos-task-api-outdated-p))
    (if callback
        (cl-return-from bndos-task-api-request
          (run-at-time 0 nil callback nil bndos-task-api-outdated-message))
      (user-error "%s" bndos-task-api-outdated-message)))
  (let ((manager (bndos-task-api--manager))
        (args (append (bndos-task-api--args method path)
                      (list "--max-time"
                            (number-to-string (if callback bndos-task-api--async-timeout
                                                bndos-task-api--sync-timeout))
                            "--write-out" "\n%{http_code}")))
        (input (condition-case nil
                   (bndos-task-api--input body headers)
                 (file-error
                  (let ((problem "Scindo credential unavailable. Check that the manager is running."))
                    (if callback
                        (cl-return-from bndos-task-api-request
                          (run-at-time 0 nil callback nil problem))
                      (user-error "%s" problem))))))
        (default-directory temporary-file-directory))
    (if callback
        (let (value problem)
          ;; The subprocess logger may log responses. Keep authenticated
          ;; responses and agent text out of it.
          (let ((bndos-proc-debug nil))
            (bndos-proc-run
             "curl" args :stdin input
             :callback (lambda (result)
                         (condition-case err
                             (let ((status (plist-get result :exit)))
                               (bndos-task-api--check-timeout status method)
                               (setq value (bndos-task-api--decode (plist-get result :stdout) status
                                                                   native (unless probe path) manager)))
                           (error (setq problem (error-message-string err))))
                         (funcall callback value problem)))))
      (with-temp-buffer
        (insert input)
        (let* ((coding-system-for-write 'utf-8-unix)
               (coding-system-for-read 'utf-8-unix)
               (status (apply #'call-process-region (point-min) (point-max)
                              "curl" t '(t nil) nil args)))
          (bndos-task-api--check-timeout status method)
          (bndos-task-api--decode (buffer-string) status native (unless probe path) manager))))))

(defun bndos-task-api-check-version ()
  "Check manager compatibility without waiting in a command."
  (let* ((manager (bndos-task-api--manager))
         (probe (setq bndos-task-api--version-probe (list manager))))
    (bndos-task-api-request
     "GET" "/v1/version" nil
     :callback
     (lambda (value problem)
       (when (and (eq probe bndos-task-api--version-probe)
                  (equal manager (bndos-task-api--manager)))
         (unless problem
           (let ((features (cons manager (plist-get value :features))))
             (unless (equal features bndos-task-api--features)
               (setq bndos-task-api--features features)
               (run-hooks 'bndos-task-api-features-hook))))
         (cond
          ((and (not problem) (integerp (plist-get value :api_revision)))
           (bndos-task-api--set-outdated
            manager (< (plist-get value :api_revision) bndos-task-api--minimum-revision)))
          ;; Builds with session roles predate the version endpoint.
          ((and problem (string-prefix-p "Scindo HTTP 404:" problem))
           (when (equal manager (car bndos-task-api--features))
             (setq bndos-task-api--features nil)
             (run-hooks 'bndos-task-api-features-hook))
           (bndos-task-api-request
            "GET" "/v1/harnesses" nil :probe t
            :callback
            (lambda (_harnesses error)
              (let ((missing (equal error "Scindo HTTP 404: ")))
                (when (and (eq probe bndos-task-api--version-probe) (or (not error) missing))
                  (bndos-task-api--set-outdated manager missing))))))))))))

(defun bndos-task-api-permission-settings (&optional repo callback)
  "Read the effective limit for REPO or the global limit."
  (bndos-task-api-request "GET"
                          (if repo (concat "/v1/config?repo=" (bndos-task-api-segment repo))
                            "/v1/config")
                          nil :callback callback))

(defun bndos-task-api-set-permission-limit (repo level)
  "Set REPO's limit, or the global limit if REPO is nil.
A nil LEVEL clears the override."
  (bndos-task-api-request "PUT" "/v1/config"
                          (list :repo repo :max_permissions level)))

(defun bndos-task-api-project (action repo &rest fields)
  (bndos-task-api-request "POST" "/v1/projects/operations"
                          (append (list :action action :repo repo) fields)))

(defun bndos-task-api-review (repo operation &optional pr native callback)
  (bndos-task-api-request "POST" "/v1/projects/review"
                          (list :repo repo :pr pr :operation operation)
                          :native native :callback callback))

(defun bndos-task-api-segment (value)
  (url-hexify-string value))

(defun bndos-task-api--event-filter (receive native)
  "Return an SSE process filter that decodes events for RECEIVE."
  (let (line-parts data)
    (lambda (_ chunk)
      (let ((start 0)
            end)
        (while (setq end (string-search "\n" chunk start))
          (push (substring chunk start end) line-parts)
          (setq start (1+ end))
          ;; A dashboard data line can be over a megabyte. Join its
          ;; pieces once instead of copying and rescanning it per read.
          (let ((line (string-remove-suffix "\r" (string-join (nreverse line-parts)))))
            (setq line-parts nil)
            (cond
             ((string-prefix-p "data:" line)
              (push (substring line (if (string-prefix-p "data: " line) 6 5)) data))
             ((and (string-empty-p line) data)
              (let ((payload (if (cdr data) (string-join (nreverse data) "\n") (car data))))
                (setq data nil)
                (condition-case err
                    (funcall receive
                             (if native
                                 (json-parse-string payload :null-object nil)
                               (json-parse-string payload :object-type 'plist :array-type 'list
                                                  :null-object nil :false-object nil)))
                  (error (message "Scindo event: %s" (error-message-string err)))))))))
        (when (< start (length chunk))
          (push (if (zerop start) chunk (substring chunk start)) line-parts))))))

(defconst bndos-task-api--stream-timeout 25
  "Seconds to wait for the manager's 15-second SSE keepalive.")

(defun bndos-task-api--expire-stream (process)
  (when (and (process-live-p process)
             (> (- (float-time) (process-get process 'scindo-last-read))
                bndos-task-api--stream-timeout))
    (delete-process process)))

(defun bndos-task-api-follow (path receive disconnected &optional native)
  "Connect to the SSE resource PATH and pass each JSON event to RECEIVE.
DISCONNECTED runs when the stream closes.  The caller owns reconnection.
With NATIVE, keep JSON objects, arrays, and booleans distinct."
  (let ((args (bndos-task-api--args "GET" path))
        (input (bndos-task-api--input nil '("Accept: text/event-stream")))
        (default-directory temporary-file-directory)
        (filter (bndos-task-api--event-filter receive native))
        process expiry)
    (setq process
          (make-process
           :name "scindo-events" :command (append (list "curl") args '("--no-buffer" "--fail"))
           :connection-type 'pipe :coding 'utf-8-unix :noquery t :stderr nil
           :filter (lambda (proc chunk)
                     (process-put proc 'scindo-last-read (float-time))
                     (funcall filter proc chunk))
           :sentinel (lambda (proc _)
                       (unless (process-live-p proc)
                         (when expiry (cancel-timer expiry))
                         (funcall disconnected proc)))))
    (process-put process 'scindo-last-read (float-time))
    (setq expiry (run-at-time 5 5 #'bndos-task-api--expire-stream process))
    (process-send-string process input)
    (process-send-eof process)
    process))

(provide 'bndos-task-api)
