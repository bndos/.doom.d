;;; bndos-scindo-install.el --- Install the Scindo session manager -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'scindo-version)

(defconst bndos-scindo--releases "https://github.com/bndos/.doom.d/releases/download")
(defconst bndos-scindo--url "http://127.0.0.1:7358")
;; The exact label of the pre-installer LaunchAgent, used only for migration.
(defconst bndos-scindo--legacy-label "com.swivelnode.sessions")
(defvar bndos-scindo--prompted nil)

(defun bndos-scindo--binary ()
  (expand-file-name "~/.local/bin/scindo-sessions"))

(defun bndos-scindo--state ()
  (expand-file-name "~/.scindo/sessions"))

(defun bndos-scindo--target ()
  (let ((cpu (car (split-string system-configuration "-"))))
    (cond ((and (eq system-type 'darwin) (member cpu '("arm64" "aarch64")))
           "aarch64-apple-darwin")
          ((and (eq system-type 'gnu/linux) (member cpu '("aarch64" "x86_64")))
           (concat cpu "-unknown-linux-gnu"))
          (t (user-error "Unsupported Scindo platform: %s" system-configuration)))))

(defun bndos-scindo--call (program &rest args)
  (let ((default-directory temporary-file-directory))
    (with-temp-buffer
      (let ((status (apply #'process-file program nil '(t t) nil args)))
        (cons status (string-trim (buffer-string)))))))

(defun bndos-scindo--run (program &rest args)
  (pcase-let ((`(,status . ,output) (apply #'bndos-scindo--call program args)))
    (unless (equal status 0)
      (user-error "%s failed (%s): %s" (file-name-nondirectory program) status output))
    output))

(defun bndos-scindo--version (binary)
  (when (file-executable-p binary)
    (pcase-let ((`(,status . ,output) (bndos-scindo--call binary "--version")))
      (when (and (equal status 0)
                 (string-match "\\`scindo-sessions \\([0-9]+\\(?:\\.[0-9]+\\)+\\)\\'" output))
        (match-string 1 output)))))

(defun bndos-scindo--download (url file)
  (bndos-scindo--run "curl" "--disable" "--fail" "--silent" "--show-error" "--location"
                    "--proto-redir" "=https" "--connect-timeout" "10" "--max-time" "180"
                    "--output" file "--url" url))

(defun bndos-scindo--stage (directory target digest)
  (let* ((asset (format "scindo-sessions-%s-%s.tar.gz" bndos-scindo-version target))
         (base (format "%s/scindo-sessions-v%s/" bndos-scindo--releases bndos-scindo-version))
         (manifest (expand-file-name "SHA256SUMS" directory))
         (archive (expand-file-name asset directory))
         (binary (expand-file-name "scindo-sessions" directory)))
    (bndos-scindo--download (concat base "SHA256SUMS") manifest)
    (bndos-scindo--download (concat base asset) archive)
    (with-temp-buffer
      (insert-file-contents-literally manifest)
      (unless (re-search-forward (concat "^" digest "  " (regexp-quote asset) "$") nil t)
        (user-error "Scindo checksum manifest disagrees with the pin for %s" asset)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally archive)
      (unless (equal digest (secure-hash 'sha256 (current-buffer)))
        (user-error "Scindo archive checksum mismatch for %s" asset)))
    ;; Stream only the verified executable into a fresh regular file.
    (let ((coding-system-for-read 'binary)
          (coding-system-for-write 'binary))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (unless (equal 0 (process-file "tar" nil '(t nil) nil "-xOzf" archive "scindo-sessions"))
          (user-error "Could not extract the Scindo executable"))
        (write-region (point-min) (point-max) binary nil 'silent)))
    (set-file-modes binary #o755)
    (unless (equal (bndos-scindo--version binary) bndos-scindo-version)
      (user-error "Scindo archive contains an unexpected version"))
    binary))

(defun bndos-scindo--service (binary command &rest arguments)
  (json-parse-string
   (apply #'bndos-scindo--run binary "--state-dir" (bndos-scindo--state)
          "service" command arguments)
   :object-type 'plist :false-object nil))

(defun bndos-scindo--launchd-target (label)
  (format "gui/%d/%s" (user-uid) label))

(defun bndos-scindo--loaded-p (label)
  (pcase-let ((`(,status . ,output)
               (bndos-scindo--call "launchctl" "print" (bndos-scindo--launchd-target label))))
    (cond ((equal status 0) t)
          ((string-match-p "Could not find service" output) nil)
          (t (user-error "Could not inspect the Scindo LaunchAgent: %s" output)))))

(defun bndos-scindo--legacy-file ()
  (expand-file-name (concat "~/Library/LaunchAgents/" bndos-scindo--legacy-label ".plist")))

(defun bndos-scindo--port-free-p ()
  ;; Curl exit 7 means the loopback TCP connection could not be opened.
  (equal 7 (car (bndos-scindo--call "curl" "--disable" "--silent" "--noproxy" "*"
                                    "--max-time" "2" "--url" bndos-scindo--url))))

(defun bndos-scindo--busy-p (binary service-active)
  (if (bndos-scindo--port-free-p)
      (when service-active
        (user-error "Scindo is active but its sessions cannot be checked"))
    (let* ((process-environment (copy-sequence process-environment))
           ;; Use the manager's local admin token when checking all sessions.
           (sessions (progn
                       (setenv "SCINDO_SESSIONS_TOKEN" nil)
                       (setenv "NO_PROXY" "127.0.0.1")
                       (setenv "no_proxy" "127.0.0.1")
                       (json-parse-string
                        (bndos-scindo--run binary "--state-dir" (bndos-scindo--state)
                                           "--url" bndos-scindo--url "sessions")
                        :object-type 'plist))))
      (unless (and (vectorp sessions)
                   (seq-every-p (lambda (session) (stringp (plist-get session :state))) sessions))
        (user-error "Unexpected Scindo session list"))
      (seq-some (lambda (session)
                  (member (plist-get session :state) '("starting" "resuming" "working" "waiting")))
                sessions))))

(defun bndos-scindo--activate (staged binary)
  (let* ((service (bndos-scindo--service staged "status"))
         (name (plist-get service :service))
         (mac (eq system-type 'darwin))
         (legacy-file (and mac (bndos-scindo--legacy-file)))
         (legacy-backup (and mac (concat legacy-file ".disabled")))
         (legacy-loaded (and mac (bndos-scindo--loaded-p bndos-scindo--legacy-label))))
    (when (or legacy-loaded (and mac (file-exists-p legacy-file)))
      (unless (yes-or-no-p "Replace the previous Scindo LaunchAgent and keep its session state? ")
        (user-error "Scindo migration cancelled"))
      (when (and (file-exists-p legacy-file) (file-exists-p legacy-backup))
        (user-error "Move the previous LaunchAgent backup before migrating: %s" legacy-backup)))
    (when (bndos-scindo--busy-p staged (plist-get service :active))
      (unless (yes-or-no-p "Scindo has active work. Wait for sessions to settle? ")
        (user-error "Scindo installation deferred"))
      (while (bndos-scindo--busy-p staged (plist-get service :active))
        (sleep-for 2)))
    (when legacy-loaded
      (bndos-scindo--run "launchctl" "bootout" (bndos-scindo--launchd-target bndos-scindo--legacy-label)))
    (when (and mac (file-exists-p legacy-file))
      (rename-file legacy-file legacy-backup))
    (when (plist-get service :installed)
      (if mac
          (when (bndos-scindo--loaded-p name)
            (bndos-scindo--run "launchctl" "bootout" (bndos-scindo--launchd-target name)))
        (bndos-scindo--run "systemctl" "--user" "stop" name)))
    (let ((free (bndos-scindo--port-free-p)))
      ;; A supervisor can return before the old process closes its socket.
      (when (and (not free) (or legacy-loaded (plist-get service :installed)))
        (sleep-for 1)
        (setq free (bndos-scindo--port-free-p)))
      (unless free (user-error "Scindo port 7358 is still occupied")))
    (rename-file staged binary t)
    (unless (plist-get (bndos-scindo--service binary "install" "--listen" "127.0.0.1:7358") :active)
      ;; launchd can report a newly bootstrapped job before it starts.
      (sleep-for 1)
      (unless (plist-get (bndos-scindo--service binary "status") :active)
        (user-error "Scindo was installed but the service is inactive. Check M-x bndos/scindo-status")))))

;;;###autoload
(defun bndos/scindo-install ()
  "Install the pinned Scindo executable and start its per-user service."
  (interactive)
  (let* ((target (bndos-scindo--target))
         (digest (cdr (assoc target bndos-scindo-checksums)))
         (binary (bndos-scindo--binary))
         (bin-directory (file-name-directory binary))
         (lock (expand-file-name ".scindo-install.lock" bin-directory)))
    (unless (and digest (string-match-p "\\`[0-9a-f]\\{64\\}\\'" digest))
      (user-error "Scindo %s has no release checksum pinned for %s" bndos-scindo-version target))
    (make-directory bin-directory t)
    (make-directory lock)
    (unwind-protect
        (let ((directory (make-temp-file (expand-file-name ".scindo-install-" bin-directory) t)))
          (unwind-protect
              (bndos-scindo--activate (bndos-scindo--stage directory target digest) binary)
            (delete-directory directory t)))
      (delete-directory lock))
    (message "Scindo %s installed and service active" bndos-scindo-version)))

;;;###autoload
(defun bndos/scindo-update ()
  "Install the release pinned by the current Doom configuration."
  (interactive)
  (bndos/scindo-install))

;;;###autoload
(defun bndos/scindo-status ()
  "Show the installed Scindo version, release pin and service state."
  (interactive)
  (let* ((binary (bndos-scindo--binary))
         (installed (bndos-scindo--version binary))
         (state (condition-case err
                    (cond
                     ((and (eq system-type 'darwin)
                           (bndos-scindo--loaded-p bndos-scindo--legacy-label))
                      "previous LaunchAgent loaded")
                     (installed
                      (let ((service (bndos-scindo--service binary "status")))
                        (cond ((plist-get service :active) "active")
                              ((plist-get service :installed) "inactive")
                              (t "unconfigured"))))
                     (t "unknown"))
                  (error (error-message-string err)))))
    (message "Scindo installed: %s | pin: %s | service: %s"
             (or installed (if (file-executable-p binary) "unknown version" "missing"))
             bndos-scindo-version state)))

(defun bndos-scindo-maybe-install (problem url)
  "Offer the installer once when the default dashboard URL is unreachable."
  (when (and (not noninteractive)
             (not bndos-scindo--prompted)
             (equal (string-remove-suffix "/" url) bndos-scindo--url)
             (string-match-p "failed to reach the manager\\|credential unavailable" problem))
    (setq bndos-scindo--prompted t)
    (run-at-time
     0 nil
     (lambda ()
       (condition-case err
           (let ((installed (bndos-scindo--version (bndos-scindo--binary))))
             (when (and (or (not installed) (version< installed bndos-scindo-version))
                        (yes-or-no-p (format "Install Scindo %s from the Doom releases? "
                                              bndos-scindo-version)))
               (bndos/scindo-install)))
         (error (message "%s" (error-message-string err))))))))

(provide 'bndos-scindo-install)
