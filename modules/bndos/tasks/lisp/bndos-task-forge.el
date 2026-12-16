;;; bndos-task-forge.el --- Scindo provider for task-review drafts -*- lexical-binding: t; -*-

(require 'bndos-review-outbox)
(require 'bndos-task-api)

(defvar bndos-task-review-key)
(defvar bndos-task-review--opening)

(defcustom bndos-task-forge-approval-file nil
  "Operator credential for explicit draft submission through Scindo."
  :type '(choice (const nil) file)
  :group 'bndos-task)

(defvar bndos-task-forge--stores (make-hash-table :test #'equal)
  "Managed draft stores, keyed by the outbox's repository and PR location.")

(defun bndos-task-forge--managed-p (review)
  (and (buffer-live-p review)
       (or (buffer-local-value 'bndos-task-review-key review)
           bndos-task-review--opening)))

(defun bndos-task-forge--store (store &optional review)
  (let ((path (funcall store review))
        (review (or review (ignore-errors (diff-review--review-buffer)))))
    (when (and path (bndos-task-forge--managed-p review))
      (with-current-buffer review
        (puthash path (cons diff-review--root (plist-get bndos-review-github--state :number))
                 bndos-task-forge--stores)))
    path))

(defun bndos-task-forge--message (message)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (key '(:id :author :at :body))
      (puthash (substring (symbol-name key) 1) (plist-get message key) table))
    table))

(defun bndos-task-forge--thread (thread)
  (let* ((messages (plist-get thread :messages))
         (table (bndos-task-forge--message (car messages)))
         (id (plist-get thread :id)))
    (puthash "id" (concat "github:" id) table)
    (puthash "external" "GitHub" table)
    (puthash "thread-id" id table)
    ;; The projection has no diff side or start line. Use a file anchor.
    (puthash "path" (plist-get thread :path) table)
    (puthash "resolved" (plist-get thread :resolved) table)
    (puthash "github-outdated" (plist-get thread :outdated) table)
    (when-let* ((remote (plist-get (car messages) :id)))
      (puthash "reply-to" remote table))
    (puthash "replies" (vconcat (mapcar #'bndos-task-forge--message (cdr messages))) table)
    table))

(defun bndos-task-forge--note (message)
  (let* ((table (bndos-task-forge--message message))
         (review (plist-get message :review)))
    (puthash "id" (concat "github:" (gethash "id" table)) table)
    (puthash "external" "GitHub" table)
    (puthash "note" t table)
    (puthash "where" "conversation" table)
    (puthash "chip" (or review "Comment") table)
    (puthash "chip-face" 'diff-review-state-note table)
    table))

(defun bndos-task-forge--show (review details pr projection manual)
  (with-current-buffer review
    (let* ((thread-data (plist-get projection :threads))
           (threads (mapcar #'bndos-task-forge--thread thread-data))
           (notes (mapcar #'bndos-task-forge--note (plist-get projection :conversation)))
           (state (downcase (plist-get details :state))))
      (setq bndos-review-github--comments (append threads notes)
            bndos-review-github--hidden (and (not manual) (not (equal state "open")))
            bndos-review-github--state
            (list :number (plist-get pr :number) :owner (plist-get pr :owner) :name (plist-get pr :name)
                  :url (plist-get details :url) :head-oid (plist-get details :headRefOid)
                  :base-oid (plist-get details :baseRefOid) :pr-state state :threads (length threads)
                  :resolved (seq-count (lambda (th) (plist-get th :resolved)) thread-data)
                  :outdated (seq-count (lambda (th) (plist-get th :outdated)) thread-data)
                  :notes (length notes) :manual manual :at (current-time)))
      (when-let* ((store (bndos-review-outbox-store review)))
        (remhash store bndos-review-outbox--cache)
        (bndos-review-outbox--watch store))
      (bndos-review-github--show review))))

(defun bndos-task-forge--refresh (refresh &optional review manual)
  (let ((review (or review (diff-review--review-buffer))))
    (if (or (not (bndos-task-forge--managed-p review))
            (buffer-local-value 'bndos-review-github-borrow review))
        (funcall refresh review manual)
      (with-current-buffer review
        (let ((repo diff-review--root))
          (setq bndos-review-github--state
                (append (list :fetching t :manual manual)
                        (bndos-review-github--known bndos-review-github--state)))
          (bndos-task-api-request
           "POST" "/v1/projects/review" (list :repo repo :operation '(:action "pull_request"))
           :callback
           (lambda (result problem)
             (when (buffer-live-p review)
               (if problem
                   (bndos-review-github--fail review problem)
                 (let ((details (plist-get result :details))
                       (pr (plist-get result :pull_request)))
                   (bndos-task-api-request
                    "POST" "/v1/projects/review"
                    (list :repo repo :pr (plist-get pr :number) :operation '(:action "threads" :all t))
                    :callback (lambda (projection failure)
                                (when (buffer-live-p review)
                                  (if failure (bndos-review-github--fail review failure)
                                    (bndos-task-forge--show review details pr projection manual)))))))))))))))

(defun bndos-task-forge--operation (location operation)
  (bndos-task-api-review (car location) operation (cdr location)))

(defun bndos-task-forge--load (load store)
  (if-let* ((location (gethash store bndos-task-forge--stores)))
      (plist-get (bndos-task-forge--operation location '(:action "list")) :drafts)
    (funcall load store)))

(defun bndos-task-forge--create (create store draft)
  (if-let* ((location (gethash store bndos-task-forge--stores)))
      (let* ((target (plist-get draft :target))
             (fields (cl-loop for (key value) on target by #'cddr
                              when (memq key '(:kind :thread :path :line :start_line :side))
                              append (list key value)))
             (fields (if (equal (plist-get target :kind) "reply")
                         (list :kind "reply" :thread (plist-get target :thread)) fields))
             (out (bndos-task-forge--operation
                   location (list :action "add" :target fields :body (plist-get draft :body)
                                  :author (plist-get draft :author)))))
        (bndos-review-outbox-changed store)
        (plist-get out :draft))
    (funcall create store draft)))

(defun bndos-task-forge--change (change store id revision body &optional author)
  (if-let* ((location (gethash store bndos-task-forge--stores)))
      (condition-case err
          (progn
            (bndos-task-forge--operation location (list :action "edit" :id id :expected revision
                                                       :body body :author (or author (user-login-name))))
            (bndos-review-outbox-changed store)
            nil)
        (user-error (error-message-string err)))
    (funcall change store id revision body author)))

(defun bndos-task-forge--remove (remove store id revision)
  (if-let* ((location (gethash store bndos-task-forge--stores)))
      (condition-case err
          (progn
            (bndos-task-forge--operation location (list :action "delete" :id id :expected revision))
            (bndos-review-outbox-changed store)
            nil)
        (user-error (error-message-string err)))
    (funcall remove store id revision)))

(defun bndos-task-forge--revision (hash draft)
  (or (plist-get draft :revision) (funcall hash draft)))

(defun bndos-task-forge--reconcile (reconcile review sent)
  (unless (bndos-task-forge--managed-p review) (funcall reconcile review sent)))

(defun bndos-task-forge--watch (watch store)
  (if (gethash store bndos-task-forge--stores)
      (unless (assoc store bndos-review-outbox--watches)
        (when-let* ((descriptors
                     (delq nil (mapcar (lambda (state)
                                        (let ((path (expand-file-name state store)))
                                          (when (file-directory-p path)
                                            (ignore-errors
                                              (file-notify-add-watch
                                               path '(change)
                                               (lambda (_) (bndos-review-outbox-changed store)))))))
                                      bndos-review-outbox--states))))
          (push (cons store descriptors) bndos-review-outbox--watches)))
    (funcall watch store)))

(defun bndos-task-forge--send (send)
  (let* ((review (diff-review--review-buffer))
         (store (and (bndos-task-forge--managed-p review) (bndos-review-outbox-store review)))
         (location (and store (gethash store bndos-task-forge--stores))))
    (if (not location)
        (funcall send)
      (when (buffer-local-value 'bndos-review-outbox--sending review)
        (user-error "Scindo is already submitting drafts for this review"))
      (let* ((drafts (seq-filter (lambda (draft) (member (plist-get draft :state) '("drafts" "sending")))
                                 (bndos-review-outbox-load store)))
             (chosen (if drafts (funcall bndos-review-outbox-choose-function review drafts)
                       (user-error "No drafts to send")))
             (head (plist-get (buffer-local-value 'bndos-review-github--state review) :head-oid)))
        (when (and chosen (yes-or-no-p (format "Submit or reconcile %d selected draft(s) for PR #%d? "
                                               (length chosen) (cdr location))))
          (let ((approval (bndos-task-api--secret
                           (or bndos-task-forge-approval-file
                               (user-error "Set bndos-task-forge-approval-file first")))))
            (with-current-buffer review (setq bndos-review-outbox--sending t))
            (condition-case err
                (bndos-task-api-request
                 "POST" "/v1/projects/draft-submissions"
                 (list :repo (car location) :pr (cdr location) :head head
                       :drafts (vconcat (mapcar (lambda (draft)
                                                 (list :id (plist-get draft :id)
                                                       :revision (plist-get draft :revision)))
                                               chosen)))
                 :headers (list (concat "X-Scindo-Forge-Approval: " approval))
                 :callback (lambda (result failure)
                             (bndos-task-forge--sent review store result failure)))
              (error
               (with-current-buffer review (setq bndos-review-outbox--sending nil))
               (signal (car err) (cdr err))))))))))

(defun bndos-task-forge--sent (review store result failure)
  (let ((summary (or failure
                     (mapconcat (lambda (receipt)
                                  (format "%s: %s%s" (plist-get receipt :id)
                                          (plist-get receipt :state)
                                          (if-let* ((err (plist-get receipt :error)))
                                              (concat " (" err ")") "")))
                                (plist-get result :receipts) "; "))))
    (when (buffer-live-p review)
      (with-current-buffer review
        (setq bndos-review-outbox--sending nil
              bndos-review-outbox-report summary)))
    (bndos-review-outbox-changed store)
    (message "%s" summary)))

(defun bndos-task-forge--put-back (put-back)
  (if (bndos-task-forge--managed-p (diff-review--review-buffer))
      (user-error "Use draft submission to reconcile the receipt with Scindo")
    (funcall put-back)))

(advice-add 'bndos-review-github-refresh :around #'bndos-task-forge--refresh)
(advice-add 'bndos-review-outbox-store :around #'bndos-task-forge--store)
(advice-add 'bndos-review-outbox-load :around #'bndos-task-forge--load)
(advice-add 'bndos-review-outbox-create :around #'bndos-task-forge--create)
(advice-add 'bndos-review-outbox-change :around #'bndos-task-forge--change)
(advice-add 'bndos-review-outbox-remove :around #'bndos-task-forge--remove)
(advice-add 'bndos-review-outbox-hash :around #'bndos-task-forge--revision)
(advice-add 'bndos-review-outbox-reconcile :around #'bndos-task-forge--reconcile)
(advice-add 'bndos-review-outbox--watch :around #'bndos-task-forge--watch)
(advice-add 'bndos-review-send :around #'bndos-task-forge--send)
(advice-add 'bndos-review-draft-put-back :around #'bndos-task-forge--put-back)

(provide 'bndos-task-forge)
