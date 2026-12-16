;;; bndos-task-store.el --- Scindo task and review data for Emacs -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'bndos-task-api)

(defvar bndos-task-store--rows (make-hash-table :test #'equal)
  "Scindo task rows by ID, and local review locations for primary checkouts.")

(defvar bndos-task-store-review-changed-hook nil
  "Functions called with a task ID after an out-of-buffer review write.")

(defun bndos-task-store-row (key)
  (or (gethash key bndos-task-store--rows) (user-error "Unknown task %s" key)))

(defun bndos-task-store-remember (row)
  (puthash (plist-get row :id) row bndos-task-store--rows)
  (plist-get row :id))

(defun bndos-task-store-refresh (key)
  (let ((row (bndos-task-store-row key)))
    (unless (plist-get row :review-only)
      (bndos-task-store-remember
       (bndos-task-api-project "status" (plist-get row :repo) :target key)))))

(defun bndos-task-store-operation (key action &rest fields)
  (let* ((row (bndos-task-store-row key))
         (out (apply #'bndos-task-api-project action (plist-get row :repo)
                     :target key fields)))
    (when (plist-get out :id) (bndos-task-store-remember out))
    out))

(defun bndos-task-store-review (key action &rest fields)
  (let* ((row (bndos-task-store-row key))
         (result (bndos-task-api-review
                  (plist-get row :repo)
                  (append (list :action action :branch (plist-get row :branch)) fields)
                  nil t)))
    (list :revision (gethash "revision" result) :document (gethash "document" result))))

(defun bndos-task-store-run (key operation)
  (let ((row (bndos-task-store-row key)))
    (bndos-task-api-request "POST" "/v1/projects/review-runs"
                            (list :repo (plist-get row :repo) :target key :operation operation))))

(defun bndos-task-store-common-dir (directory)
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory directory)))
      (when (zerop (process-file "git" nil '(t nil) nil
                                 "rev-parse" "--path-format=absolute" "--git-common-dir"))
        (file-name-as-directory (file-truename (string-trim (buffer-string))))))))

(defun bndos-task-store-record (row)
  "Build the fields used by the local review and dashboard from ROW."
  (let* ((repo (file-name-as-directory (plist-get row :repo)))
         (worktree (file-name-as-directory (plist-get row :worktree)))
         (git-dir (bndos-task-store-common-dir repo)))
    (list :key (plist-get row :id) :branch (plist-get row :branch) :scindo row
          :repo (list :main-path repo :common-dir git-dir
                      :project (file-name-nondirectory (directory-file-name repo)))
          :worktree (list :path worktree :handle (file-name-nondirectory (directory-file-name worktree)))
          :base (list :ref (plist-get row :parent))
          :agent (list :provider (plist-get row :agent) :session-id (plist-get row :session_id)
                       :mode-actual (plist-get row :mode) :model-actual (plist-get row :model)
                       :prompted (plist-get row :prompted_at))
          :brief (plist-get row :brief)
          :ticket (plist-get row :ticket)
          :requests (mapcar (lambda (run)
                              (list :id (plist-get run :id) :status (plist-get run :state)))
                            (plist-get row :review_requests))
          :review (list :state (plist-get row :review))
          :iterations (plist-get row :review_iterations))))

(defun bndos-task-store-load (key)
  (when-let* ((row (gethash key bndos-task-store--rows)))
    (let* ((record (bndos-task-store-record row))
           (review (bndos-task-store-review key "local"))
           (document (plist-get review :document)))
      (plist-put (plist-put record :document-revision (plist-get review :revision))
                 :threads (mapcar #'bndos-task-thread-from-comment
                                  (append (gethash "comments" document) nil))))))

(defun bndos-task-store-update (key fn)
  "Apply FN to the current threads of KEY and save by revision."
  (let* ((current (bndos-task-store-review key "local"))
         (document (plist-get current :document))
         (old (append (gethash "comments" document) nil))
         (record (plist-put (bndos-task-store-record (bndos-task-store-row key))
                            :threads (mapcar #'bndos-task-thread-from-comment old)))
         (updated (funcall fn record)))
    (puthash "comments"
             (vconcat (mapcar (lambda (thread)
                                (bndos-task-thread-to-comment
                                 thread (seq-find (lambda (comment)
                                                    (equal (gethash "id" comment) (plist-get thread :id)))
                                                  old)))
                              (plist-get updated :threads)))
             document)
    (bndos-task-store-review key "save_local" :expected (plist-get current :revision)
                             :document document)
    (run-hook-with-args 'bndos-task-store-review-changed-hook key)
    updated))

(defun bndos-task-review-file (record)
  (expand-file-name (concat "review/" (plist-get record :branch) ".json")
                    (bndos-task-get record :repo :common-dir)))

(defun bndos-task-now ()
  "Current time as an ISO 8601 string."
  (format-time-string "%FT%T%z"))

(defun bndos-task-new-id (prefix)
  "Return a fresh random identifier starting with PREFIX."
  (format "%s-%s" prefix (substring (secure-hash 'sha1 (format "%s%s%s%s" (random) (float-time)
                                                               (emacs-pid) (system-name)))
                                    0 10)))

(defun bndos-task-get (record &rest path)
  "Return the value at keyword PATH inside nested plist RECORD."
  (let ((value record))
    (dolist (key path value)
      (setq value (plist-get value key)))))

(defun bndos-task-put (record path value)
  "Return RECORD with the value at keyword list PATH set to VALUE."
  (if (null (cdr path))
      (plist-put (copy-sequence record) (car path) value)
    (plist-put (copy-sequence record) (car path)
               (bndos-task-put (plist-get record (car path)) (cdr path) value))))


(defun bndos-task--object-p (value)
  (and (consp value) (keywordp (car value))))

(defun bndos-task--without (plist keys)
  (cl-loop for (key value) on plist by #'cddr
           unless (memq key keys) append (list key value)))

(defun bndos-task--to-table (value)
  "VALUE, plists as hash tables and lists as vectors, for diff-review's JSON."
  (cond ((bndos-task--object-p value)
         (let ((table (make-hash-table :test #'equal)))
           (while value
             (puthash (substring (symbol-name (car value)) 1) (bndos-task--to-table (cadr value)) table)
             (setq value (cddr value)))
           table))
        ((consp value) (vconcat (mapcar #'bndos-task--to-table value)))
        ((memq value '(nil t)) value)
        ((symbolp value) (symbol-name value))
        (t value)))

(defun bndos-task--from-table (value)
  "VALUE as parsed by diff-review, as a plist, lists for vectors."
  (cond ((hash-table-p value)
         (let (out)
           (maphash (lambda (k v) (setq out (cons (bndos-task--from-table v) (cons (intern (concat ":" k)) out))))
                    value)
           (nreverse out)))
        ((vectorp value) (mapcar #'bndos-task--from-table value))
        (t value)))

(defconst bndos-task--anchor-own-keys '(:path :side :line :end-line :blob :base-blob :removed)
  "Anchor fields diff-review itself keeps; the rest go under \"bndos\".")

(defun bndos-task-thread-to-comment (thread &optional old)
  "THREAD as a diff-review comment, starting from its OLD comment if any."
  (let ((c (if old (copy-hash-table old) (make-hash-table :test #'equal)))
        (anchor (plist-get thread :anchor)))
    (puthash "id" (plist-get thread :id) c)
    (dolist (key '("path" "lines" "side" "blob" "base-blob" "removed")) (remhash key c))
    (when-let* ((path (plist-get anchor :path)))
      (puthash "path" path c)
      (when-let* ((line (plist-get anchor :line)))
        (puthash "lines" (vector line (or (plist-get anchor :end-line) line)) c))
      (when (equal (plist-get anchor :side) "old") (puthash "side" "old" c))
      (when-let* ((blob (plist-get anchor :blob))) (puthash "blob" blob c))
      (when-let* ((base (plist-get anchor :base-blob))) (puthash "base-blob" base c))
      (when-let* ((removed (plist-get anchor :removed)))
        (puthash "removed" (vconcat (mapcar #'vconcat removed)) c)))
    (puthash "author" (plist-get thread :author) c)
    (puthash "at" (or (plist-get thread :created) (bndos-task-now)) c)
    (puthash "body" (plist-get thread :body) c)
    (if (equal (plist-get thread :state) "resolved") (puthash "resolved" t c) (remhash "resolved" c))
    (let ((old-replies (append (and old (gethash "replies" old)) nil)))
      (puthash "replies"
               (vconcat
                (mapcar (lambda (reply)
                          (let ((r (or (seq-find (lambda (r) (equal (bndos-task-get (bndos-task--from-table r) :bndos :id)
                                                                    (plist-get reply :id)))
                                                 old-replies)
                                       (make-hash-table :test #'equal))))
                            (setq r (copy-hash-table r))
                            (puthash "author" (plist-get reply :author) r)
                            (puthash "at" (or (plist-get reply :created) (bndos-task-now)) r)
                            (puthash "body" (or (plist-get reply :body) "") r)
                            (puthash "bndos" (bndos-task--to-table
                                              (bndos-task--without reply '(:author :created :body)))
                                     r)
                            r))
                        (plist-get thread :replies)))
               c))
    (puthash "bndos" (bndos-task--to-table
                      (append (bndos-task--without thread '(:id :author :created :body :anchor :replies))
                              (when-let* ((extra (bndos-task--without anchor bndos-task--anchor-own-keys)))
                                (list :anchor extra))))
             c)
    c))

(defvar bndos-task--blob-lines (make-hash-table :test #'equal)
  "Blob id -> its lines: blobs never change.")

(defun bndos-task--blob-lines (directory blob)
  (or (gethash blob bndos-task--blob-lines)
      (with-temp-buffer
        (let ((default-directory (file-name-as-directory directory)))
          (when (zerop (process-file "git" nil t nil "cat-file" "blob" blob))
            (puthash blob (split-string (buffer-string) "\n") bndos-task--blob-lines))))))

(defvar bndos-task--blob-hunks (make-hash-table :test #'equal)
  "(OLD . NEW) blob ids -> their hunks: blobs never change.")

(defun bndos-task--blob-hunks (directory old new)
  "Hunks from blob OLD to NEW as (OLD-START OLD-COUNT NEW-START NEW-COUNT)."
  (let ((key (cons old new)))
    (or (gethash key bndos-task--blob-hunks)
        (with-temp-buffer
          (let ((default-directory (file-name-as-directory directory)))
            (when (zerop (process-file "git" nil t nil "diff" "-U0" "--no-color" old new))
              (goto-char (point-min))
              (let (hunks)
                (while (re-search-forward
                        "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@" nil t)
                  (push (list (string-to-number (match-string 1))
                              (if (match-string 2) (string-to-number (match-string 2)) 1)
                              (string-to-number (match-string 3))
                              (if (match-string 4) (string-to-number (match-string 4)) 1))
                        hunks))
                (puthash key (nreverse hunks) bndos-task--blob-hunks))))))))

(defun bndos-task-selection-diff (new-lines old-lines hunks first last &optional removed)
  "Lines FIRST..LAST of NEW-LINES as a unified diff from OLD-LINES, by HUNKS.
Unchanged lines start with a space, added ones with +, removed ones with -
where they were.  REMOVED, ranges (FIRST LAST) of old lines, says exactly
which removed lines are in (as a diff view selection gives them); without
it removed lines belong to the line they're drawn above, so each selected
line brings its whole block, and a deletion at the end of the file belongs
to the last line."
  (let ((final (length new-lines)) out)
    (cl-flet* ((wanted (k) (or (null removed) (seq-some (lambda (r) (<= (car r) k (cadr r))) removed)))
               (attach (hunk) (pcase-let ((`(,_ ,_ ,new-start ,new-count) hunk))
                                (if (zerop new-count) (1+ new-start) new-start)))
               (emit-removed (hunk)
                 (pcase-let ((`(,old-start ,old-count ,_ ,_) hunk))
                   (dotimes (i old-count)
                     (let ((k (+ old-start i)))
                       (when (wanted k)
                         (push (concat "-" (or (nth (1- k) old-lines) "")) out)))))))
      (cl-loop for n from first to last do
               (dolist (hunk hunks)
                 (when (and (> (nth 1 hunk) 0) (= n (attach hunk))) (emit-removed hunk)))
               (push (concat (if (seq-some (lambda (hunk)
                                             (pcase-let ((`(,_ ,_ ,new-start ,new-count) hunk))
                                               (and (> new-count 0) (<= new-start n (+ new-start new-count -1)))))
                                           hunks)
                                 "+" " ")
                             (or (nth (1- n) new-lines) ""))
                     out))
      (dolist (hunk hunks)
        (when (and (> (nth 1 hunk) 0)
                   (or (and removed (= (attach hunk) (1+ last)))   ; chosen below the last line
                       (and (>= last final) (zerop (nth 3 hunk)) (>= (nth 2 hunk) final))))
          (emit-removed hunk))))
    (mapconcat #'identity (nreverse out) "\n")))

(defun bndos-task-thread-with-selection (thread directory)
  "THREAD with its anchor's selected lines, when it has none.
Comments made in diff-review keep their lines, the blob they were made on
and the base's blob: the lines are rebuilt from those as a diff, with the
removed lines each brings, so an agent sees the change itself."
  (let ((anchor (plist-get thread :anchor)))
    (if-let* (((not (plist-get anchor :selection)))
              (line (plist-get anchor :line))
              (blob (plist-get anchor :blob))
              (lines (bndos-task--blob-lines directory blob)))
        (let* ((last (or (plist-get anchor :end-line) line))
               (base (plist-get anchor :base-blob))
               (old (and base (not (equal (plist-get anchor :side) "old")) (bndos-task--blob-lines directory base)))
               (hunks (and old (bndos-task--blob-hunks directory base blob)))
               (selection
                (if old
                    (bndos-task-selection-diff lines old hunks line last (plist-get anchor :removed))
                  (let ((prefix (if (equal (plist-get anchor :side) "old") "-" " ")))
                    (mapconcat (lambda (n) (concat prefix (or (nth (1- n) lines) "")))
                               (number-sequence line last) "\n")))))
          (plist-put (copy-sequence thread) :anchor
                     (append anchor (list :selection selection :text (nth (1- line) lines)))))
      thread)))

(defun bndos-task-thread-from-comment (c)
  "Diff-review comment C as a thread plist."
  (let* ((extras (bndos-task--from-table (gethash "bndos" c)))
         (lines (gethash "lines" c))
         (path (gethash "path" c))
         (stored (plist-get extras :state))
         (state (cond ((gethash "resolved" c) "resolved")
                      ;; Reopened in diff-review.
                      ((or (null stored) (equal stored "resolved")) "open")
                      (t stored))))
    (append
     (list :id (gethash "id" c)
           :kind (or (plist-get extras :kind) "comment")
           :author (gethash "author" c)
           :created (gethash "at" c)
           :state state
           :body (gethash "body" c)
           :anchor (when path
                     (append (list :path path :side (or (gethash "side" c) "new"))
                             (when (vectorp lines)
                               (append (list :line (aref lines 0))
                                       (unless (equal (aref lines 0) (aref lines 1))
                                         (list :end-line (aref lines 1)))))
                             (when-let* ((blob (gethash "blob" c))) (list :blob blob))
                             (when-let* ((base (gethash "base-blob" c))) (list :base-blob base))
                             (when-let* ((removed (gethash "removed" c)))
                               (list :removed (mapcar (lambda (r) (append r nil)) removed)))
                             (plist-get extras :anchor)))
           :replies (mapcar (lambda (r)
                              (append (list :author (gethash "author" r) :created (gethash "at" r)
                                            :body (gethash "body" r))
                                      (bndos-task--from-table (gethash "bndos" r))))
                            (gethash "replies" c)))
     (bndos-task--without extras '(:state :kind :anchor)))))

(defconst bndos-task-thread-states '("open" "sent" "addressed" "resolved"))

(defun bndos-task-thread (record id)
  (seq-find (lambda (thread) (equal (plist-get thread :id) id))
            (plist-get record :threads)))

(defun bndos-task-update-thread (record id fn)
  "Return RECORD with thread ID replaced by (FN THREAD)."
  (plist-put (copy-sequence record) :threads
             (mapcar (lambda (thread)
                       (if (equal (plist-get thread :id) id) (funcall fn thread) thread))
                     (plist-get record :threads))))

(cl-defun bndos-task-make-thread (&key kind author body anchor)
  "Return a new thread plist.  KIND is \"comment\" or \"question\"."
  (list :id (bndos-task-new-id "c")
        :kind kind
        :author author
        :created (bndos-task-now)
        :state "open"
        :body body
        :anchor anchor
        :replies nil
        :submissions nil))

(defun bndos-task-add-thread (record thread)
  (plist-put (copy-sequence record) :threads
             (append (plist-get record :threads) (list thread))))

(cl-defun bndos-task-make-reply (&key author body kind status files tests request)
  (list :id (bndos-task-new-id "m")
        :author author
        :kind (or kind "reply")
        :created (bndos-task-now)
        :body body
        :status status
        :files files
        :tests tests
        :request request))

(defun bndos-task-thread-add-reply (thread reply)
  (plist-put (copy-sequence thread) :replies
             (append (plist-get thread :replies) (list reply))))

(defun bndos-task-thread-set-state (thread state &optional actor note)
  "Return THREAD in STATE, recording ACTOR and NOTE as a state-change reply."
  (unless (member state bndos-task-thread-states)
    (error "Invalid thread state %S" state))
  (let ((thread (plist-put (copy-sequence thread) :state state)))
    (if (or actor note)
        (bndos-task-thread-add-reply
         thread (bndos-task-make-reply :author (or actor "system") :kind "state"
                                       :status state :body (or note "")))
      thread)))

(defun bndos-task-request (record id)
  (seq-find (lambda (request) (equal (plist-get request :id) id))
            (plist-get record :requests)))

(defun bndos-task-update-request (record id fn)
  (plist-put (copy-sequence record) :requests
             (mapcar (lambda (request)
                       (if (equal (plist-get request :id) id) (funcall fn request) request))
                     (plist-get record :requests))))

(defun bndos-task-in-flight-request (record)
  "Return RECORD's request that is still waiting on the agent, if any."
  (seq-find (lambda (request)
              (member (plist-get request :status) '("sending" "in-progress")))
            (plist-get record :requests)))

(defun bndos-task-unresolved-count (record)
  "Number of RECORD's threads that are not resolved."
  (seq-count (lambda (thread) (not (equal (plist-get thread :state) "resolved")))
             (plist-get record :threads)))

(provide 'bndos-task-store)
