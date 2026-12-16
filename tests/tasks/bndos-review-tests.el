;;; bndos-review-tests.el --- Review buffers, agent routing, dashboard, the CLI -*- lexical-binding: t; -*-

(require 'test-helper)
(require 'bndos-task-review)
(require 'bndos-task-agent)
(require 'bndos-task-dashboard)

(defun bndos-test-task (repo branch base)
  "Create a worktree with a Scindo parent; return (KEY . WORKTREE)."
  (let* ((wt (bndos-test-worktree repo branch base))
         (common (bndos-task--common-dir-sync wt))
         (key (bndos-task-ensure-record common wt branch)))
    (bndos-task-store-operation key "set_parent" :base base)
    (cons key wt)))

(defvar bndos-test-standalone-review nil
  "Whether a test fixture opens an ordinary diff-review without Scindo.")

(defun bndos-test-open-review (key)
  "Open task KEY's review (diff-review loads it synchronously); return its buffer."
  (if bndos-test-standalone-review
      (let* ((task (bndos-task-store-row key))
             (root (plist-get task :worktree))
             (file (expand-file-name "standalone.review.json" (bndos-task--common-dir-sync root))))
        (with-temp-file file
          (insert (json-serialize
                   (list :format "diff-review/1" :root root :base "main"
                         :viewed (make-hash-table :test #'equal) :comments []))))
        (let ((buffer (find-file-noselect file)))
          (with-current-buffer buffer
            (unless (derived-mode-p 'diff-review-mode) (diff-review-mode)))
          buffer))
    (bndos-task-review-open key :select nil)))

(defun bndos-test-review-files (review)
  "REVIEW's files, sorted."
  (with-current-buffer review (sort (mapcar (lambda (f) (plist-get f :path)) diff-review--files) #'string<)))

(defun bndos-test-open-file (review path)
  "Show PATH of REVIEW in its file buffer; return that buffer."
  (with-current-buffer review
    (diff-review--open (or (diff-review--file-index path) (error "%s isn't in the review" path)))))

(defmacro bndos-test-with-review (spec setup &rest body)
  "SPEC is (KEY WT REVIEW): a task \"rv\" from main whose worktree SETUP fills
\(a function of the worktree), opened in diff-review."
  (declare (indent 2))
  `(bndos-test-with-repo repo
       (let* ((task (bndos-test-task repo "rv" "main"))
              (,(nth 0 spec) (car task))
              (,(nth 1 spec) (cdr task)))
         (funcall ,setup ,(nth 1 spec))
         (let ((,(nth 2 spec) (bndos-test-open-review ,(nth 0 spec))))
           (unwind-protect (progn ,@body)
             (when (buffer-live-p ,(nth 2 spec)) (kill-buffer ,(nth 2 spec))))))))

(defun bndos-test-review-anchor (directory path start end)
  (append (list :path path :side "new" :line start
                :blob (bndos-test-git directory "hash-object" "-w" "--" path))
          (and end (/= end start) (list :end-line end))))

(defun bndos-test-add-thread (key body)
  (let ((thread (bndos-task-make-thread :kind "comment" :author "me" :body body)))
    (bndos-task-store-update key (lambda (record) (bndos-task-add-thread record thread)))))

(defun bndos-test-say (body)
  "Answer diff-review's comment prompt with BODY."
  (lambda (&rest _) body))


;;; The review is diff-review's

(ert-deftest bndos-review-opens-the-tasks-review-file-in-diff-review ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n")
        (bndos-test-write wt "new.txt" "untracked\n"))
    (let* ((common (bndos-test-git wt "rev-parse" "--path-format=absolute" "--git-common-dir"))
           (file (expand-file-name "review/rv.json" common))
           (data (plist-get (bndos-task-store-review key "local") :document)))
      (should (file-exists-p file))
      (should (equal (gethash "task" data) key))
      (should (equal (gethash "root" data) (file-name-as-directory wt)))
      (should (equal (gethash "base" data) "main"))
      (with-current-buffer review
        (should (derived-mode-p 'diff-review-mode))
        (should bndos-task-review-mode)
        (should (string-match-p "Task +repo/wt-rv" (buffer-string)))
        (should (string-match-p "Scope +Whole task" (buffer-string))))
      ;; The whole task: committed and untracked alike.
      (should (equal (bndos-test-review-files review) '("new.txt" "src/a.txt"))))))

(ert-deftest bndos-review-scopes-show-their-ranges ()
  (bndos-test-with-review (key wt review)
      (lambda (wt)
        (bndos-test-commit wt "committed" "c.txt" "c\n" "src/a.txt" "one\nTWO\nthree\n")
        (bndos-test-write wt "s.txt" "staged\n")
        (bndos-test-git wt "add" "s.txt")
        (bndos-test-write wt "src/a.txt" "one\nTWO\nTHREE\n")
        (bndos-test-write wt "u.txt" "untracked\n"))
    (cl-flet ((files-in (scope)
                (with-current-buffer review (bndos/task-review-set-scope scope))
                (bndos-test-review-files review)))
      (should (equal (files-in 'full) '("c.txt" "s.txt" "src/a.txt" "u.txt")))
      (should (equal (files-in 'committed) '("c.txt" "src/a.txt")))
      (should (equal (files-in 'uncommitted) '("s.txt" "src/a.txt" "u.txt")))
      (should (equal (files-in 'staged) '("s.txt")))
      ;; A file of a tree under review is shown read-only, from git.
      (with-current-buffer (bndos-test-open-file review "s.txt") (should buffer-read-only))
      (should (equal (files-in 'unstaged) '("src/a.txt" "u.txt")))
      ;; The latest iteration: what changed since the last snapshot only.
      (with-current-buffer review (bndos/task-review-pin-iteration))
      (bndos-test-write wt "c.txt" "c changed\n")
      (should (equal (files-in 'iteration) '("c.txt" "s.txt" "src/a.txt" "u.txt")))
      (with-current-buffer review
        (should (string-match-p "Scope +Latest iteration" (buffer-string)))))))

(ert-deftest bndos-review-comments-on-lines-changes-and-files ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nfour\n"))
    ;; main has one / two / three / four: two became TWO, three went.
    (let ((file (bndos-test-open-file review "src/a.txt")))
      (with-current-buffer file
        (goto-char (diff-review--line-pos 2))
        (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "on the new line")))
          (diff-review-comment))
        (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "about the change")))
          (diff-review-comment-hunk))
        (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "about the file")))
          (diff-review-comment-file)))
      (let* ((threads (plist-get (bndos-task-store-load key) :threads))
             (by (lambda (body) (seq-find (lambda (th) (equal (plist-get th :body) body)) threads))))
        (should (= (length threads) 3))
        ;; Anchors: a line, a change, a file; the lines keep the base's blob.
        (should (equal (bndos-task-get (funcall by "on the new line") :anchor :line) 2))
        (should (equal (bndos-task-get (funcall by "on the new line") :anchor :base-blob)
                       (bndos-test-git wt "rev-parse" "main:src/a.txt")))
        (should (equal (bndos-task-get (funcall by "about the change") :anchor :line) 2))
        (let ((whole (plist-get (funcall by "about the file") :anchor)))
          (should (equal (plist-get whole :path) "src/a.txt"))
          (should-not (plist-get whole :line)))
        (should (seq-every-p (lambda (th) (equal (plist-get th :state) "open")) threads)))
      ;; Drawn: the file's thread above everything, labelled with its state.
      (with-current-buffer file
        (let* ((carriers (seq-filter (lambda (o) (overlay-get o 'diff-review-anchors)) diff-review--overlays))
               (strings (mapcar (lambda (o) (substring-no-properties (or (overlay-get o 'before-string) ""))) carriers)))
          (should (seq-some (lambda (s) (string-match-p " Open .*about the file" s)) strings)))))))

(defmacro bndos-test-with-diff-view (spec &rest body)
  "SPEC is (KEY WT REVIEW FILE): main's src/a.txt is one / two / three, the
task's one / TWO / four, shown in FILE's window."
  (declare (indent 1))
  `(bndos-test-with-review (,(nth 0 spec) ,(nth 1 spec) ,(nth 2 spec))
       (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nfour\n"))
     (let ((,(nth 3 spec) (bndos-test-open-file ,(nth 2 spec) "src/a.txt")))
       (switch-to-buffer ,(nth 3 spec))
       (delete-other-windows)
       ,@body)))

(defun bndos-test-view-lines ()
  "This diff view's lines as (SIDE LINE TEXT)."
  (save-excursion
    (goto-char (point-min))
    (cl-loop until (eobp)
             collect (list (get-text-property (point) 'diff-review-side) (get-text-property (point) 'diff-review-line)
                           (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
             do (forward-line 1))))

(defun bndos-test-view-goto (text)
  (goto-char (point-min))
  (let ((case-fold-search nil))
    (re-search-forward (concat "^" (regexp-quote text) "$")))
  (beginning-of-line))

(ert-deftest bndos-review-diff-view-has-both-sides-as-lines ()
  (bndos-test-with-diff-view (key wt review file)
    (goto-char (diff-review--line-pos 2))
    (with-current-buffer (diff-review-toggle-view)
      (should (derived-mode-p 'diff-review-view-mode))
      (should (eq (window-buffer) (current-buffer)))
      ;; Removed lines are lines, where the file draws them.
      (should (equal (bndos-test-view-lines)
                     '(("new" 1 "one") ("old" 2 "two") ("old" 3 "three") ("new" 2 "TWO") ("new" 3 "four"))))
      (bndos-test-view-goto "two")
      (should (equal (substring-no-properties (get-text-property (point) 'line-prefix)) "-"))
      (bndos-test-view-goto "TWO")
      (should (get-text-property (point) 'diff-review-added)))))

(ert-deftest bndos-review-diff-view-and-file-map-onto-each-other ()
  (bndos-test-with-diff-view (key wt review file)
    ;; The file's line 2, column 1 is TWO's in the view.
    (goto-char (+ (diff-review--line-pos 2) 1))
    (diff-review-toggle-view)
    (should (equal (buffer-substring-no-properties (line-beginning-position) (line-end-position)) "TWO"))
    (should (= (current-column) 1))
    ;; Back from a removed line: the line it's drawn above.
    (bndos-test-view-goto "three")
    (diff-review-toggle-view)
    (should (eq (current-buffer) file))
    (should (= (line-number-at-pos) 2))
    ;; A region goes along, the removed lines above its first line with it.
    (goto-char (diff-review--line-pos 2))
    (push-mark (point) t t)
    (goto-char (save-excursion (goto-char (diff-review--line-pos 3)) (line-end-position)))
    (activate-mark)
    (diff-review-toggle-view)
    (should (use-region-p))
    (should (equal (buffer-substring-no-properties (region-beginning) (region-end)) "two\nthree\nTWO\nfour"))))

(ert-deftest bndos-review-diff-view-comments-are-exact ()
  (bndos-test-with-diff-view (key wt review file)
    (with-current-buffer (diff-review-toggle-view)
      ;; three and TWO: one removed line and one added.
      (bndos-test-view-goto "three")
      (push-mark (point) t t)
      (bndos-test-view-goto "TWO")
      (end-of-line)
      (activate-mark)
      (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "this swap")))
        (diff-review-view-comment))
      ;; Only two, a removed line.
      (bndos-test-view-goto "two")
      (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "why two")))
        (diff-review-view-comment)))
    (let* ((threads (plist-get (bndos-task-store-load key) :threads))
           (by (lambda (body) (seq-find (lambda (th) (equal (plist-get th :body) body)) threads)))
           (quote (lambda (body) (bndos-task-get (bndos-task-thread-with-selection (funcall by body) wt)
                                                  :anchor :selection))))
      (should (equal (bndos-task-get (funcall by "this swap") :anchor :line) 2))
      (should (equal (bndos-task-get (funcall by "this swap") :anchor :removed) '((3 3))))
      (should (equal (funcall quote "this swap") "-three\n+TWO"))
      (should (equal (bndos-task-get (funcall by "why two") :anchor :side) "old"))
      (should (equal (bndos-task-get (funcall by "why two") :anchor :line) 2))
      (should (equal (funcall quote "why two") "-two")))
    ;; Both threads show in both views.
    (let ((ids (mapcar (lambda (th) (plist-get th :id)) (plist-get (bndos-task-store-load key) :threads)))
          (shown (lambda (overlays) (sort (delete-dups (delq nil (mapcar (lambda (o) (and (overlay-buffer o) (gethash "id" (or (overlay-get o 'diff-review-comment) (make-hash-table))))) overlays))) #'string<))))
      (should (equal (funcall shown (with-current-buffer file diff-review--overlays)) (sort (copy-sequence ids) #'string<)))
      (should (equal (funcall shown (with-current-buffer (buffer-local-value 'diff-review--view file) diff-review--view-overlays))
                     (sort (copy-sequence ids) #'string<))))))

(ert-deftest bndos-review-diff-view-comments-on-the-whole-change ()
  (bndos-test-with-diff-view (key wt review file)
    (with-current-buffer (diff-review-toggle-view)
      (bndos-test-view-goto "three")
      (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "the change")))
        (diff-review-view-comment-change)))
    (let ((thread (car (plist-get (bndos-task-store-load key) :threads))))
      (should (equal (bndos-task-get thread :anchor :line) 2))
      (should (equal (bndos-task-get thread :anchor :end-line) 3))
      (should (equal (bndos-task-get (bndos-task-thread-with-selection thread wt) :anchor :selection)
                     "-two\n-three\n+TWO\n+four")))))

(ert-deftest bndos-review-open-threads-keep-the-diff-colours ()
  (let ((diff-review-thread-marker "▎")
        (diff-review-tint-open-thread nil))
    (bndos-test-with-diff-view (key wt review file)
      (goto-char (diff-review--line-pos 2))
      (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "a note")))
        (diff-review-comment-in-view))
      (should (= (buffer-local-value 'left-margin-width file) 1))
      (let ((margin-mark-p (lambda (string)
                           (equal (car-safe (get-text-property 0 'display string)) '(margin left-margin)))))
        (with-current-buffer (buffer-local-value 'diff-review--view file)
          (bndos-test-view-goto "TWO")
          (diff-review--view-track)
          (let ((thread (seq-find (lambda (o) (overlay-get o 'diff-review-comment)) diff-review--view-overlays)))
            (should (overlay-get thread 'diff-review-open))
            (should-not (overlay-get thread 'face)))
          (should (= left-margin-width 1))
          (should (seq-some (lambda (o) (and (overlay-get o 'before-string)
                                             (funcall margin-mark-p (overlay-get o 'before-string))))
                            diff-review--view-overlays)))
        (with-current-buffer file
          (let ((thread (seq-find (lambda (o) (overlay-get o 'diff-review-comment)) diff-review--overlays)))
            (diff-review--redraw-thread thread t)
            (should-not (overlay-get thread 'face)))
          (should (seq-some (lambda (o) (and (overlay-get o 'before-string)
                                             (funcall margin-mark-p (overlay-get o 'before-string))))
                            diff-review--overlays)))))))

(ert-deftest bndos-review-threads-are-walked-and-listed-across-files-and-views ()
  (bndos-test-with-diff-view (key wt review file)
    (bndos-test-write wt "b.txt" "b\n")
    (with-current-buffer review (revert-buffer t t t))
    (let ((say (lambda (body) (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say body)))
                                (diff-review-comment)))))
      (with-current-buffer (bndos-test-open-file review "b.txt")
        (funcall say "on b"))
      (with-current-buffer (bndos-test-open-file review "src/a.txt")
        (goto-char (diff-review--line-pos 2))
        (funcall say "on a")))
    (let ((at (lambda () (with-current-buffer (window-buffer)
                           (list major-mode
                                 (or diff-review--file-path
                                     (buffer-local-value 'diff-review--file-path diff-review--view-file))
                                 (seq-some (lambda (o) (and (overlay-get o 'diff-review-comment)
                                                            (gethash "body" (overlay-get o 'diff-review-comment))))
                                           (overlays-in (line-beginning-position) (1+ (line-end-position)))))))))
      ;; From a's diff view to b's thread, which opens in the view too.
      (with-current-buffer (bndos-test-open-file review "src/a.txt")
        (with-current-buffer (diff-review-toggle-view)
          (goto-char (point-min))
          (diff-review-next-comment)
          (should (equal (funcall at) '(diff-review-view-mode "src/a.txt" "on a")))
          (diff-review-next-comment)))
      (should (equal (funcall at) '(diff-review-view-mode "b.txt" "on b")))
      (with-current-buffer (window-buffer) (diff-review-previous-comment))
      (should (equal (funcall at) '(diff-review-view-mode "src/a.txt" "on a")))
      ;; From the overview, and through the list.
      (with-current-buffer review
        (goto-char (point-min))
        (diff-review-next-comment))
      ;; The tree's first file: directories come first.
      (should (equal (cadr (funcall at)) "src/a.txt"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (seq-find (lambda (c) (string-match-p "on b" c)) (all-completions "" table)))))
        (with-current-buffer review (diff-review-list-comments)))
      (should (equal (funcall at) '(diff-review-view-mode "b.txt" "on b"))))))

(ert-deftest bndos-review-drawn-rows-end-the-line-above ()
  ;; Removed lines and threads hang off the newline above, so the line
  ;; below starts its own row and keeps its number.
  (bndos-test-with-diff-view (key wt review file)
    (goto-char (diff-review--line-pos 2))
    (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "a note")))
      (diff-review-comment))
    (let* ((lifts (seq-filter (lambda (o) (overlay-get o 'diff-review-rows-of)) diff-review--overlays))
           (at (lambda (line) (seq-find (lambda (o) (= (overlay-end o) (diff-review--line-pos line))) lifts))))
      ;; Above line 2: the removed lines two and three.
      (should (string-match-p "\\`\n.*two\n.*three\\'"
                              (substring-no-properties (overlay-get (funcall at 2) 'before-string))))
      (should (= (overlay-start (funcall at 2)) (1- (diff-review--line-pos 2))))
      ;; Under line 2: the thread.
      (should (string-match-p "a note" (overlay-get (funcall at 3) 'before-string)))
      (should-not (seq-some (lambda (o) (let ((b (overlay-get o 'before-string)))
                                          (and b (not (overlay-get o 'diff-review-rows-of))
                                               (string-match-p "\n" b))))
                            diff-review--overlays)))))

(ert-deftest bndos-review-a-file-toggles-to-plain-and-back ()
  (let ((diff-review-thread-marker "▐"))
    (bndos-test-with-diff-view (key wt review file)
      (goto-char (diff-review--line-pos 2))
      (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "a note")))
        (diff-review-comment))
      (should diff-review--overlays)
      (diff-review-toggle-plain)
      (should-not diff-review--overlays)
      (should (= left-margin-width 0))
      ;; Still the plain file after the review redraws.
      (with-current-buffer review (revert-buffer t t t))
      (should-not diff-review--overlays)
      (should diff-review-file-mode)
      (diff-review-toggle-plain)
      (should (seq-some (lambda (o) (overlay-get o 'diff-review-comment)) diff-review--overlays))
      (should (= left-margin-width 1)))))

(ert-deftest bndos-review-markdown-bodies-keep-lists-and-code ()
  (skip-unless (require 'markdown-mode nil t))
  (let ((lines (diff-review--body-lines "Done:\n\n- one thing\n- another thing\n\n```elisp\n(defun f (x)\n  x)\n```\n\nRan `make`." 40)))
    (should (member "- one thing" (mapcar (lambda (l) (replace-regexp-in-string "^[•●◦*] " "- " l)) lines)))
    (should (member "(defun f (x)" lines))
    (should (member "  x)" lines))
    (should-not (seq-some (lambda (l) (string-match-p "```\\|`make`" l)) lines))))

(ert-deftest bndos-review-the-thread-panel-follows-and-replies ()
  (skip-unless (require 'markdown-mode nil t))
  (bndos-test-with-diff-view (key wt review file)
    (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "first")))
      (goto-char (diff-review--line-pos 1)) (diff-review-comment))
    (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "second")))
      (goto-char (diff-review--line-pos 3)) (diff-review-comment))
    (goto-char (diff-review--line-pos 1))
    (diff-review-thread-panel)
    (let ((panel (get-buffer "*review thread*")))
      (unwind-protect
          (progn
            (should (get-buffer-window panel))
            (with-current-buffer panel (should (string-match-p "first" (buffer-string))))
            ;; Inline, threads are one row while the panel shows them.
            (diff-review--track-threads)
            (should-not (seq-some (lambda (o) (overlay-get o 'diff-review-open)) (diff-review--thread-overlays)))
            ;; It follows point.
            (goto-char (diff-review--line-pos 3))
            (diff-review--track-threads)
            (with-current-buffer panel (should (string-match-p "second" (buffer-string))))
            ;; A reply from it lands on its thread and shows.
            (with-current-buffer panel
              (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "a reply")))
                (diff-review-panel-reply))
              (should (string-match-p "a reply" (buffer-string))))
            (let ((thread (seq-find (lambda (th) (equal (plist-get th :body) "second"))
                                    (plist-get (bndos-task-store-load key) :threads))))
              (should (equal (plist-get (car (plist-get thread :replies)) :body) "a reply"))))
        (when (get-buffer-window panel) (delete-window (get-buffer-window panel)))
        (kill-buffer panel)))))

(defmacro bndos-test-with-two-files (spec &rest body)
  "SPEC is (KEY WT REVIEW): a task that changed src/a.txt and added b.txt."
  (declare (indent 1))
  `(bndos-test-with-review (,(nth 0 spec) ,(nth 1 spec) ,(nth 2 spec))
       (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nfour\n" "b.txt" "b\n"))
     (switch-to-buffer ,(nth 2 spec))
     (delete-other-windows)
     ,@body))

(ert-deftest bndos-review-a-file-entered-later-has-its-own-hunks ()
  (bndos-test-with-two-files (key wt review)
    (bndos-test-open-file review "src/a.txt")   ; the review's current file
    (let ((b (find-file-noselect (expand-file-name "b.txt" wt))))
      (with-current-buffer review (diff-review--enter b "b.txt"))
      (with-current-buffer b
        (should (equal (mapcar (lambda (h) (list (plist-get h :line) (plist-get h :count))) diff-review--hunks)
                       '((1 1))))))))

(ert-deftest bndos-review-a-file-visited-any-way-joins-its-review ()
  (bndos-test-with-two-files (key wt review)
    (let ((file (expand-file-name "b.txt" wt)))
      (let ((diff-review-claim-visits nil))
        (find-file file)
        (diff-review--follow)
        (should-not diff-review-file-mode))
      (kill-buffer (current-buffer))
      (let ((diff-review-claim-visits t))
        (find-file file)
        (diff-review--follow)
        (should diff-review-file-mode)
        (should (eq diff-review--review review))
        (should (equal diff-review--file-path "b.txt"))
        (should (diff-review--sidebar-window (selected-window)))))))

(ert-deftest bndos-review-adopt-takes-open-files-over ()
  (bndos-test-with-two-files (key wt review)
    (let ((b (find-file-noselect (expand-file-name "b.txt" wt)))
          (a (find-file-noselect (expand-file-name "src/a.txt" wt))))
      (should-not (buffer-local-value 'diff-review-file-mode b))
      (with-current-buffer review (diff-review-adopt))
      (should (buffer-local-value 'diff-review-file-mode a))
      (should (eq (buffer-local-value 'diff-review--review b) review)))))

(ert-deftest bndos-review-the-tree-comes-back-from-anywhere-in-the-worktree ()
  (bndos-test-with-two-files (key wt review)
    ;; With the review open but its tree off.
    (with-current-buffer review (setq diff-review--sidebar-enabled nil))
    (find-file (expand-file-name "b.txt" wt))
    (diff-review--follow)
    (should-not (diff-review--sidebar-window (selected-window)))
    (bndos/task-review-tree)
    (should diff-review-file-mode)
    (should (diff-review--sidebar-window (selected-window)))
    ;; With no review open: the task's opens unseen.
    (kill-buffer review)
    (let ((file (find-file (expand-file-name "src/a.txt" wt))))
      (should-not diff-review-file-mode)
      (bndos/task-review-tree)
      (bndos-proc-wait (lambda () (buffer-local-value 'diff-review-file-mode file)) 10)
      (should (buffer-local-value 'diff-review-file-mode file))
      (should (eq (window-buffer) file))
      (should (diff-review--sidebar-window (selected-window))))))

(ert-deftest bndos-review-refine-finds-the-changed-words ()
  (pcase-let ((`(,old . ,new) (diff-review--refine "title: Page 3\n" "title: Page three\n")))
    (should (equal (mapcar (lambda (s) (substring "title: Page 3\n" (car s) (cdr s))) old) '("3")))
    (should (equal (mapcar (lambda (s) (substring "title: Page three\n" (car s) (cdr s))) new) '("three")))))

(ert-deftest bndos-review-refined-words-in-both-views ()
  (let ((diff-review-refine t))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\ntwo words\nthree\n"))
      ;; main has one / two / three: line 2 gained a word.
      (let ((file (bndos-test-open-file review "src/a.txt")))
        (with-current-buffer file
          (let ((added (seq-find (lambda (o) (eq (overlay-get o 'face) 'diff-review-refine-added))
                                 diff-review--overlays)))
            (should added)
            (should (string-match-p "words" (buffer-substring (overlay-start added) (overlay-end added))))))
        (switch-to-buffer file)
        (with-current-buffer (with-current-buffer file (diff-review-toggle-view))
          (should (seq-find (lambda (o) (eq (overlay-get o 'face) 'diff-review-refine-added))
                            diff-review--view-overlays)))))
    ;; Off: nothing refined.
    (let ((diff-review-refine nil))
      (bndos-test-with-review (key wt review)
          (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\ntwo words\nthree\n"))
        (with-current-buffer (bndos-test-open-file review "src/a.txt")
          (should-not (seq-find (lambda (o) (eq (overlay-get o 'face) 'diff-review-refine-added))
                                diff-review--overlays)))))))

(defun bndos-test-gh-stub (dir pr threads &optional comments reviews)
  "A gh in DIR answering `pr view' with PR and `api graphql' with THREADS,
or with COMMENTS and REVIEWS when asked for those (all plists)."
  (let ((script (expand-file-name "gh" dir))
        (pr-file (expand-file-name "pr.json" dir))
        (gql-file (expand-file-name "gql.json" dir))
        (conversation-file (expand-file-name "conversation.json" dir)))
    (with-temp-file conversation-file
      (insert (json-serialize
               (list :data (list :repository
                                 (list :pullRequest
                                       (list :comments (list :nodes (vconcat comments))
                                             :reviews (list :nodes (vconcat reviews)))))))))
    (with-temp-file pr-file (insert (json-serialize pr)))
    (with-temp-file gql-file
      (insert (json-serialize
               (list :data (list :repository
                                 (list :pullRequest
                                       (list :reviewThreads
                                             (list :pageInfo (list :hasNextPage :false :endCursor :null)
                                                   :nodes (vconcat threads)))))))))
    (with-temp-file script
      (insert (format "#!/bin/sh\ncase \"$1\" in pr) cat '%s';; api) case \"$*\" in *reviews*) cat '%s';; *) cat '%s';; esac;; esac\n"
                      pr-file conversation-file gql-file)))
    (set-file-modes script #o755)
    script))

(defun bndos-test-gh-thread (id side line commit body &rest keys)
  (list :id id :isResolved (if (plist-get keys :resolved) t :false) :path "src/a.txt" :diffSide side
        :originalLine line :originalStartLine :null
        :comments (list :nodes (vconcat (mapcar (lambda (b)
                                                   (list :url (concat "https://github.com/me/repo/pull/7#" id)
                                                         :body b :createdAt "2026-11-12T10:00:00Z"
                                                         :author (list :login "octo") :originalCommit (list :oid commit)))
                                                 (cons body (plist-get keys :replies)))))))

(defun bndos-test-section-at (regexp)
  "The overview section whose heading matches REGEXP; point there."
  (goto-char (point-min))
  (re-search-forward regexp)
  (magit-current-section))

(ert-deftest bndos-review-the-overview-unfolds-threads-and-diffs ()
  (let ((diff-review-overview-threads 'full)
        (diff-review-overview-diffs t))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n"))
      (let ((th (bndos-task-thread-add-reply
                 (bndos-task-make-thread :kind "comment" :author "me" :body "why upper?"
                                         :anchor (bndos-test-review-anchor wt "src/a.txt" 2 nil))
                 (bndos-task-make-reply :author "agent:x" :kind "agent-response" :status "answered"
                                        :body "For **emphasis**."))))
        (bndos-task-store-update key (lambda (r) (bndos-task-add-thread r th))))
      (with-current-buffer review
        (revert-buffer t t t)
        (switch-to-buffer review)
        ;; An open thread: unfolded, its whole conversation inside.
        (let ((section (bndos-test-section-at "src/a.txt:2  me")))
          (should-not (oref section hidden))
          (let ((body (buffer-substring-no-properties (oref section content) (oref section end))))
            (should (string-match-p "why upper\\?" body))
            (should (string-match-p "For emphasis\\." body))))   ; markdown rendered
        ;; A file: folded, its diff inside with the thread under its line.
        (let ((section (bndos-test-section-at "M a\\.txt")))
          (should (oref section hidden))
          (magit-section-show section)
          (let ((body (buffer-substring-no-properties (oref section content) (oref section end))))
            (should (string-match-p "^ *-two$" body))
            (should (string-match-p "^ *\\+TWO$" body))
            (should (string-match-p "why upper\\?" body)))
          ;; RET on a diff line shows the file at that line.
          (goto-char (oref section content))
          (re-search-forward "^ *\\+TWO$")
          (with-current-buffer (progn (diff-review-open-at-point) (window-buffer))
            (should (string-suffix-p "/src/a.txt" buffer-file-name))
            (should (= (line-number-at-pos) 2))))))))

;; Each thread: (BODY LINE CREATED STATE).
(ert-deftest bndos-review-the-overview-reads-as-a-conversation ()
  (let ((diff-review-overview-threads 'full))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n"))
      (pcase-dolist (`(,body ,line ,created ,state)
                     '(("latest" 1 "2026-11-03T00:00:00+0000" "open")
                       ("earliest" 3 "2026-11-01T00:00:00+0000" "sent")
                       ("middle" 2 "2026-11-02T00:00:00+0000" "resolved")))
        (let ((th (bndos-task-make-thread :kind "comment" :author "me" :body body
                                          :anchor (bndos-test-review-anchor wt "src/a.txt" line nil))))
          (bndos-task-store-update
           key (lambda (r) (bndos-task-add-thread r (plist-put (plist-put th :created created) :state state))))))
      (with-current-buffer review
        (revert-buffer t t t)
        (let ((github (make-hash-table :test #'equal)))
          (puthash "id" "github:1" github) (puthash "path" "src/a.txt" github) (puthash "lines" [2 2] github)
          (puthash "author" "@octo" github) (puthash "at" "2026-11-02T12:00:00Z" github)
          (puthash "body" "from github" github) (puthash "external" "GitHub" github)
          (setq diff-review-external-comments (list github))
          (diff-review--render-all))
        ;; Oldest first, GitHub's among the task's; each with its state.
        (let ((rows (mapcar (lambda (l) (split-string l "  +" t))
                            (seq-filter (lambda (l) (string-match-p "^ +\\(Open\\|Resolved\\|With agent\\) " l))
                                        (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n")))))
          (should (equal (mapcar (lambda (row) (nth 4 row)) rows) '("earliest" "middle" "from github" "latest")))
          (should (equal (mapcar #'car rows) '("With agent" "Resolved" "Open" "Open"))))
        (should (string-match-p "Comments  3 unresolved · 1 resolved" (buffer-string)))
        ;; Resolved folded, the rest open; resolving folds, reopening opens.
        (should (oref (bndos-test-section-at "Resolved .* middle") hidden))
        (let ((section (bndos-test-section-at "Open .* latest")))
          (should-not (oref section hidden))
          (goto-char (oref section start))
          (bndos/task-review-resolve)
          (should (oref (bndos-test-section-at "Resolved .* latest") hidden))
          (goto-char (oref (bndos-test-section-at "Resolved .* latest") start))
          (bndos/task-review-reopen)
          (should-not (oref (bndos-test-section-at "Open .* latest") hidden)))))))

(ert-deftest bndos-review-a-thread-that-fails-to-draw-leaves-the-overview-whole ()
  (let ((diff-review-overview-threads 'full))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n"))
      (dolist (body '("first" "second"))
        (let ((th (bndos-task-make-thread :kind "comment" :author "me" :body body
                                          :anchor (bndos-test-review-anchor wt "src/a.txt" 2 nil))))
          (bndos-task-store-update key (lambda (r) (bndos-task-add-thread r th)))))
      (with-current-buffer review
        (cl-letf (((symbol-function 'diff-review--overview-thread)
                   (lambda (_) (error "Boom"))))
          (revert-buffer t t t))
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (should (string-match-p "can't show this thread: Boom" text))
          ;; Both threads listed, and the sections after them drawn and folded.
          (should (string-match-p "first" text))
          (should (string-match-p "second" text)))
        (should (oref (bndos-test-section-at "^Activity") hidden))))))

(ert-deftest bndos-review-refine-by-words-without-a-process ()
  (let ((show (lambda (o n) (let ((r (diff-review--refine-lcs o n)))
                              (list (mapcar (lambda (s) (substring o (car s) (cdr s))) (car r))
                                    (mapcar (lambda (s) (substring n (car s) (cdr s))) (cdr r)))))))
    (should (equal (funcall show "return render(request)\n" "return redirect(request)\n")
                   '(("render") ("redirect"))))
    (should (equal (funcall show "a = f(x, y)\nb = 2\n" "a = f(x, z)\nb = 2\nc = 3\n")
                   '(("y") ("z" "c = 3\n"))))
    ;; Too long to compare here: smerge's turn.
    (should-not (diff-review--refine-lcs (mapconcat #'identity (make-list 300 "a b") " ")
                                         (mapconcat #'identity (make-list 300 "c d") " ")))))

(ert-deftest bndos-review-line-positions-stay-right-across-edits ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\n")
    (should (= (diff-review--line-pos 3) 9))
    (should (= (diff-review--line-pos 4) 15))   ; counted on from line 3
    (goto-char (point-min))
    (insert "zero\n")                            ; the text changed: counted afresh
    (should (= (diff-review--line-pos 4) 14))
    (should (= (diff-review--line-pos 2) 6))))

(ert-deftest bndos-review-refining-later-changes-waits-for-idle ()
  (let ((diff-review-refine t)
        (diff-review-refine-eager 1))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "ONE\ntwo\nTHREE\n"
                                        "src/b.txt" "x\n"))
      (with-current-buffer (bndos-test-open-file review "src/a.txt")
        (let ((refined (lambda () (seq-count (lambda (o) (eq (overlay-get o 'face) 'diff-review-refine-added))
                                             diff-review--overlays))))
          (when (> (length diff-review--hunks) 1)
            (should diff-review--refine-jobs)
            (let ((before (funcall refined)))
              (while diff-review--refine-jobs (funcall (pop diff-review--refine-jobs)))
              (should (> (funcall refined) before)))))))))

(ert-deftest bndos-review-the-diff-view-is-colored-as-it-shows ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/c.el" "(defun f () 1)\n(defun g () 2)\n"))
    (let ((file (bndos-test-open-file review "src/c.el")))
      (switch-to-buffer file)
      (with-current-buffer (with-current-buffer file (diff-review-toggle-view))
        (diff-review--view-fontify (point-min) (point-max))
        (goto-char (point-min))
        (search-forward "defun")
        (should (memq 'font-lock-keyword-face (ensure-list (get-text-property (match-beginning 0) 'face))))))))

(ert-deftest bndos-review-overview-diffs-are-capped-and-reused ()
  (let ((diff-review-overview-diffs t)
        (diff-review-overview-diff-max-lines 3)
        (drawn 0))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "ONE\nTWO\nTHREE\nfour\nfive\n"))
      (with-current-buffer review
        (switch-to-buffer review)
        (let ((section (bndos-test-section-at "M a\\.txt")))
          (magit-section-show section)
          (should (string-match-p "more lines: RET opens the file"
                                  (buffer-substring-no-properties (oref section content) (oref section end)))))
        ;; Drawn again only when what it shows changed.
        (advice-add 'diff-review--draw-file-diff :before (lambda (&rest _) (cl-incf drawn)) '((name . count)))
        (unwind-protect
            (progn (diff-review--render)
                   (magit-section-show (bndos-test-section-at "M a\\.txt"))
                   (should (= drawn 0)))
          (advice-remove 'diff-review--draw-file-diff 'count))))))

(ert-deftest bndos-review-jumps-land-where-the-thread-hangs ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\nfour\nfive\n"))
    (let ((th (bndos-task-make-thread :kind "comment" :author "me" :body "the range"
                                      :anchor (bndos-test-review-anchor wt "src/a.txt" 1 4))))
      (bndos-task-store-update key (lambda (r) (bndos-task-add-thread r th))))
    (with-current-buffer review (revert-buffer t t t))
    (let ((file (bndos-test-open-file review "src/a.txt")))
      (switch-to-buffer file)
      (with-current-buffer review (diff-review--goto-comment (plist-get (car (plist-get (bndos-task-store-load key) :threads)) :id)))
      (with-current-buffer (window-buffer)
        (should (= (line-number-at-pos) 4))))))

;; Threads on lines 1-4, 2 and 5: each step lands on the next, from the
;; last line of a range as from inside a nested one.
(ert-deftest bndos-review-walking-steps-thread-by-thread ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\nfour\nfive\n"))
    (pcase-dolist (`(,body ,from ,to) '(("outer" 1 4) ("inner" 2 2) ("after" 5 5)))
      (let ((th (bndos-task-make-thread :kind "comment" :author "me" :body body
                                        :anchor (bndos-test-review-anchor wt "src/a.txt" from to))))
        (bndos-task-store-update key (lambda (r) (bndos-task-add-thread r th)))))
    (with-current-buffer review (revert-buffer t t t))
    (let ((file (bndos-test-open-file review "src/a.txt")))
      (switch-to-buffer file)
      (goto-char (point-min))
      (let (lines)
        (dolist (command '(diff-review-next-comment diff-review-next-comment diff-review-previous-comment
                           diff-review-previous-comment diff-review-next-comment))
          (with-current-buffer (window-buffer) (funcall command))
          (push (with-current-buffer (window-buffer) (line-number-at-pos)) lines))
        (should (equal (nreverse lines) '(2 5 2 4 2)))))))

(ert-deftest bndos-review-marking-a-thread-shows-in-the-overview-diff ()
  (let ((diff-review-overview-diffs t))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n"))
      (let ((th (bndos-task-make-thread :kind "comment" :author "me" :body "louder"
                                        :anchor (bndos-test-review-anchor wt "src/a.txt" 2 2))))
        (bndos-task-store-update key (lambda (r) (bndos-task-add-thread r th)))
        (with-current-buffer review
          (switch-to-buffer review)
          (revert-buffer t t t)
          (magit-section-show (bndos-test-section-at "M a\\.txt"))
          (setq bndos-task-review--marked (list (plist-get th :id)))
          (diff-review--render)
          (let ((section (bndos-test-section-at "M a\\.txt")))
            (magit-section-show section)
            (should (string-match-p "\\[marked\\]"
                                    (buffer-substring-no-properties (oref section content) (oref section end))))))))))

(ert-deftest bndos-review-threads-unfold-in-the-overview-diff ()
  (skip-unless (require 'markdown-mode nil t))
  (let ((diff-review-overview-diffs t))
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n"))
      (let ((th (bndos-task-make-thread :kind "comment" :author "me" :body "louder, it should shout"
                                        :anchor (bndos-test-review-anchor wt "src/a.txt" 2 2))))
        (bndos-task-store-update key (lambda (r) (bndos-task-add-thread r th))))
      (with-current-buffer review
        (switch-to-buffer review)
        (revert-buffer t t t)
        (let ((section (bndos-test-section-at "M a\\.txt")))
          (magit-section-show section)
          (goto-char (oref section content))
          (re-search-forward "louder")
          (let ((end (marker-position (oref section end)))
                (text (lambda () (buffer-substring-no-properties (oref section content) (oref section end)))))
            (should (eq (key-binding (kbd "TAB")) #'diff-review-toggle-inline-thread))
            (should-not (string-match-p "│ louder" (funcall text)))
            (diff-review-toggle-inline-thread)
            (should (string-match-p "│ louder, it should shout" (funcall text)))
            (should (> (oref section end) end))   ; the file's section grows with it
            (should (eq (magit-current-section) section))
            (diff-review--render)                 ; and it stays open
            (setq section (bndos-test-section-at "M a\\.txt"))
            (magit-section-show section)
            (should (string-match-p "│ louder" (funcall text)))
            (goto-char (oref section content))
            (re-search-forward "louder")
            (diff-review-toggle-inline-thread)
            (should-not (string-match-p "│ louder" (funcall text)))
            (should (= (oref section end) end))))))))

(ert-deftest bndos-review-overview-warms-the-files-modes ()
  (let ((diff-review--warmed nil) started)
    (bndos-test-with-review (key wt review)
        (lambda (wt) (bndos-test-commit wt "change" "src/a.el" "(one)\n"))
      (with-current-buffer review
        (cl-letf (((symbol-function 'diff-review--fontify) (lambda (_lines mode) (push mode started))))
          (diff-review--warm-modes review)
          (diff-review--warm-modes review))
        (should (equal started '(emacs-lisp-mode)))))))

(ert-deftest bndos-review-message-cards-show-the-agents-status ()
  (skip-unless (require 'markdown-mode nil t))
  (bndos-test-with-diff-view (key wt review file)
    (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "why?")))
      (goto-char (diff-review--line-pos 2)) (diff-review-comment))
    (bndos-task-store-update
     key (lambda (r) (bndos-task-update-thread
                      r (plist-get (car (plist-get r :threads)) :id)
                      (lambda (th) (bndos-task-thread-add-reply
                                    th (bndos-task-make-reply :author "agent:x" :kind "agent-response"
                                                              :status "addressed" :body "fixed"
                                                              :files '("src/a.txt")))))))
    (with-current-buffer review (revert-buffer t t t))
    (with-current-buffer file
      (goto-char (diff-review--line-pos 2))
      (diff-review-thread-panel))
    (let ((panel (get-buffer "*review thread*")))
      (unwind-protect
          (with-current-buffer panel
            (let ((text (buffer-substring-no-properties (point-min) (point-max))))
              (should (string-match-p "◆ agent:x +addressed" text))   ; the status as a chip in its header
              (should (string-match-p "│ files: src/a.txt" text))))
        (when (get-buffer-window panel) (delete-window (get-buffer-window panel)))
        (kill-buffer panel)))))

(defvar bndos-test-fence-hook-ran nil)
(define-minor-mode bndos-test-fence-minor-mode "Fixture minor mode." :global t)
(define-derived-mode bndos-test-fence-lang-mode prog-mode "Fence")
(add-hook 'bndos-test-fence-lang-mode-hook (lambda () (setq bndos-test-fence-hook-ran t)))

(ert-deftest bndos-review-a-comments-code-fence-only-picks-major-modes-without-hooks ()
  (skip-unless (require 'markdown-mode nil t))
  (unwind-protect
      (progn
        ;; A fence naming a minor mode (as ```server would name server-mode).
        (diff-review--markdown "```bndos-test-fence-minor\nanything\n```")
        (should-not bndos-test-fence-minor-mode)
        ;; A major mode fontifies, without running its hooks.
        (setq bndos-test-fence-hook-ran nil)
        (diff-review--markdown "```bndos-test-fence-lang\nx\n```")
        (should-not bndos-test-fence-hook-ran)
        ;; Code in a known language is still highlighted.
        (let ((text (diff-review--markdown "```elisp\n(defun f () 1)\n```")))
          (should (string-match "defun" text))
          (should (memq 'font-lock-keyword-face
                        (ensure-list (get-text-property (match-beginning 0) 'face text))))))
    (bndos-test-fence-minor-mode -1)
    (dolist (b (buffer-list))
      (when (string-prefix-p " *markdown-code-fontification:bndos-test" (buffer-name b)) (kill-buffer b)))))

(ert-deftest bndos-review-commenting-in-a-file-goes-to-the-diff-view ()
  (bndos-test-with-diff-view (key wt review file)
    ;; Line 2 selected in the file: its removed lines come along.
    (goto-char (diff-review--line-pos 2))
    (push-mark (point) t t)
    (end-of-line)
    (activate-mark)
    (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "from the file")))
      (diff-review-comment-in-view))
    (should (eq (buffer-local-value 'major-mode (window-buffer)) 'diff-review-view-mode))
    (let ((thread (car (plist-get (bndos-task-store-load key) :threads))))
      (should (equal (bndos-task-get thread :anchor :removed) '((2 3))))
      (should (equal (bndos-task-get (bndos-task-thread-with-selection thread wt) :anchor :selection)
                     "-two\n-three\n+TWO")))))

(ert-deftest bndos-review-diff-view-follows-the-file-and-is-remembered ()
  (bndos-test-with-diff-view (key wt review file)
    (with-current-buffer (diff-review-toggle-view)
      (bndos-test-view-goto "four")
      ;; The file changes; the view is redrawn and stays on the same line
      ;; of the file, as a reverted buffer does.
      (bndos-test-write wt "src/a.txt" "zero\none\nTWO\nfour\n")
      (with-current-buffer file (revert-buffer t t t))
      (with-current-buffer review (revert-buffer t t t))
      (should (equal (seq-take (diff-review--view-at (point)) 2) '("new" 3)))
      (should (equal (cadr (assoc "zero" (mapcar (lambda (l) (list (nth 2 l) (nth 1 l))) (bndos-test-view-lines))))
                     1)))
    ;; The view was used last: the next file opens in it.
    (bndos-test-write wt "b.txt" "b\n")
    (with-current-buffer review (revert-buffer t t t))
    (bndos-test-open-file review "b.txt")
    (should (eq (buffer-local-value 'major-mode (window-buffer (selected-window))) 'diff-review-view-mode))))

(ert-deftest bndos-review-thread-states-follow-both-sides ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n"))
    (let ((file (bndos-test-open-file review "src/a.txt")))
      (with-current-buffer file
        (goto-char (diff-review--line-pos 2))
        (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "check this")))
          (diff-review-comment))
        (goto-char (diff-review--line-pos 2))
        ;; Our resolve sets diff-review's mark; its toggle reopens ours.
        (bndos/task-review-resolve)
        (should (equal (plist-get (car (plist-get (bndos-task-store-load key) :threads)) :state) "resolved"))
        (should (gethash "resolved" (aref (bndos-task-review--in-review diff-review--comments) 0)))
        (goto-char (diff-review--line-pos 2))
        (diff-review-toggle-resolved)
        (should (equal (plist-get (car (plist-get (bndos-task-store-load key) :threads)) :state) "open")))
      ;; Open again in the overview.
      (with-current-buffer review
        (should (string-match-p "^ + Open +src/a\\.txt:2 " (buffer-string)))))))

(ert-deftest bndos-review-threads-round-trip-through-comments ()
  (let* ((thread (list :id "c-1" :kind "finding" :author "ai:codex" :created "2026-01-01T00:00:00+0000"
                       :state "addressed" :body "Off by one" :title "Off by one"
                       :anchor (list :path "a.el" :side "old" :line 4 :end-line 6 :blob "abc" :hunk "@@ -4 +4 @@")
                       :suggestion (list :old "x" :new "y")
                       :replies (list (list :id "m-1" :author "agent:stub" :created "2026-01-02T00:00:00+0000"
                                            :body "done" :kind "reply" :status "addressed" :files '("a.el") :tests '("t")))))
         (comment (bndos-task-thread-to-comment thread))
         (back (bndos-task-thread-from-comment comment)))
    ;; diff-review's own fields.
    (should (equal (gethash "lines" comment) [4 6]))
    (should (equal (gethash "side" comment) "old"))
    (should-not (gethash "resolved" comment))
    ;; Ours survive the trip.
    (dolist (key '(:id :kind :author :created :state :body :title :suggestion))
      (should (equal (plist-get back key) (plist-get thread key))))
    (should (equal (bndos-task-get back :anchor :end-line) 6))
    (should (equal (bndos-task-get back :anchor :hunk) "@@ -4 +4 @@"))
    (should (equal (plist-get (car (plist-get back :replies)) :files) '("a.el")))
    ;; A comment made in diff-review alone reads as an open comment; its resolved mark is a state.
    (let ((plain (make-hash-table :test #'equal)))
      (puthash "id" "x1" plain) (puthash "path" "a.el" plain) (puthash "lines" [2 2] plain)
      (puthash "author" "me" plain) (puthash "body" "hm" plain) (puthash "replies" [] plain)
      (should (equal (plist-get (bndos-task-thread-from-comment plain) :state) "open"))
      (should (equal (plist-get (bndos-task-thread-from-comment plain) :kind) "comment"))
      (puthash "resolved" t plain)
      (should (equal (plist-get (bndos-task-thread-from-comment plain) :state) "resolved")))))

(ert-deftest bndos-review-selections-take-the-removed-lines-of-their-lines ()
  (let ((old '("one" "two" "three" "four")) (new '("one" "four")))
    ;; Two removed after line 1, nothing added.
    (should (equal (bndos-task-selection-diff new old '((2 2 1 0)) 1 2) " one\n-two\n-three\n four"))
    ;; Removed lines belong to the line they're drawn above, all of them.
    (should (equal (bndos-task-selection-diff new old '((2 2 1 0)) 2 2) "-two\n-three\n four"))
    (should (equal (bndos-task-selection-diff new old '((2 2 1 0)) 1 1) " one"))
    ;; A deletion at the end of the file belongs to the last line.
    (should (equal (bndos-task-selection-diff '("one") '("one" "two") '((2 1 1 0)) 1 1) " one\n-two"))
    ;; A change: removed, then added in their place.
    (should (equal (bndos-task-selection-diff '("one" "TWO" "four") old '((2 2 2 1)) 1 3)
                   " one\n-two\n-three\n+TWO\n four"))))

(ert-deftest bndos-review-a-deletion-is-commented-on-the-line-below-it ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nthree\n"))
    ;; main has one / two / three: two went, drawn above three.
    (with-current-buffer (bndos-test-open-file review "src/a.txt")
      (goto-char (diff-review--line-pos 2))
      (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "why")))
        (diff-review-comment))
      ;; The change is at the line its removed lines are drawn above.
      (goto-char (diff-review--line-pos 2))
      (cl-letf (((symbol-function 'read-string-from-buffer) (bndos-test-say "the change")))
        (diff-review-comment-hunk)))
    (let* ((threads (plist-get (bndos-task-store-load key) :threads))
           (quote (lambda (body) (bndos-task-get (bndos-task-thread-with-selection
                                                   (seq-find (lambda (th) (equal (plist-get th :body) body)) threads)
                                                   wt)
                                                  :anchor :selection))))
      (should (equal (funcall quote "why") "-two\n three"))
      ;; The change itself: the line its removed lines are drawn above.
      (should (equal (bndos-task-get (seq-find (lambda (th) (equal (plist-get th :body) "the change")) threads)
                                     :anchor :line)
                     2))
      (should (equal (funcall quote "the change") "-two\n three")))))

(ert-deftest bndos-review-a-region-over-the-whole-file-can-be-a-file-comment ()
  (bndos-test-with-review (key wt review)
      (lambda (wt) (bndos-test-commit wt "change" "src/a.txt" "one\nTWO\nthree\n"))
    (with-current-buffer (bndos-test-open-file review "src/a.txt")
      (push-mark (point-min) t t)
      (goto-char (point-max))
      (activate-mark)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'read-string-from-buffer) (bndos-test-say "all of it")))
        (diff-review-comment)))
    (let ((anchor (plist-get (car (plist-get (bndos-task-store-load key) :threads)) :anchor)))
      (should (equal (plist-get anchor :path) "src/a.txt"))
      (should-not (plist-get anchor :line)))))

(ert-deftest bndos-review-multiple-reviews-are-isolated ()
  (progn
    (bndos-test-with-repo repo
      (let* ((a (bndos-test-task repo "alpha" "main"))
             (b (bndos-test-task repo "beta" "main")))
        (bndos-test-commit (cdr a) "a" "a.txt" "a\n")
        (bndos-test-commit (cdr b) "b" "b.txt" "b\n")
        (let ((ra (bndos-test-open-review (car a)))
              (rb (bndos-test-open-review (car b))))
          (unwind-protect
              (progn
                (should-not (eq ra rb))
                (should (equal (bndos-test-review-files ra) '("a.txt")))
                (should (equal (bndos-test-review-files rb) '("b.txt")))
                (bndos-test-add-thread (car a) "only alpha")
                (should (= 1 (length (plist-get (bndos-task-store-load (car a)) :threads))))
                (should-not (plist-get (bndos-task-store-load (car b)) :threads))
                (should-not (equal (bndos-task-review-file (bndos-task-store-load (car a)))
                                   (bndos-task-review-file (bndos-task-store-load (car b))))))
            (kill-buffer ra)
            (kill-buffer rb)))))))

;;; Responses

(ert-deftest bndos-pr-review-tree-lists-the-pr-files-and-follows ()
  (require 'pr-review)
  (require 'pr-review-tree)
  (require 'magit-diff)
  (let ((buffer (get-buffer-create "*pr-review test*")))
    (unwind-protect
        (progn
          (switch-to-buffer buffer)
          (delete-other-windows)
          (let ((inhibit-read-only t))
            (pr-review-mode)
            (setq-local pr-review--pr-path '("me" "repo" 7)
                        pr-review--pr-info '((files (nodes . [((path . "src/a.el") (additions . 3) (deletions . 1))
                                                              ((path . "src/b.el") (additions . 5) (deletions . 0))]))))
            (magit-insert-section (pr-review-root)
              (dolist (file '("src/a.el" "src/b.el"))
                (magit-insert-section (file file)
                  (magit-insert-heading (concat file "\n"))
                  (insert "diff lines\n" "more lines\n")))))
          (goto-char (point-min))
          (pr-review-tree-toggle)
          (should (diff-review-host-sidebar-visible-p buffer))
          (let* ((sidebar (buffer-local-value 'diff-review--sidebar buffer))
                 (tree (get-buffer-window sidebar)))
            (with-current-buffer sidebar
              (should (derived-mode-p 'diff-review-sidebar-mode))
              (should (string-match-p "\\`src/.*\n.*a\\.el +\\+3 [−-]1\n.*b\\.el +\\+5 [−-]0"
                                      (buffer-substring-no-properties (point-min) (point-max))))
              (should (string-match-p "me/repo #7  0/2 viewed" (diff-review-sidebar--header))))
            ;; Choosing b.el in the tree goes to its section in the review.
            (with-selected-window tree
              (goto-char (point-min))
              (re-search-forward "b\\.el")
              (diff-review-open-at-point))
            (should (eq (window-buffer) buffer))
            (should (equal (pr-review-tree--file-at-point) "src/b.el"))
            ;; Viewed marks are kept for the session, not written anywhere.
            (with-selected-window tree (diff-review-toggle-viewed))
            (with-current-buffer sidebar
              (should (string-match-p "1/2 viewed" (diff-review-sidebar--header))))
            ;; Moving in the review marks the file there.
            (goto-char (point-min)) (forward-line 1)
            (diff-review--host-track)
            (should (equal (plist-get (diff-review--file) :path) "src/a.el"))
            (with-current-buffer sidebar
              (should (equal (plist-get (diff-review--file (get-text-property (point) 'diff-review-index)) :path)
                             "src/a.el"))))
          (pr-review-tree-toggle)
          (should-not (diff-review-host-sidebar-visible-p buffer)))
      (kill-buffer buffer))))

(ert-deftest bndos-review-empty-draft-is-empty-not-its-context ()
  (let ((draft (bndos-task-draft "comment" "the line commented on" #'ignore)))
    (unwind-protect
        (with-current-buffer draft
          (should (equal (bndos-task-draft--text) ""))
          (should-error (bndos-task-draft-submit) :type 'user-error)
          (goto-char (point-max))
          (insert "a real comment")
          (should (equal (bndos-task-draft--text) "a real comment")))
      (kill-buffer draft))))

(defun bndos-test-note (id at body)
  (let ((c (make-hash-table :test #'equal)))
    (puthash "id" id c) (puthash "author" "@octo" c) (puthash "at" at c) (puthash "body" body c)
    (puthash "external" "GitHub" c) (puthash "note" t c) (puthash "where" "conversation" c)
    c))

(ert-deftest bndos-review-a-redraw-keeps-point ()
  (bndos-test-with-two-files (key wt review)
    (with-current-buffer review
      (setq diff-review-external-comments
            (list (bndos-test-note "n1" "2026-11-12T10:00:00Z" "First note.")
                  (bndos-test-note "n2" "2026-11-12T11:00:00Z" "Second note.")))
      (diff-review--render-all)
      (goto-char (point-min))
      (re-search-forward "Second note\\.")
      (let ((column (current-column)))
        ;; Drawn again as it is: the same place.
        (diff-review--render-all)
        (should (looking-back "Second note\\." (line-beginning-position)))
        ;; A note drawn above it: still on it, though it moved down.
        (let ((line (line-number-at-pos)))
          (setq diff-review-external-comments
                (cons (bndos-test-note "n0" "2026-11-12T09:00:00Z" "An earlier note,\non two lines.")
                      diff-review-external-comments))
          (diff-review--render-all)
          (should (> (line-number-at-pos) line))
          (should (= (current-column) column))
          (should (looking-back "Second note\\." (line-beginning-position)))))
      ;; Another file current: the overview goes to it.
      (setq diff-review--index 1)
      (diff-review--render-all)
      (should (eql (get-text-property (point) 'diff-review-index) 1)))))

(provide 'bndos-review-tests)
;;; bndos-review-tests.el ends here
