;;; bndos-core-tests.el --- Process and Git snapshot tests -*- lexical-binding: t; -*-

(require 'test-helper)


;;; bndos-proc

(ert-deftest bndos-proc-captures-exit-stdout-stderr ()
  (let ((r (bndos-test-await (lambda (cb) (bndos-proc-run "sh" '("-c" "echo out; echo err >&2; exit 3")
                                                          :directory temporary-file-directory :callback cb)))))
    (should (equal (plist-get r :exit) 3))
    (should (equal (plist-get r :stdout) "out\n"))
    (should (equal (string-trim (plist-get r :stderr)) "err"))
    (should-not (bndos-proc-ok-p r))
    (should (string-match-p "exited 3: err" (bndos-proc-error-message r)))))

(ert-deftest bndos-proc-passes-argv-without-a-shell ()
  (let ((r (bndos-test-await (lambda (cb) (bndos-proc-run "printf" '("%s|" "a b" "$(rm -rf /)" ";x")
                                                          :directory temporary-file-directory :callback cb)))))
    (should (equal (plist-get r :stdout) "a b|$(rm -rf /)|;x|"))))

(ert-deftest bndos-proc-reports-missing-program-and-directory ()
  (let ((r (bndos-test-await (lambda (cb) (bndos-proc-run "bndos-no-such-program" nil
                                                          :directory temporary-file-directory :callback cb)))))
    (should (plist-get r :error))
    (should-not (plist-get r :exit)))
  (let ((r (bndos-test-await (lambda (cb) (bndos-proc-run "true" nil :directory "/nonexistent/x/" :callback cb)))))
    (should (string-match-p "No such directory" (plist-get r :error)))))

(ert-deftest bndos-proc-cancel-reports-cancelled ()
  (let* ((result nil)
         (proc (bndos-proc-run "sleep" '("30") :directory temporary-file-directory
                               :callback (lambda (r) (setq result r)))))
    (bndos-proc-cancel proc)
    (bndos-proc-wait (lambda () result) 5)
    (should (plist-get result :cancelled))
    (should (equal (bndos-proc-error-message result) "cancelled"))))

(ert-deftest bndos-proc-stdin ()
  (let ((r (bndos-test-await (lambda (cb) (bndos-proc-run "cat" nil :stdin "piped" :directory temporary-file-directory
                                                          :callback cb)))))
    (should (equal (plist-get r :stdout) "piped"))))


(ert-deftest bndos-proc-chained-fast-processes-are-reliable ()
  "Regression: a child can exit before EOF is sent, inside another's callback."
  (let ((bad 0))
    (dotimes (_ 100)
      (let ((r (bndos-test-await
                (lambda (cb)
                  (bndos-proc-run "true" nil :directory temporary-file-directory
                                  :callback (lambda (_)
                                              (bndos-proc-run "echo" '("ok") :directory temporary-file-directory
                                                              :callback cb)))))))
        (unless (equal (plist-get r :stdout) "ok\n") (cl-incf bad))))
    (should (= bad 0))))


(defun bndos-test-diff-paths (directory base head)
  (sort (split-string (bndos-test-git directory "diff" "--name-only" base head) "\n" t)
        #'string<))

(ert-deftest bndos-git-snapshot-sees-everything-and-touches-nothing ()
  (bndos-test-with-repo repo
    (let ((wt (bndos-test-worktree repo "t" "main")))
      (bndos-test-commit wt "committed" "committed.txt" "c\n")
      (bndos-test-git wt "mv" "README" "README.md")
      (bndos-test-git wt "commit" "-q" "-m" "rename")
      (bndos-test-write wt "staged.txt" "s\n")
      (bndos-test-git wt "add" "staged.txt")
      (bndos-test-write wt "src/a.txt" "one\nTWO\nthree\n")
      (bndos-test-write wt "untracked.txt" "u\n")
      (with-temp-file (expand-file-name "blob.bin" wt) (set-buffer-multibyte nil) (insert "\0\1\2\377"))
      (let* ((index (bndos-test-git wt "rev-parse" "--path-format=absolute" "--git-path" "index"))
             ;; `git status' itself refreshes the index; read it after.
             (status-before (bndos-test-git wt "status" "--porcelain"))
             (index-before (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally index) (buffer-string)))
             (snap (bndos-test-await (lambda (cb) (bndos-task-git-snapshot wt cb))))
             (mb (bndos-test-git wt "merge-base" "main" "HEAD")))
        (should (equal index-before (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally index)
                                                      (buffer-string))))
        (should (equal status-before (bndos-test-git wt "status" "--porcelain")))
        (should (equal (bndos-test-diff-paths wt mb (plist-get snap :tree))
                       '("README.md" "blob.bin" "committed.txt" "src/a.txt" "staged.txt" "untracked.txt")))
        (should (equal (bndos-test-diff-paths wt mb (plist-get snap :head)) '("README.md" "committed.txt")))
        (should (equal (bndos-test-diff-paths wt (plist-get snap :head) (plist-get snap :tree))
                       '("blob.bin" "src/a.txt" "staged.txt" "untracked.txt")))
        (should (equal (bndos-test-diff-paths wt (plist-get snap :head) (plist-get snap :index-tree))
                       '("staged.txt")))
        (should (equal (bndos-test-diff-paths wt (plist-get snap :index-tree) (plist-get snap :tree))
                       '("blob.bin" "src/a.txt" "untracked.txt")))
        ;; The synchronous snapshot diff-review scans with: the same trees, and it touches nothing either.
        (let ((sync (bndos-task-git-snapshot-sync wt)))
          (should (equal (plist-get sync :tree) (plist-get snap :tree)))
          (should (equal (plist-get sync :index-tree) (plist-get snap :index-tree)))
          (should (equal (plist-get sync :head) (plist-get snap :head))))
        (should (equal index-before (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally index)
                                                      (buffer-string))))
        (should (equal status-before (bndos-test-git wt "status" "--porcelain")))))))

(provide 'bndos-core-tests)
;;; bndos-core-tests.el ends here
