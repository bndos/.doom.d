;;; load-path.el --- Batch load-path for the tasks tests -*- lexical-binding: t; -*-
;; Puts Doom's built packages and this config's vendored libraries on the
;; load-path so the libraries can be compiled and tested with `emacs -Q --batch'.
(let* ((here (file-name-directory (or load-file-name buffer-file-name)))
       (doomdir (expand-file-name "../../" here))
       (build (expand-file-name
               (or (getenv "BNDOS_TEST_BUILD_DIR")
                   (expand-file-name (format "build-%s" emacs-version)
                                     (or (getenv "BNDOS_TEST_BUILD_ROOT")
                                         "~/.config/emacs/.local/straight"))))))
  (dolist (dir (directory-files build t "\\`[^.]"))
    (when (file-directory-p dir) (add-to-list 'load-path dir)))
  (dolist (dir '("modules/bndos/git/lisp" "modules/bndos/git/lisp/diff-review"
                 "modules/bndos/tasks/lisp"))
    (add-to-list 'load-path (expand-file-name dir doomdir))))
(dolist (var '("BNDOS_TEST_AGENT_UI_DIR" "BNDOS_TEST_VUI_DIR"))
  (when-let* ((dir (getenv var)))
    (add-to-list 'load-path dir)))
(setq byte-compile-warnings '(not obsolete docstrings))
(setq native-comp-enable-subr-trampolines nil)
