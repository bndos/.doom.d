;;; bndos/ein/config.el -*- lexical-binding: t; -*-

(defvar bndos-ein-managed-url nil
  "URL of the Jupyter server started by `bndos/ein-start-jupyter'.")

(defvar bndos-ein-managed-token nil
  "Auth token of the server at `bndos-ein-managed-url'.")

(defvar bndos-ein-lsp-temp-dir (file-name-concat temporary-file-directory "ein-lsp/")
  "Where Python cell buffers get backing files so language servers can attach.")

(map! :leader
      :prefix ("j" . "jupyter")
      "r" #'bndos/ein-start-jupyter
      "R" #'bndos/ein-restart-jupyter
      "s" #'bndos/ein-stop-jupyter
      "o" #'bndos/ein-open-server)

(setq ein:jupyter-server-use-subcommand "notebook"
      ein:jupyter-server-args '("--no-browser" "--ip=127.0.0.1")
      ein:notebooklist-login-timeout 20000
      ein:output-area-inlined-images t
      ein:output-area-inlined-image-use-file-cache t
      ein:worksheet-warn-obsolesced-keybinding nil)

(after! ein-jupyter
  (setq ein:jupyter-server-command (or (executable-find "jupyter") "jupyter")))

;; Some EIN files are compiled without the `ein:log' macro expanded, so they call
;; it as a function.
(after! ein-log
  (when (macrop 'ein:log)
    (fset 'ein:log (lambda (level string &rest args)
                     (ein:log-wrapper level (lambda () (apply #'format string args)))))))

;; Authenticate to the managed server with a header; the /login POST flow
;; breaks with Jupyter Server 7.
(after! ein-query
  (advice-add #'ein:query-prepare-header :around #'bndos-ein-add-auth-header-a))

(after! ein-cell
  ;; The code input overlay must leave foreground and font attributes to font-lock.
  (custom-set-faces!
    '(ein:basecell-input-prompt-face :inherit font-lock-keyword-face :weight bold)
    '(ein:basecell-input-area-face :inherit default :extend t)
    '(ein:codecell-input-area-face :inherit nil :background unspecified :extend t)))

(after! ein-notebook
  (add-hook 'ein:notebook-mode-hook #'bndos-ein-notebook-evil-h)
  (add-hook 'python-mode-hook #'bndos-ein-python-cell-setup-h)
  (advice-add #'kill-buffer--possibly-save :before-until #'bndos-ein-kill-cell-without-saving-a)

  (add-hook 'ein:notebook-mode-hook #'bndos-ein-markdown-setup-h)
  (map! :map ein:notebook-mode-map
        "M-RET"      #'bndos/ein-run-cell-and-next
        :nvi "M-RET" #'bndos/ein-run-cell-and-next
        :n "RET"        #'ein:worksheet-goto-next-input
        :n "SPC"        #'ein:worksheet-execute-cell-and-goto-next
        :n "S-<return>" #'ein:worksheet-execute-cell-and-goto-next
        :n "]c"         #'ein:worksheet-goto-next-input
        :n "[c"         #'ein:worksheet-goto-prev-input))
