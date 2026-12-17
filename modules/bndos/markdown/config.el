;;; bndos/markdown/config.el -*- lexical-binding: t; -*-

;; Keep Doom's Markdown package for its browser preview and for consumers
;; such as diff-review.  Remap its file associations, including README.md.
(setf (alist-get 'markdown-mode major-mode-remap-alist) #'bndos-markdown-mode
      (alist-get 'gfm-mode major-mode-remap-alist) #'bndos-markdown-mode)

(use-package! markdown-ts-appear
  :hook (markdown-ts-mode . markdown-ts-appear-mode)
  :init
  (setq markdown-ts-inline-images t
        markdown-ts-appear-enable-math-preview t))

(map! :after markdown-ts-mode
      :map markdown-ts-mode-map
      :localleader
      "p" #'markdown-preview)

(defvar treesit-auto-install-grammar)

;; Fenced languages may have their own Tree-sitter major modes.  Fontification
;; runs during redisplay, where a missing optional grammar must not prompt.
(defadvice! bndos-markdown-fontify-with-installed-parsers-a (fn &rest args)
  :around '(markdown-ts--harvest-mode-treesit-configuration
            markdown-ts--fontify-non-ts-collect-faces)
  (let ((treesit-auto-install-grammar 'never))
    (apply fn args)))

;; Rebuilding the entire Markdown heading index after each edit stalls
;; redisplay in large files.  Keep the project breadcrumb and build the
;; heading index on demand through Imenu.
(defadvice! bndos-markdown-skip-breadcrumb-heading-index-a (fn &rest args)
  :around #'breadcrumb--ipath-alist
  (unless (derived-mode-p 'markdown-ts-mode)
    (apply fn args)))

;; Keep the Tree-sitter mode for Markdown files with long generated lines.
(setq-hook! 'markdown-ts-mode-hook so-long-target-modes nil)
(add-hook 'markdown-ts-mode-hook #'bndos-markdown-enable-image-fontification-h)
