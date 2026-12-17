;;; bndos/markdown/config.el -*- lexical-binding: t; -*-

;; Keep Doom's Markdown package for its browser preview and for consumers
;; such as diff-review.  Remap its file associations, including README.md.
(setf (alist-get 'markdown-mode major-mode-remap-alist) #'bndos-markdown-mode
      (alist-get 'gfm-mode major-mode-remap-alist) #'bndos-markdown-mode)

(use-package! markdown-ts-appear
  :hook ((markdown-ts-mode . markdown-ts-appear-mode)
         (markdown-ts-mode . bndos-markdown-enable-image-fontification-h))
  :init
  (setq markdown-ts-inline-images t
        markdown-ts-appear-enable-math-preview t))

(map! :after markdown-ts-mode
      :map markdown-ts-mode-map
      :localleader
      "p" #'markdown-preview)

;; The same native heading faces are used in files and projected cells.
(custom-set-faces!
  '(markdown-ts-heading-1 :height 1.45)
  '(markdown-ts-heading-2 :height 1.25)
  '(markdown-ts-heading-3 :height 1.12))

(defvar treesit-auto-install-grammar)

;; Fenced languages may have their own Tree-sitter major modes.  Fontification
;; runs during redisplay, where a missing optional grammar must not prompt.
(defadvice! bndos-markdown-fontify-with-installed-parsers-a (fn &rest args)
  :around '(markdown-ts--harvest-mode-treesit-configuration
            markdown-ts--fontify-non-ts-collect-faces)
  (let ((treesit-auto-install-grammar 'never))
    (apply fn args)))
