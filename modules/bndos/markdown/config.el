;;; bndos/markdown/config.el -*- lexical-binding: t; -*-

;; Rendering is overlay-only; buffer text is never modified.

(defvar bndos-markdown-latex-scale 1.35
  "Scale factor for SVG formula previews.")

(defvar bndos-markdown-latex-cache-dir
  (file-name-concat temporary-file-directory "markdown-latex-preview/"))

(defvar-local bndos-markdown-latex-overlays nil)
(defvar-local bndos-markdown-style-overlays nil)
(defvar-local bndos-markdown-html-overlays nil)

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
