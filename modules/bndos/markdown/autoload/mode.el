;;; bndos/markdown/autoload/mode.el -*- lexical-binding: t; -*-

(require 'markdown-ts-mode)

;;;###autoload
(defun bndos-markdown-ensure-parsers ()
  "Install the Markdown grammars on first use.
Emacs 31.1 registers both recipes in `treesit-language-source-alist',
pinned to tree-sitter-markdown v0.4.1
(commit 413285231ce8fa8b11e7074bbe265b48aa7277f9)."
  (markdown-ts-mode-install-parsers nil))

;;;###autoload
(defun bndos-markdown-mode ()
  "Open a Markdown file with the built-in Tree-sitter mode."
  (interactive)
  (bndos-markdown-ensure-parsers)
  (markdown-ts-mode))

;;;###autoload
(defun bndos-markdown-enable-image-fontification-h ()
  "Honor inline images at the default Tree-sitter font-lock level."
  (when markdown-ts-inline-images
    (treesit-font-lock-recompute-features '(image-preview))))
