;; -*- no-byte-compile: t; -*-
;;; bndos/markdown/packages.el

(package! markdown-ts-appear
  :recipe (:host github :repo "Thysrael/markdown-ts-appear")
  :pin "d9bf8c6f12094a1574d831cc613c75a6ae7d57db")

(package! mathjax
  :recipe (:host github :repo "emacs-straight/mathjax"
           :files ("mathjax.el" "math2svg.js" "math2svg.js.LICENSE.txt"))
  :pin "44f74a0da84b5cfb91b3e3fddf173b380fc2c44e")
