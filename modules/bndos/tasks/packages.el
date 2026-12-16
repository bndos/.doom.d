;; -*- no-byte-compile: t; -*-
;;; bndos/tasks/packages.el

;; Libraries live in ./lisp.  They need magit, agent-shell (ai module),
;; diff-review (git module), curl, and scindo-sessions for ACP.

(package! vui
  :recipe (:host github :repo "d12frosted/vui.el")
  :pin "004dd852746d8af838107dd7e3f44c5bbea04d79")

(package! agent-ui
  :recipe (:host github :repo "smyrgeorge/agent-ui"
           :files (:defaults "bin" "skills" "assets"))
  :pin "04710296d20939363a297eb9cc039fd14ce16a12")
