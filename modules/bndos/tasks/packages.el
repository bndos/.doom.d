;; -*- no-byte-compile: t; -*-
;;; bndos/tasks/packages.el

;; Libraries live in ./lisp.  They need magit, agent-shell (ai module),
;; diff-review (git module), curl, and scindo-sessions for ACP.

(package! vui
  :recipe (:host github :repo "d12frosted/vui.el")
  :pin "004dd852746d8af838107dd7e3f44c5bbea04d79")
