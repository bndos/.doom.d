;;; bndos/tasks/config.el -*- lexical-binding: t; -*-

;; Scindo manages worktrees and sessions, with diff-review and agent-shell
;; providing their Emacs views.

(add-load-path! "lisp")

;; Prefer edited task libraries over any older in-place byte compilation.
(setq load-prefer-newer t)

;; A task's review file opened any way gets its scopes and agent commands.
(after! diff-review (require 'bndos-task-review))

;; A worktree reviewed from magit, against its task's parent.
(autoload 'bndos-task-git-saved-base-sync "bndos-task-git")
(setq bndos-diff-review-base-function #'bndos-task-git-saved-base-sync)

(use-package! bndos-scindo-install
  :commands (bndos/scindo-install bndos/scindo-update bndos/scindo-status))

(use-package! bndos-task-dashboard
  :commands (bndos/task-dashboard bndos/task-dashboard-all bndos/task-select bndos/task-start bndos/task-review-here
             bndos/task-review-tree
             bndos/task-agent-here bndos/task-adopt bndos/task-set-parent bndos/task-add-project
             bndos/task-project-config bndos/task-session-config bndos/task-teardown
             bndos/scindo-permission-limit))

(use-package! bndos-task-canvas
  :commands bndos/task-canvas)

;; Tells of an agent waiting for a permission when no shell here shows it.
(use-package! bndos-task-watch
  :commands bndos-task-watch-mode
  :init (run-with-idle-timer 5 nil #'bndos-task-watch-mode 1))

(map! :leader
      (:prefix ("g w" . "worktree tasks")
       :desc "Project dashboard" "w" #'bndos/task-dashboard
       :desc "All projects dashboard" "W" #'bndos/task-dashboard-all
       :desc "Select task"      "s" #'bndos/task-select
       :desc "Start task"       "n" #'bndos/task-start
       :desc "Review this tree" "r" #'bndos/task-review-here
       :desc "Review's file tree" "t" #'bndos/task-review-tree
       :desc "Agent of this tree" "a" #'bndos/task-agent-here
       :desc "Adopt a conversation" "i" #'bndos/task-adopt
       :desc "Set parent branch"  "b" #'bndos/task-set-parent
       :desc "Add project"        "p" #'bndos/task-add-project
       :desc "Project session defaults" "P" #'bndos/task-project-config
       :desc "Task session defaults" "c" #'bndos/task-session-config
       :desc "Teardown task" "x" #'bndos/task-teardown))

;; The dashboard is a read-only UI in evil's normal state, like magit's.  A
;; task's review is diff-review's (its overview and sidebar start in normal
;; state too); the agent flow adds C-c C-<key> to the overview and keys
;; under diff-review's prefix (C-c _) in its files.
(after! evil
  (evil-set-initial-state 'bndos-task-dashboard-mode 'normal))

(map! :after bndos-task-dashboard
      :map bndos-task-dashboard-mode-map
      :n "RET"   #'bndos/task-dashboard-review
      :n "TAB"   #'magit-section-toggle
      :n "q"     #'quit-window
      :n "g r"   #'bndos/task-dashboard-refresh
      :n "K"     #'bndos/task-dashboard-stack-menu
      :n "L"     #'bndos/task-dashboard-session-menu
      :n "v"     #'bndos/task-dashboard-agent
      :n "c"     #'bndos/task-dashboard-canvas
      :n "o"     #'bndos/task-dashboard-workspace
      :n "P"     #'bndos/task-dashboard-toggle-filter
      :n "F"     #'bndos/task-dashboard-toggle-gone
      :n "S"     #'bndos/task-dashboard-toggle-sort
      :n "i"     #'bndos/task-dashboard-instruct
      :n "+"     #'bndos/task-start
      :n "x"     #'bndos/task-dashboard-forget
      :n "!"     #'bndos/task-dashboard-permission
      :n "X"     #'bndos/task-teardown
      :n "w"     #'bndos/task-dashboard-restore)
