;;; bndos-task-dashboard-stack.el --- Stack plans and conflict recovery -*- lexical-binding: t; -*-

(require 'bndos-task-dashboard)
(require 'bndos-task-dashboard-preview)
(require 'magit)
(require 'transient)

(defvar bndos-task-stack--receipts (make-hash-table :test #'equal)
  "Latest operation ID by daemon URL and project.")

(defun bndos-task-stack--request (repo operation &optional apply callback)
  (bndos-task-api-request "POST" "/v1/projects/stack-operations"
                          (list :repo repo :operation operation :apply (if apply t :false))
                          :callback callback))

(defun bndos-task-stack--operation-label (operation)
  (replace-regexp-in-string "_" " " (capitalize (plist-get operation :action))))

(defvar-local bndos-task-stack--undo nil)

(define-derived-mode bndos-task-stack-mode bndos-task-preview-mode "Stack Plan"
  "Review a proposed or journaled stack change."
  (add-to-invisibility-spec 'bndos-stack-commands))

(keymap-set bndos-task-stack-mode-map "u"
            (lambda ()
              (interactive)
              (if bndos-task-stack--undo (funcall bndos-task-stack--undo)
                (user-error "Undo is available after the operation completes"))))

(defun bndos-task-stack--ref-label (ref)
  (cond ((null ref) "—")
        ((string-match-p "\\`[[:xdigit:]]\\{40,64\\}\\'" ref) (substring ref 0 8))
        (t (string-remove-prefix "refs/heads/" ref))))

(defun bndos-task-stack--title (plan)
  (let* ((action (bndos-task-get plan :operation :action))
         (moves (plist-get plan :moves))
         (move (car moves))
         (branch (or (plist-get move :old_branch) (plist-get move :new_branch)))
         (parent (bndos-task-stack--ref-label (plist-get move :new_parent))))
    (pcase action
      ("retarget" (format "Move %s from %s onto %s" branch
                          (bndos-task-stack--ref-label (plist-get move :old_parent)) parent))
      ("rename" (if (cdr moves) "Rename stack branches"
                  (format "Rename %s to %s" branch (plist-get move :new_branch))))
      ("switch_branch" (format "Switch from %s to %s" branch (plist-get move :new_branch)))
      ("insert" (format "Insert %s into the stack" branch))
      ("remove_layer" "Remove a layer from the stack")
      ("reorder" "Reorder the stack")
      ("restack" (format "Restack %s" branch))
      ("split" "Split the layer into two branches")
      ("fold" "Fold a layer into its parent")
      ("undo" (if (cdr moves) "Undo the stack change" (format "Restore %s" branch)))
      (_ "Stack change"))))

(defun bndos-task-stack--replay (repo plan move)
  "Read the original commit subjects using the daemon's pinned replay range."
  (when-let* ((command (seq-find
                        (lambda (command)
                          (and (equal (plist-get move :worktree) (plist-get command :cwd))
                               (member "rebase" (plist-get command :argv))
                               (member "--onto" (plist-get command :argv))))
                        (plist-get plan :commands)))
              (base (nth 2 (member "--onto" (plist-get command :argv))))
              (head (plist-get move :old_head)))
    (let ((default-directory (file-name-as-directory repo)))
      (with-temp-buffer
        (if (zerop (process-file "git" nil '(t nil) nil "log" "--reverse" "--no-merges"
                                 "--format=%h %s" (concat base ".." head) "--"))
            (cons t (split-string (buffer-string) "\n" t))
          (cons nil nil))))))

(defun bndos-task-stack--render-moves (repo plan)
  (dolist (move (plist-get plan :moves))
    (let* ((before (plist-get move :old_branch))
           (after (plist-get move :new_branch))
           (replay (bndos-task-stack--replay repo plan move)))
      (insert (propertize (if (and before after (not (equal before after)))
                              (format "%s → %s" before after)
                            (or after before))
                          'face 'bold)
              (if (plist-get move :archived) "  [archived]\n" "\n")
              (format "  Parent  %s → %s\n"
                      (bndos-task-stack--ref-label (plist-get move :old_parent))
                      (bndos-task-stack--ref-label (plist-get move :new_parent)))
              (propertize (concat "  " (file-relative-name (plist-get move :worktree) repo) "\n")
                          'face 'shadow))
      (when replay
        (if (car replay)
            (progn
              (insert (format "  Replay %d %s\n" (length (cdr replay))
                              (if (= (length (cdr replay)) 1) "commit" "commits")))
              (dolist (commit (seq-take (cdr replay) 6))
                (insert "    " (bndos-task-view-line commit) "\n"))
              (when (> (length (cdr replay)) 6)
                (insert (format "    … and %d more\n" (- (length (cdr replay)) 6)))))
          (insert (propertize "  Commit subjects unavailable for this replay.\n" 'face 'warning))))
      (insert "\n"))))

(defun bndos-task-stack--render-commands (repo commands &optional diagnostics)
  (when (or commands diagnostics)
    (let ((body (make-overlay (point) (point)))
          (label (if commands (format "Commands (%d)" (length commands)) "Diagnostics")))
      (bndos-task-preview-button
       label (lambda ()
               (overlay-put body 'invisible
                            (unless (overlay-get body 'invisible) 'bndos-stack-commands))))
      (insert "\n")
      (let ((start (point)))
        (cl-loop for command in commands
                 for n from 1
                 do (insert (format "\n%d. %s\n   %s\n" n (file-relative-name (plist-get command :cwd) repo)
                                    (mapconcat #'shell-quote-argument (plist-get command :argv) " ")))
                 when (plist-get command :env)
                 do (insert "   Environment: "
                            (cl-loop for (key value) on (plist-get command :env) by #'cddr
                                     collect (format "%s=%s" (substring (symbol-name key) 1)
                                                     (shell-quote-argument value)) into fields
                                     finally return (string-join fields " "))
                            "\n"))
        (when diagnostics
          (insert "\nScindo output\n" (replace-regexp-in-string "\r" "\n" diagnostics) "\n"))
        (move-overlay body start (point))
        (overlay-put body 'evaporate t)
        (overlay-put body 'invisible 'bndos-stack-commands)))))

(defun bndos-task-stack--warning (repo problem)
  (let* ((directory (file-name-as-directory repo))
         (parent (file-name-directory (directory-file-name directory))))
    (replace-regexp-in-string
     "\\b[[:xdigit:]]\\{40,64\\}\\b" (lambda (id) (substring id 0 8))
     (replace-regexp-in-string (regexp-quote parent) "../"
                               (replace-regexp-in-string (regexp-quote directory) "./" problem t t)
                               t t)
     t t)))

(defun bndos-task-stack--render-conflict (buffer repo id conflict)
  (bndos-task-preview-heading (format "Conflict in %s" (plist-get conflict :branch)))
  (let ((worktree (plist-get conflict :worktree)))
    (insert (file-relative-name worktree repo) "\n")
    (dolist (path (plist-get conflict :files))
      (insert "  ")
      (bndos-task-preview-button path (lambda () (find-file (expand-file-name path worktree))))
      (insert "\n"))
    (insert "\n")
    (bndos-task-preview-button "Open Magit" (lambda () (magit-status-setup-buffer worktree))))
  (insert "    ")
  (bndos-task-preview-button "Continue"
    (lambda () (bndos-task-stack--submit buffer repo (list :action "continue" :id id))))
  (insert "    ")
  (bndos-task-preview-button "Hand to task agent"
    (lambda () (bndos-task-stack--submit buffer repo (list :action "handoff" :id id))))
  (when (plist-get conflict :prompt_id)
    (insert "\nHanded to the task agent."))
  (insert "\nStage the resolutions in this worktree before continuing.\n"))

(defun bndos-task-stack--render-result (buffer repo result)
  (let ((id (plist-get result :id))
        (state (plist-get result :state))
        (plan (plist-get result :plan))
        (conflict (plist-get result :conflict))
        (problem (plist-get result :error)))
    (setq bndos-task-stack--undo
          (when (equal state "completed")
            (lambda () (bndos-task-stack-preview repo (list :action "undo" :id id)))))
    (bndos-task-preview-render
     (cond ((equal state "undone") "Stack change undone")
           ((equal state "aborted") "Stack change aborted")
           (t (bndos-task-stack--title plan)))
     (lambda ()
       (insert (format "%s · %d of %d steps applied · %d restored\n\n"
                       (capitalize (replace-regexp-in-string "_" " " state))
                       (or (plist-get result :applied_steps) 0) (length (plist-get plan :moves))
                       (or (plist-get result :restored_steps) 0)))
       (when (and problem (not conflict))
         (let ((line (car (split-string (bndos-task-stack--warning repo problem) "[\r\n]+" t))))
           (when line (insert (propertize line 'face 'warning) "\n\n"))))
       (when conflict
         (bndos-task-stack--render-conflict buffer repo id conflict))
       (when (member state '("conflict" "failed" "running" "completing" "aborting"))
         (bndos-task-preview-button "Abort"
           (lambda ()
             (when (yes-or-no-p "Abort this stack operation and restore its changes? ")
               (bndos-task-stack--submit buffer repo (list :action "abort" :id id)))))
         (insert "\n"))
       (unless (member state '("aborted" "completed" "undone"))
         (bndos-task-preview-button "Refresh status"
           (lambda ()
             (bndos-task-stack--render-result
              buffer repo (bndos-task-stack--request repo (list :action "status" :id id)))))
         (insert "\n"))
       (insert "\n")
       (if (member state '("undone" "aborted"))
           (dolist (move (plist-get plan :moves))
             (when-let* ((branch (plist-get move :old_branch)))
               (insert (format "  %s · parent %s\n" branch
                               (bndos-task-stack--ref-label (plist-get move :old_parent))))))
         (bndos-task-stack--render-moves repo plan))
       (when bndos-task-stack--undo
         (insert "Backup kept, undo with u.\n\n"))
       (unless (member state '("aborted" "undone"))
         (bndos-task-stack--render-commands repo (plist-get plan :commands) problem))))))

(defun bndos-task-stack--submit (buffer repo operation)
  (with-current-buffer buffer
    (bndos-task-preview-render
     (format "%s · waiting for Scindo" (bndos-task-stack--operation-label operation))
     (lambda () (insert "Applying the change…\n"))))
  (bndos-task-stack--request
   repo operation t
   (lambda (result problem)
     (unless problem
       (let* ((key (list bndos-task-service-url repo))
              (id (plist-get result :id))
              (last (gethash key bndos-task-stack--receipts)))
         (when (or (null last) (string< last id))
           (puthash key id bndos-task-stack--receipts)))
       (bndos-task--refresh-dashboard-buffers repo))
     (if (buffer-live-p buffer)
         (with-current-buffer buffer
           (if problem
               (bndos-task-preview-render
                "Stack request failed"
                (lambda ()
                  (insert (propertize (bndos-task-stack--warning repo problem) 'face 'warning) "\n\n")
                  (bndos-task-preview-button "Check journal"
                    (lambda () (bndos-task-stack--open-journal repo (plist-get operation :id))))))
             (bndos-task-stack--render-result buffer repo result)))
       (message "Stack operation · %s" (or problem (plist-get result :state)))))))

(defun bndos-task-stack-preview (repo operation)
  "Display Scindo's plan for OPERATION in REPO and offer to apply it."
  (let ((buffer (bndos-task-preview-open
                 "*Stack preview*" "Waiting for Scindo"
                 (lambda () (insert "Loading the stack plan…\n")) nil #'bndos-task-stack-mode)))
    (bndos-task-stack--request
     repo operation nil
     (lambda (result problem)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (if problem
               (bndos-task-preview-render
                "Stack change blocked"
                (lambda ()
                  (insert (propertize (bndos-task-stack--warning
                                       repo (string-remove-prefix "Scindo HTTP 400: " problem))
                                      'face 'warning)
                          "\n")))
             (let ((plan (plist-get result :plan)))
               (bndos-task-preview-render
                (bndos-task-stack--title plan)
                (lambda ()
                  (bndos-task-stack--render-moves repo plan)
                  (if (equal (plist-get operation :action) "undo")
                      (insert "Restore the branches from their backups.\n\n")
                    (insert "Backups are kept on apply. Undo with u from the completed operation.\n\n"))
                  (bndos-task-stack--render-commands repo (plist-get plan :commands)))
                (lambda (preview) (bndos-task-stack--submit preview repo operation)))))))))
    buffer))

(defun bndos-task-stack--repo ()
  (or (bndos-task--current-repo)
      bndos-task--filter-project
      (completing-read "Stack project: " (bndos-task-known-projects) nil t)))

(defun bndos-task-stack--target ()
  (let* ((task (bndos-task-store-peek (bndos-task--key-at-point))))
    (cons (plist-get task :repo) (plist-get task :id))))

(defun bndos-task-stack--ref (repo prompt &optional optional)
  (let ((ref (completing-read prompt (bndos-task-review--refs repo))))
    (cond ((not (string-blank-p ref)) ref)
          (optional nil)
          (t (user-error "Enter a Git ref")))))

(defun bndos-task-stack--plan (action)
  (pcase-let* ((`(,repo . ,target) (bndos-task-stack--target))
               (fields
                (pcase action
                  ("retarget" (list :parent (bndos-task-stack--ref repo "New parent: ")))
                  ("insert" (list :before (bndos-task-stack--ref repo "Insert before child branch: ")))
                  ("restack" (let ((onto (bndos-task-stack--ref repo "Upstream ref (optional): " t))
                                   (pr (read-string "Merged PR number (optional): ")))
                               (unless (or (string-empty-p pr) (string-match-p "\\`[1-9][0-9]*\\'" pr))
                                 (user-error "Enter a positive PR number"))
                               (list :onto onto :pr (unless (string-empty-p pr) (string-to-number pr)))))
                  ("switch_branch" (list :branch (bndos-task-stack--ref repo "Existing branch: ")
                                         :base (bndos-task-stack--ref repo "Recorded base: ")))
                  ("split" (let ((branch (read-string "New lower branch: "))
                                 (at (bndos-task-stack--ref repo "Split at commit: "))
                                 (path (read-string "New worktree path (optional): ")))
                             (list :branch branch :at at :worktree
                                   (unless (string-blank-p path) (expand-file-name path repo))))))))
    (bndos-task-stack-preview repo (append (list :action action :target target) fields))))

(defun bndos-task-stack-retarget () (interactive) (bndos-task-stack--plan "retarget"))
(defun bndos-task-stack-insert () (interactive) (bndos-task-stack--plan "insert"))
(defun bndos-task-stack-remove-layer () (interactive) (bndos-task-stack--plan "remove_layer"))
(defun bndos-task-stack-restack () (interactive) (bndos-task-stack--plan "restack"))
(defun bndos-task-stack-switch-branch () (interactive) (bndos-task-stack--plan "switch_branch"))
(defun bndos-task-stack-split () (interactive) (bndos-task-stack--plan "split"))
(defun bndos-task-stack-fold () (interactive) (bndos-task-stack--plan "fold"))

(defun bndos-task-stack-rename ()
  (interactive)
  (pcase-let ((`(,repo . ,target) (bndos-task-stack--target)))
    (bndos-task-stack-preview repo (list :action "rename"
                                         :renames (vector (vector target (read-string "New branch name: ")))))))

(defun bndos-task-stack--move (up)
  (pcase-let* ((`(,repo . ,target) (bndos-task-stack--target))
               (task (bndos-task-api-project "status" repo :target target))
               (order
                (if up
                    (let ((parent (plist-get task :parent_task_id)))
                      (unless parent (user-error "No managed layer above this row"))
                      (vector target parent))
                  (let ((children (cl-loop for row in (bndos-task-api-project "status" repo)
                                           when (and (equal (plist-get row :parent_task_id) target)
                                                     (not (plist-get row :archived)))
                                           collect (cons (plist-get row :branch) (plist-get row :id)))))
                    (unless children (user-error "No managed layer below this row"))
                    (vector (if (cdr children)
                                (cdr (assoc (completing-read "Move below: " children nil t) children))
                              (cdar children))
                            target)))))
    (bndos-task-stack-preview repo (list :action "reorder" :order order))))

(defun bndos-task-stack-move-up () (interactive) (bndos-task-stack--move t))
(defun bndos-task-stack-move-down () (interactive) (bndos-task-stack--move nil))

(defun bndos-task-stack--journal-ids (repo)
  ;; Compact dashboards can omit journal summaries. Scindo's backup refs
  ;; let the dashboard find applied IDs after Emacs or the daemon restarts.
  (let ((default-directory (file-name-as-directory repo)))
    (sort
     (delete-dups
      (delq nil (append (list (gethash (list bndos-task-service-url repo) bndos-task-stack--receipts))
                        (mapcar (lambda (row) (plist-get row :id))
                                (plist-get (bndos-task--project-row default-directory) :stack_operations))
                        (mapcar (lambda (ref) (car (split-string ref "/")))
                                (magit-git-lines "for-each-ref" "--format=%(refname:lstrip=3)"
                                                 "refs/scindo/backup/")))))
     #'string>)))

(defun bndos-task-stack--latest (repo &optional undo)
  (cl-loop for id in (bndos-task-stack--journal-ids repo)
           for result = (condition-case err
                            (bndos-task-stack--request repo (list :action "status" :id id))
                          ;; The daemon also creates backup refs for undo IDs.
                          (user-error (unless (string-prefix-p "Scindo HTTP 404" (error-message-string err))
                                        (signal (car err) (cdr err)))))
           when (and result (or (not undo) (equal (plist-get result :state) "completed")))
           return result))

(defun bndos-task-stack--open-journal (repo &optional id)
  (let ((result (if id (bndos-task-stack--request repo (list :action "status" :id id))
                  (or (bndos-task-stack--latest repo)
                      (user-error "No known stack operation here. Use J to look up an ID.")))))
    (with-current-buffer (bndos-task-preview-open "*Stack operation*" "Stack operation" #'ignore nil #'bndos-task-stack-mode)
      (bndos-task-stack--render-result (current-buffer) repo result))))

(defun bndos-task-stack-journal ()
  (interactive)
  (bndos-task-stack--open-journal (bndos-task-stack--repo)))

(defun bndos-task-stack-find-journal ()
  (interactive)
  (let ((repo (bndos-task-stack--repo)))
    (bndos-task-stack--open-journal repo (read-string "Stack operation ID: "))))

(defun bndos-task-stack-undo ()
  (interactive)
  (let* ((repo (bndos-task-stack--repo))
         (last (or (bndos-task-stack--latest repo t) (user-error "No completed stack operation here"))))
    (bndos-task-stack-preview repo (list :action "undo" :id (plist-get last :id)))))

(transient-define-prefix bndos/task-dashboard-stack-menu ()
  "Stack actions"
  [["Rearrange"
    ("t" "Retarget" bndos-task-stack-retarget)
    ("<up>" "Move layer up" bndos-task-stack-move-up)
    ("<down>" "Move layer down" bndos-task-stack-move-down)
    ("i" "Insert layer" bndos-task-stack-insert)
    ("x" "Remove layer" bndos-task-stack-remove-layer)
    ("r" "Restack" bndos-task-stack-restack)]
   ["Edit"
    ("b" "Switch branch" bndos-task-stack-switch-branch)
    ("n" "Rename branch" bndos-task-stack-rename)
    ("s" "Split layer" bndos-task-stack-split)
    ("f" "Fold layer" bndos-task-stack-fold)]
   ["Journal"
    ("j" "Latest operation" bndos-task-stack-journal)
    ("J" "Find operation by ID" bndos-task-stack-find-journal)
    ("u" "Undo last operation" bndos-task-stack-undo)]])

(provide 'bndos-task-dashboard-stack)
