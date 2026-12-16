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

(defun bndos-task-stack--render-plan (plan)
  (bndos-task-preview-heading "Branch moves")
  (dolist (move (plist-get plan :moves))
    (insert (propertize (format "%s → %s%s\n" (or (plist-get move :old_branch) "—")
                               (or (plist-get move :new_branch) "—")
                               (if (plist-get move :archived) "  [archived]" ""))
                        'face 'bold)
            (format "  Task %s\n  %s\n" (plist-get move :task_id) (plist-get move :worktree)))
    (dolist (field '(("Parent" :old_parent :new_parent)
                     ("Base" :old_base :new_base)
                     ("Tip" :old_head :new_head)))
      (pcase-let ((`(,label ,old ,new) field))
        (insert (format "  %-6s %s → %s\n" label (or (plist-get move old) "—")
                        (or (plist-get move new) "—")))))
    (insert "\n"))
  (bndos-task-preview-heading "Git commands")
  (cl-loop for command in (plist-get plan :commands)
           for n from 1
           do (insert (format "%d. %s\n   %s\n" n (plist-get command :cwd)
                              (mapconcat #'shell-quote-argument (plist-get command :argv) " ")))
           when (plist-get command :env)
           do (insert "   Environment: "
                      (cl-loop for (key value) on (plist-get command :env) by #'cddr
                               collect (format "%s=%s" (substring (symbol-name key) 1)
                                               (shell-quote-argument value)) into fields
                               finally return (string-join fields " "))
                      "\n")))

(defun bndos-task-stack--render-conflict (buffer repo id conflict)
  (bndos-task-preview-heading (format "Conflict in %s" (plist-get conflict :branch)))
  (let ((worktree (plist-get conflict :worktree)))
    (insert worktree "\n")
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
  (when-let* ((prompt (plist-get conflict :prompt_id)))
    (insert (format "\nHandoff prompt %s" prompt)))
  (insert "\nStage the resolutions in this worktree before continuing.\n"))

(defun bndos-task-stack--render-result (buffer repo result)
  (let ((id (plist-get result :id))
        (state (plist-get result :state))
        (plan (plist-get result :plan)))
    (bndos-task-preview-render
     (format "Stack operation · %s" (capitalize (replace-regexp-in-string "_" " " state)))
     (lambda ()
       (insert (format "%s\n%d of %d steps applied · %d restored\n\n" id
                       (or (plist-get result :applied_steps) 0) (length (plist-get plan :moves))
                       (or (plist-get result :restored_steps) 0)))
       (when-let* ((problem (plist-get result :error)))
         (insert (propertize problem 'face 'warning) "\n\n"))
       (when-let* ((conflict (plist-get result :conflict)))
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
       (bndos-task-stack--render-plan plan)))))

(defun bndos-task-stack--submit (buffer repo operation)
  (with-current-buffer buffer
    (bndos-task-preview-render
     (format "%s · waiting for Scindo" (bndos-task-stack--operation-label operation))
     (lambda () (insert repo "\n"))))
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
                  (insert (propertize problem 'face 'warning) "\n\n")
                  (bndos-task-preview-button "Check journal"
                    (lambda () (bndos-task-stack--open-journal repo (plist-get operation :id))))))
             (bndos-task-stack--render-result buffer repo result)))
       (message "Stack operation · %s" (or problem (plist-get result :state)))))))

(defun bndos-task-stack-preview (repo operation)
  "Display Scindo's plan for OPERATION in REPO and offer to apply it."
  (let* ((result (bndos-task-stack--request repo operation))
         (title (format "%s · stack preview" (bndos-task-stack--operation-label operation))))
    (bndos-task-preview-open
     "*Stack preview*" title
     (lambda () (bndos-task-stack--render-plan (plist-get result :plan)))
     (lambda (buffer) (bndos-task-stack--submit buffer repo operation)))))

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
    (with-current-buffer (bndos-task-preview-open "*Stack operation*" "Stack operation" #'ignore)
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
