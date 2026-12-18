;;; bndos-task-canvas.el --- Render managed Scindo canvases -*- lexical-binding: t; -*-

(require 'agent-ui)
(require 'agent-ui-parts)
(require 'bndos-task-dashboard)
(require 'seq)

(defvar bndos-task-canvas--buffers (make-hash-table :test #'equal :weakness 'value))
(defvar-local bndos-task-canvas--session nil)
(defvar-local bndos-task-canvas--info nil)
(defvar-local bndos-task-canvas--task nil)
(defvar-local bndos-task-canvas--project nil)
(defvar-local bndos-task-canvas--metadata-timer nil)
(defvar-local bndos-task-canvas--name nil)
(defvar-local bndos-task-canvas--header nil)
(defvar-local bndos-task-canvas--preview-owned nil)
(defvar-local bndos-task-canvas--document nil)
(defvar-local bndos-task-canvas--cursor nil)
(defvar-local bndos-task-canvas--state nil)
(defvar-local bndos-task-canvas--updated-at nil)
(defvar-local bndos-task-canvas--connection-status nil)
(defvar-local bndos-task-canvas--stream nil)
(defvar-local bndos-task-canvas--retry nil)
(defvar-local bndos-task-canvas--snapshot nil)
(defvar-local bndos-task-canvas--submitting nil)

(defun bndos-task-canvas--path (suffix)
  (concat "/v1/sessions/" (bndos-task-api-segment bndos-task-canvas--session) suffix))

(defun bndos-task-canvas--render-status ()
  (setq header-line-format
        (if bndos-task-canvas--connection-status
            (list " " bndos-task-canvas--connection-status)
          (let* ((state (or bndos-task-canvas--state (plist-get bndos-task-canvas--info :state)))
                 (time (when bndos-task-canvas--updated-at
                         (ignore-errors
                           (format-time-string "%H:%M" (date-to-time bndos-task-canvas--updated-at)))))
                 (text (cond ((member state '("working" "waiting"))
                              (when time (concat "Last update " time)))
                             (state (if time (concat "Agent stopped, last update " time)
                                      "Agent stopped")))))
            (when text (propertize (concat " " text) 'face 'shadow))))))

(defun bndos-task-canvas--status (status)
  (setq bndos-task-canvas--connection-status status)
  (bndos-task-canvas--render-status))

(defun bndos-task-canvas--directory-label (directory)
  (when directory
    (bndos-task-view-line (file-name-nondirectory (directory-file-name directory)))))

(defun bndos-task-canvas--render-header ()
  (let* ((session bndos-task-canvas--info)
         (original bndos-task-canvas--task)
         (latest (when-let* ((key (plist-get original :id)))
                   (ignore-error user-error (bndos-task-store-peek key))))
         (task (if (equal (plist-get latest :session_id) bndos-task-canvas--session)
                   latest original))
         (branch (and (plist-get task :branch) (bndos-task-view-line (plist-get task :branch))))
         (cwd (plist-get session :cwd))
         (project (bndos-task-canvas--directory-label (or (plist-get task :repo)
                                                          bndos-task-canvas--project)))
         (title (or branch (when-let* ((raw (plist-get session :title))
                                     (label (bndos-task-view-line raw))
                                     ((not (string-empty-p label))))
                            label)
                    (when cwd (concat "Session in " (bndos-task-canvas--directory-label cwd)))
                    "Scindo session"))
         (name (format "*canvas: %s*" (if (and branch project) (concat project "/" branch) title)))
         (display (bndos-task--session-display
                   session task (when (plist-get task :gone)
                                  (if (plist-get task :restore_eligible) "kept" "deleted"))))
         (component
          (pcase-let ((`(,_ ,harness (,status . ,_) ,activity) display))
            (list :id ".identity" :type "text" :title title
                  :text (format "%s · %s · %s · Last active %s\n[v] Agent shell   [R] Review   [D] Dashboard row"
                                (or project "Standalone") (or harness "—") status
                                (or (bndos-task--view-time activity) "—"))))))
    (unless (equal name bndos-task-canvas--name)
      (rename-buffer name t)
      (setq bndos-task-canvas--name name))
    (unless (equal component bndos-task-canvas--header)
      (let ((agent-ui-display-function #'ignore))
        (agent-ui-show component :canvas (current-buffer) :section ".context"))
      (setq bndos-task-canvas--header component))))

(defun bndos-task-canvas--get-metadata (&optional find-project)
  (setq bndos-task-canvas--metadata-timer nil)
  (let ((buffer (current-buffer)))
    (bndos-task-api-request
     "GET" (bndos-task-canvas--path "") nil
     :callback (lambda (session problem)
                 (when (and (not problem) (buffer-live-p buffer))
                   (with-current-buffer buffer
                     (when (>= (or (plist-get session :cursor) 0)
                               (or (plist-get bndos-task-canvas--info :cursor) 0))
                       (setq bndos-task-canvas--info session)
                       (bndos-task-canvas--render-header)
                       (unless bndos-task-canvas--state (bndos-task-canvas--render-status)))
                     (when find-project (bndos-task-canvas--get-project))))))))

(defun bndos-task-canvas--schedule-metadata ()
  (unless bndos-task-canvas--metadata-timer
    (setq bndos-task-canvas--metadata-timer
          (run-at-time 0.3 nil
                       (lambda (buffer)
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer (bndos-task-canvas--get-metadata))))
                       (current-buffer)))))

(defun bndos-task-canvas--project-for (session snapshot)
  "Find the most specific checkout in SNAPSHOT containing SESSION."
  (let ((cwd (plist-get session :cwd)) best (length 0))
    (when cwd
      (dolist (group snapshot)
        (let ((repo (bndos-task-get group :project :repo)))
          (dolist (checkout (cons repo (mapcar (lambda (task) (plist-get task :worktree))
                                              (plist-get group :tasks))))
            (when (and checkout (> (length checkout) length) (file-in-directory-p cwd checkout))
              (setq best repo length (length checkout)))))))
    best))

(defun bndos-task-canvas--find-bound-task (projects)
  "Try the canvas session ID as a task selector in PROJECTS."
  (when-let* ((project (car projects))
              (project-id (plist-get project :id)))
    (let ((buffer (current-buffer))
          (id bndos-task-canvas--session))
      (bndos-task-api-request
       "GET" (bndos-task-dashboard-data-project-path
              project-id (concat "/tasks/" (bndos-task-api-segment id))) nil
       :callback
       (lambda (task problem)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (when (and (equal id bndos-task-canvas--session) (not bndos-task-canvas--task))
               (cond
                ((and (not problem) (equal (plist-get task :session_id) id))
                 (setq bndos-task-canvas--task task)
                 (bndos-task-canvas--render-header))
                ((or (not problem) (string-prefix-p "Scindo HTTP 404:" problem))
                 (bndos-task-canvas--find-bound-task (cdr projects))))))))))))

(defun bndos-task-canvas--get-project ()
  ;; This also resolves task bindings when opened by session ID or from a shell.
  (let ((buffer (current-buffer))
        (id bndos-task-canvas--session))
    (bndos-task-api-request
     "GET" "/v1/dashboard" nil :native t
     :callback
     (lambda (snapshot problem)
       (when (and (not problem) (buffer-live-p buffer))
         (with-current-buffer buffer
           (let* ((groups (bndos-task-dashboard-data-groups snapshot))
                  (compact (hash-table-p snapshot))
                  (session (and compact (gethash id (gethash "sessions" snapshot)))))
             (unless bndos-task-canvas--task
               (setq bndos-task-canvas--task
                     (cl-loop for group in groups
                              thereis (cl-find id (plist-get group :tasks) :test #'equal
                                              :key (lambda (task) (plist-get task :session_id))))))
             (unless bndos-task-canvas--project
               (setq bndos-task-canvas--project
                     (bndos-task-canvas--project-for bndos-task-canvas--info groups)))
             (bndos-task-canvas--render-header)
             ;; The compact view omits earlier bindings, even when their
             ;; sessions are still live in linked worktrees.
             (when (and compact (not bndos-task-canvas--task)
                        (not (and session (eq (gethash "standalone" session) t))))
               (let* ((projects (mapcar (lambda (group) (plist-get group :project)) groups))
                      (hint (and bndos-task-canvas--project
                                 (directory-file-name bndos-task-canvas--project)))
                      (preferred (seq-find (lambda (project)
                                             (equal hint (directory-file-name (plist-get project :repo))))
                                           projects)))
                 (bndos-task-canvas--find-bound-task
                  (if preferred (cons preferred (delq preferred projects)) projects)))))))))))

(defun bndos-task-canvas--section (name)
  ;; Scindo permits 64-character names. Reserve "." for renderer IDs.
  (if (<= (length name) 60) name
    (concat "." (substring (secure-hash 'sha256 name) 0 59))))

(defun bndos-task-canvas--steps (items)
  (seq-map (lambda (item)
             (let ((state (gethash "state" item "pending")))
               ;; Agent UI has no stopped step icon. Use its quiet dash.
               (list :name (gethash "label" item)
                     :status (if (equal state "not_finished") "skipped" state)
                     :detail (if (equal state "not_finished") "Not finished" (capitalize state)))))
           items))

(defun bndos-task-canvas--display (component &optional parent)
  "Translate a display COMPONENT. Scope its ID under PARENT in a panel."
  (let* ((id (concat parent (when parent ".") (gethash "id" component)))
         (title (gethash "title" component))
         (content (gethash "content" component))
         (kind (gethash "kind" content))
         (items (gethash "items" content)))
    (append
     (list :id id :title title)
     (pcase kind
       ("progress"
        (let ((completed (gethash "completed" content))
              (total (gethash "total" content))
              (detail (gethash "detail" content)))
          (if (gethash "stopped_at" content)
              (list :type "text" :face "muted"
                    :text (string-join (delq nil (list (format "Stopped at %s/%s"
                                                            (agent-ui-format-number completed)
                                                            (agent-ui-format-number total))
                                                     detail))
                                       "\n"))
            (list :type "progress" :value completed :max total :label detail))))
       ("steps" (list :type "steps" :steps (bndos-task-canvas--steps items)))
       ("table"
        (list :type "table" :columns (append (gethash "headings" content) nil)
              :rows (seq-map (lambda (row) (append row nil)) (gethash "rows" content))))
       ("stats"
        (list :type "stats"
              :figures (seq-map (lambda (item)
                                 (list :label (gethash "label" item) :value (gethash "value" item)
                                       :change (gethash "detail" item) :good "none"))
                               items)))
       ("gauge"
        (list :type "gauge" :value (gethash "value" content) :min (gethash "min" content)
              :max (gethash "max" content) :unit (gethash "unit" content)))
       ("chart"
        (let ((samples (gethash "samples" content)))
          (list :type "chart" :kind "bar"
                :labels (seq-map (lambda (sample) (gethash "label" sample)) samples)
                :values (seq-map (lambda (sample) (gethash "value" sample)) samples))))
       ("timeline"
        (list :type "table" :columns '("Time" "Milestone")
              :rows (seq-map (lambda (item) (list (gethash "at" item) (gethash "label" item))) items)))
       ("files"
        (list :type "table" :columns '("Path" "Detail")
              :rows (seq-map (lambda (item) (list (gethash "path" item) (gethash "detail" item))) items)))
       ("log"
        (let* ((lines (append (gethash "lines" content) nil))
               (count (max 1 (length lines))))
          (list :type "log" :lines lines :show count :keep count)))
       ("diff" (list :type "text" :text (gethash "patch" content)))
       ("markdown" (list :type "text" :text (gethash "source" content)))
       ("text" (list :type "text" :text (gethash "text" content)))
       ("code"
        (list :type "code" :code (gethash "text" content) :caption (gethash "language" content)))
       ("image"
        (list :type "text" :text (concat (gethash "alt" content) "\n" (gethash "url" content))))
       ("panel"
        (list :type "panel"
              :children (seq-map (lambda (child) (bndos-task-canvas--display child id))
                                 (gethash "children" content))))
       (_ (list :type "text" :text (format "Unsupported component: %s" kind)))))))

(defun bndos-task-canvas--pending-question-p (entry)
  (and entry (gethash "question_id" entry)
       (not (or (gethash "answer" entry) (gethash "withdrawn_at" entry)))))

(defun bndos-task-canvas--question (entry)
  "Translate question ENTRY into display content and a local answer button."
  (let* ((component (gethash "component" entry))
         (content (gethash "content" component))
         (id (gethash "id" component))
         (kind (gethash "kind" content))
         (question (gethash "question_id" entry))
         (answer (gethash "answer" entry))
         (detail
          (pcase kind
            ("approve_plan" (list :type "steps" :steps (bndos-task-canvas--steps (gethash "items" content))))
            ("accept_diff" (list :type "text" :text (gethash "patch" content)))
            ("select_rows"
             (list :type "table" :columns (append (gethash "headings" content) nil)
                   :rows (seq-map (lambda (row) (append (gethash "cells" row) nil))
                                  (gethash "rows" content)))))))
    (list :type "panel" :id id :title (gethash "title" component)
          :children
          (delq nil (list (list :id (concat id ".prompt") :type "text" :text (gethash "prompt" content))
                          (when detail (append (list :id (concat id ".detail")) detail))
                          (when answer
                            (list :id (concat id ".answer") :type "text" :face "muted"
                                  :text (concat "Answered: "
                                                (pcase (cons kind answer)
                                                  ('("confirm" . t) "Yes")
                                                  ('("confirm" . :false) "No")
                                                  ('("approve_plan" . t) "Approved")
                                                  ('("accept_diff" . t) "Accepted")
                                                  ((or '("approve_plan" . :false)
                                                       '("accept_diff" . :false)) "Declined")
                                                  (_ (json-serialize answer))))))
                          (when (gethash "withdrawn_at" entry)
                            (list :id (concat id ".withdrawn") :type "text" :face "muted"
                                  :text "Withdrawn"))))
          :actions
          (when (and (bndos-task-canvas--pending-question-p entry)
                     (member kind
                             '("confirm" "choice" "form" "rank" "approve_plan" "accept_diff" "select_rows")))
            (list (list :label "Answer" :prompt question :help "Answer through Scindo"))))))

(defun bndos-task-canvas--component-id (entry)
  (gethash "id" (gethash "component" entry)))

(defun bndos-task-canvas--show (name entry)
  (let ((agent-ui-display-function #'ignore)
        (agent-ui-max-components (max 64 agent-ui-max-components))
        (section (bndos-task-canvas--section name)))
    (condition-case err
        (agent-ui-show
         (if (gethash "question_id" entry)
             (bndos-task-canvas--question entry)
           (bndos-task-canvas--display (gethash "component" entry)))
         :canvas (current-buffer) :section section)
      (agent-ui-error
       (agent-ui-show
        (list :type "text" :id (bndos-task-canvas--component-id entry)
              :title (gethash "title" (gethash "component" entry)) :text (error-message-string err))
        :canvas (current-buffer) :section section)))))

(defun bndos-task-canvas--make-section (name)
  (let ((agent-ui-display-function #'ignore))
    (agent-ui-section (current-buffer) (bndos-task-canvas--section name)
                      :title (if (equal name "main") "Overview"
                               (capitalize (replace-regexp-in-string "[-_]+" " " name)))
                      :divider (not (equal name "main")))))

(defun bndos-task-canvas--clear (name)
  (agent-ui-remove-section (current-buffer) (bndos-task-canvas--section name))
  (remhash name bndos-task-canvas--document))

(defun bndos-task-canvas--render-sections ()
  (let ((agent-ui-display-function #'ignore)
        (count (hash-table-count bndos-task-canvas--document)))
    (when (gethash "main" bndos-task-canvas--document)
      (agent-ui-section (current-buffer) "main" :divider (> count 1)))
    (if (zerop count)
        (agent-ui-show
         '(:id ".empty" :type "text" :face "muted"
           :text "No canvas yet. Agent updates and questions go here.")
         :canvas (current-buffer) :section ".context")
      (when (ignore-error agent-ui-error
              (agent-ui-get ".empty" :canvas (current-buffer) :section ".context"))
        (agent-ui-remove ".empty" :canvas (current-buffer) :section ".context")))))

(defun bndos-task-canvas--remove-entry (name id entries)
  "Remove ID from ENTRIES in NAME. Return non-nil if the section is gone."
  (let ((remaining (cl-remove id entries :test #'equal :key #'bndos-task-canvas--component-id)))
    (if remaining
        (progn
          (agent-ui-remove id :canvas (current-buffer) :section (bndos-task-canvas--section name))
          (puthash name remaining bndos-task-canvas--document)
          nil)
      (bndos-task-canvas--clear name)
      t)))

(defun bndos-task-canvas--changed (name change time)
  (let ((entries (gethash name bndos-task-canvas--document))
        (count (hash-table-count bndos-task-canvas--document)))
    (pcase (gethash "op" change)
      ("put"
       (let* ((entry (gethash "entry" change))
              (id (bndos-task-canvas--component-id entry))
              (pos (cl-position id entries :test #'equal :key #'bndos-task-canvas--component-id)))
         (when time (puthash "updated_at" time entry))
         (unless entries (bndos-task-canvas--make-section name))
         (bndos-task-canvas--show name entry)
         (if pos (setf (nth pos entries) entry)
           (puthash name (append entries (list entry)) bndos-task-canvas--document))))
      ("remove"
       (when entries
         (bndos-task-canvas--remove-entry name (gethash "id" change) entries)))
      ("clear"
       (when entries (bndos-task-canvas--clear name))))
    (unless (= count (hash-table-count bndos-task-canvas--document))
      (bndos-task-canvas--render-sections))))

(defun bndos-task-canvas--find-question (id)
  (catch 'found
    (maphash (lambda (name entries)
               (when-let* ((entry (cl-find id entries :test #'equal
                                           :key (lambda (item) (gethash "question_id" item)))))
                 (throw 'found (cons name entry))))
             bndos-task-canvas--document)
    nil))

(defun bndos-task-canvas--settle-content (content time)
  "Freeze unfinished CONTENT at TIME and return non-nil if it changed."
  (pcase (gethash "kind" content)
    ("progress"
     (when (and (not (gethash "stopped_at" content))
                (< (gethash "completed" content) (gethash "total" content)))
       (puthash "stopped_at" time content)))
    ("steps"
     (let (changed)
       (seq-doseq (step (gethash "items" content))
         (when (equal (gethash "state" step) "running")
           (puthash "state" "not_finished" step)
           (puthash "stopped_at" time step)
           (setq changed t)))
       changed))
    ("panel"
     (let (changed)
       (seq-doseq (child (gethash "children" content))
         (when (bndos-task-canvas--settle-content (gethash "content" child) time)
           (setq changed t)))
       changed))))

(defun bndos-task-canvas--settle (time)
  (maphash
   (lambda (name entries)
     (dolist (entry entries)
       (let ((withdraw (bndos-task-canvas--pending-question-p entry))
             (changed (bndos-task-canvas--settle-content
                       (gethash "content" (gethash "component" entry))
                       (or (gethash "updated_at" entry) time))))
         (when withdraw
           (puthash "withdrawn_at" time entry)
           (remhash (gethash "question_id" entry) bndos-task-canvas--submitting))
         (when (or withdraw changed)
           (bndos-task-canvas--show name entry)))))
   bndos-task-canvas--document))

(defun bndos-task-canvas--event (event)
  (let ((seq (gethash "seq" event)))
    (when (> seq bndos-task-canvas--cursor)
      (let ((type (gethash "type" event))
            (time (gethash "time" event)))
        (pcase type
          ("canvas_changed"
           (bndos-task-canvas--changed (gethash "canvas" event) (gethash "change" event) time))
          ("canvas_answered"
           (let ((id (gethash "question_id" event)))
             (when-let* ((location (bndos-task-canvas--find-question id)))
               (puthash "answer" (gethash "answer" event) (cdr location))
               (bndos-task-canvas--show (car location) (cdr location)))
             (remhash id bndos-task-canvas--submitting)))
          ("canvas_settled" (bndos-task-canvas--settle time))
          ("canvas_withdrawn"
           (let ((id (gethash "question_id" event)))
             (when-let* ((location (bndos-task-canvas--find-question id))
                         ((bndos-task-canvas--pending-question-p (cdr location))))
               (when (bndos-task-canvas--remove-entry
                      (car location) (bndos-task-canvas--component-id (cdr location))
                      (gethash (car location) bndos-task-canvas--document))
                 (bndos-task-canvas--render-sections)))
             (remhash id bndos-task-canvas--submitting)))
          ("state" (setq bndos-task-canvas--state (gethash "state" event)))
          ((or "prompt_started" "permission_resolved") (setq bndos-task-canvas--state "working"))
          ("permission_requested" (setq bndos-task-canvas--state "waiting")))
        (when (and time (member type '("canvas_changed" "canvas_answered")))
          (setq bndos-task-canvas--updated-at time))
        (when (member type '("canvas_changed" "canvas_answered" "state" "prompt_started"
                             "permission_resolved" "permission_requested"))
          (bndos-task-canvas--render-status)))
      (setq bndos-task-canvas--cursor seq)
      (bndos-task-canvas--schedule-metadata))))

(defun bndos-task-canvas--reset (snapshot)
  (dolist (name (hash-table-keys bndos-task-canvas--document))
    (bndos-task-canvas--clear name))
  (maphash (lambda (name entries)
             (unless (seq-empty-p entries)
               (bndos-task-canvas--make-section name)
               (puthash name (append entries nil) bndos-task-canvas--document)
               (seq-do (lambda (entry) (bndos-task-canvas--show name entry)) entries)))
           (gethash "canvases" snapshot))
  (bndos-task-canvas--render-sections)
  (setq bndos-task-canvas--cursor (gethash "cursor" snapshot)
        bndos-task-canvas--state (gethash "state" snapshot)
        bndos-task-canvas--updated-at (gethash "canvas_updated_at" snapshot))
  (bndos-task-canvas--render-status))

(defun bndos-task-canvas--stop ()
  (when bndos-task-canvas--retry (cancel-timer bndos-task-canvas--retry))
  (let ((stream bndos-task-canvas--stream))
    (setq bndos-task-canvas--stream nil bndos-task-canvas--retry nil)
    (when (and stream (process-live-p stream)) (delete-process stream))))

(defun bndos-task-canvas--disconnected (buffer process)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq process bndos-task-canvas--stream)
        (setq bndos-task-canvas--stream nil)
        (bndos-task-canvas--status "Reconnecting to Scindo…")
        (setq bndos-task-canvas--retry
              (run-at-time 1 nil (lambda ()
                                   (when (buffer-live-p buffer)
                                     (with-current-buffer buffer
                                       (setq bndos-task-canvas--retry nil)
                                       (bndos-task-canvas--follow))))))))))

(defun bndos-task-canvas--follow ()
  (let ((buffer (current-buffer)))
    (condition-case err
        (progn
          (setq bndos-task-canvas--stream
                (bndos-task-api-follow
                 (bndos-task-canvas--path (format "/events?after=%d" bndos-task-canvas--cursor))
                 (lambda (event)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer (bndos-task-canvas--event event))))
                 (lambda (process) (bndos-task-canvas--disconnected buffer process))
                 t))
          (bndos-task-canvas--status nil))
      (error (bndos-task-canvas--status (error-message-string err))))))

(defun bndos-task-canvas-refresh ()
  "Reload this canvas from Scindo and resume following its journal."
  (interactive)
  (bndos-task-canvas--stop)
  (bndos-task-canvas--status "Loading Scindo canvas…")
  (let ((buffer (current-buffer))
        (request (setq bndos-task-canvas--snapshot (cons nil nil))))
    (condition-case err
        (bndos-task-api-request
         "GET" (bndos-task-canvas--path "/canvases") nil :native t
         :callback
         (lambda (value problem)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (when (eq request bndos-task-canvas--snapshot)
                 (if problem
                     (bndos-task-canvas--status problem)
                   (bndos-task-canvas--reset value)
                   (bndos-task-canvas--follow)))))))
      (error (bndos-task-canvas--status (error-message-string err))))))

(defun bndos-task-canvas--choices (items label)
  (seq-map (lambda (item)
             (let ((id (gethash "id" item)))
               (cons (format "%s [%s]" (funcall label item) id) id)))
           items))

(defun bndos-task-canvas--pick-many (prompt choices minimum &optional all)
  "Read distinct CHOICES in order. Require MINIMUM choices, or ALL."
  (let (selected done)
    (while (and choices (not done))
      (let* ((done-option (when (and (not all) (>= (length selected) minimum)) "Done"))
             (choice (completing-read prompt (append choices (when done-option '(("Done"))))
                                      nil t nil nil done-option)))
        (cond ((and done-option (equal choice done-option)) (setq done t))
              ((assoc choice choices)
               (push (cdr (assoc choice choices)) selected)
               (setq choices (assoc-delete-all choice choices)))
              (t (user-error "Choose an option")))))
    (vconcat (nreverse selected))))

(defun bndos-task-canvas--read-answer (content)
  (let* ((question (gethash "prompt" content))
         (prompt (concat question " "))
         (kind (gethash "kind" content))
         (choices (bndos-task-canvas--choices
                   (gethash "options" content) (lambda (item) (gethash "label" item)))))
    (pcase kind
      ("choice"
       (if (eq (gethash "multiple" content) t)
           (bndos-task-canvas--pick-many prompt choices 1)
         (or (cdr (assoc (completing-read prompt choices nil t) choices))
             (user-error "Choose an option"))))
      ("rank" (bndos-task-canvas--pick-many prompt choices 0 t))
      ("select_rows"
       (bndos-task-canvas--pick-many
        prompt (bndos-task-canvas--choices
                (gethash "rows" content) (lambda (row) (string-join (gethash "cells" row) " | "))) 0))
      ((or "confirm" "approve_plan" "accept_diff") (if (yes-or-no-p question) t :false))
      ("form"
       (let ((answer (make-hash-table :test #'equal)))
         (seq-doseq (field (gethash "fields" content))
           (let* ((label (gethash "label" field))
                  (required (eq (gethash "required" field) t))
                  (field-prompt (format "%s%s: " label (if required " (required)" "")))
                  (value (read-string field-prompt)))
             (while (and required (string-blank-p value))
               (setq value (read-string field-prompt)))
             (puthash (gethash "id" field) value answer)))
         answer))
      (_ (user-error "Unsupported Scindo question: %s" kind)))))

(defun bndos-task-canvas--answer (id _submit _key)
  "Handle the local Agent UI button for Scindo question ID."
  (let* ((buffer (current-buffer))
         (entry (cdr (bndos-task-canvas--find-question id))))
    (unless (and (bndos-task-canvas--pending-question-p entry)
                 (not (gethash id bndos-task-canvas--submitting)))
      (user-error "Scindo question is no longer available"))
    (let ((answer (bndos-task-canvas--read-answer (gethash "content" (gethash "component" entry)))))
      ;; The stream can resolve the question while the minibuffer is open.
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((current (cdr (bndos-task-canvas--find-question id))))
            (unless (and (bndos-task-canvas--pending-question-p current)
                         (not (gethash id bndos-task-canvas--submitting)))
              (user-error "Scindo question closed while you were editing")))
          (puthash id t bndos-task-canvas--submitting)
          (condition-case err
              (bndos-task-api-request
               "PUT" (bndos-task-canvas--path (concat "/permissions/" (bndos-task-api-segment id)))
               (list :answer answer)
               :callback
               (lambda (_value problem)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (remhash id bndos-task-canvas--submitting)
                     (when problem
                       (message "%s" problem)
                       (when (string-prefix-p "Scindo HTTP 409:" problem)
                         (bndos-task-canvas-refresh)))))))
            (error
             (remhash id bndos-task-canvas--submitting)
             (signal (car err) (cdr err)))))))))

(defun bndos-task-canvas--kill ()
  (bndos-task-canvas--stop)
  (when bndos-task-canvas--metadata-timer
    (cancel-timer bndos-task-canvas--metadata-timer))
  (remhash bndos-task-canvas--session bndos-task-canvas--buffers))

(defun bndos-task-canvas-buffer (id &optional session task project preview)
  "Return the live buffer for ID, optionally seeded from a dashboard row.
PREVIEW means a new buffer can be reclaimed when it leaves the preview pane."
  (let ((buffer (or (gethash id bndos-task-canvas--buffers)
                    (agent-ui-canvas (concat "Scindo session " id)))))
    (with-current-buffer buffer
      (unless bndos-task-canvas--session
        (puthash id buffer bndos-task-canvas--buffers)
        (setq-local bndos-task-canvas--session id
                    bndos-task-canvas--info session
                    bndos-task-canvas--task task
                    bndos-task-canvas--project project
                    bndos-task-canvas--preview-owned preview
                    bndos-task-canvas--document (make-hash-table :test #'equal)
                    bndos-task-canvas--submitting (make-hash-table :test #'equal)
                    agent-ui-answer-function #'bndos-task-canvas--answer)
        (add-hook 'kill-buffer-hook #'bndos-task-canvas--kill nil t)
        (use-local-map (copy-keymap (current-local-map)))
        (keymap-local-set "g" #'bndos-task-canvas-refresh)
        (keymap-local-set "v" #'bndos-task-canvas-agent)
        (keymap-local-set "R" #'bndos-task-canvas-review)
        (keymap-local-set "D" #'bndos-task-canvas-dashboard)
        (keymap-local-set "q" #'bndos-task-canvas-quit)
        (let ((agent-ui-display-function #'ignore))
          (agent-ui-section buffer ".context" :divider nil))
        (bndos-task-canvas--render-header)
        (bndos-task-canvas-refresh)
        (bndos-task-canvas--get-metadata
         (not (or task (plist-get session :standalone)))))
      (unless preview (setq bndos-task-canvas--preview-owned nil)))
    buffer))

(defun bndos-task-canvas--cwd ()
  (or (plist-get bndos-task-canvas--task :worktree)
      (plist-get bndos-task-canvas--info :cwd)
      (user-error "Session directory is still loading")))

(defun bndos-task-canvas-agent ()
  "Open agent-shell for this canvas's session."
  (interactive)
  (pop-to-buffer (bndos-task-agent-attach bndos-task-canvas--session (bndos-task-canvas--cwd))))

(defun bndos-task-canvas-review ()
  "Open this canvas's task or worktree review."
  (interactive)
  (if-let* ((key (plist-get bndos-task-canvas--task :id)))
      (progn
        (bndos-task-store-remember bndos-task-canvas--task)
        (bndos-task-review-open key :workspace t))
    (let ((default-directory (file-name-as-directory (bndos-task-canvas--cwd))))
      (bndos/task-review-here))))

(defun bndos-task-canvas--reveal-dashboard-row (key id project)
  (let* ((row (seq-find (lambda (row)
                         (if key (equal key (plist-get row :key))
                           (equal id (bndos-task-get row :record :scindo :session_id))))
                       bndos-task--rows))
         (repo (or (bndos-task-get row :record :repo :main-path)
                   (and project (file-name-as-directory project))))
         (root (magit-section-ident magit-root-section))
         (project-id (cons (cons 'bndos-project repo) root)))
    (when (and (plist-get row :earlier)
               (magit-get-section (cons '(bndos-quiet) root))
               (not (magit-get-section project-id))
               (not (member repo bndos-task--open-quiet-projects)))
      (bndos-task--toggle-quiet-project repo))
    (let ((group (or (magit-get-section project-id)
                     (magit-get-section (cons '(bndos-sessions) root)))))
      ;; Folded groups have no row text until they are expanded and painted.
      (when (and group (oref group hidden))
        (magit-section-show group)
        (bndos-task--print)))
    (when (plist-get row :earlier)
      (when-let* ((earlier (magit-get-section (cons (cons 'bndos-earlier repo) project-id)))
                  ((oref earlier hidden)))
        (magit-section-show earlier)
        (bndos-task--print)))
    (or (and row (bndos-task--heading-position (plist-get row :key)))
        (bndos-task--heading-position id 'bndos-task-session-id))))

(defun bndos-task-canvas-dashboard ()
  "Visit this canvas's row in the dashboard."
  (interactive)
  (let* ((key (plist-get bndos-task-canvas--task :id))
         (id bndos-task-canvas--session)
         (project bndos-task-canvas--project)
         (source (window-parameter (selected-window) 'bndos-task-canvas-source))
         (find-row (lambda ()
                     (or (and key (bndos-task--heading-position key))
                         (bndos-task--heading-position id 'bndos-task-bound-session-id)
                         (bndos-task--heading-position id 'bndos-task-session-id))))
         (existing (seq-find (lambda (buffer)
                               (and buffer (with-current-buffer buffer (funcall find-row))))
                             (cons (and (window-live-p source) (window-buffer source))
                                   (bndos-task--dashboard-buffers)))))
    (cond
     (existing
      (if-let* ((window (get-buffer-window existing)))
          (select-window window)
        (pop-to-buffer existing)))
     (t
      (when (window-parameter (selected-window) 'window-side)
        (select-window (frame-first-window)))
      (bndos/task-dashboard-all)
      (setq-local bndos-task--filter-project nil
                  bndos-task--hide-gone nil)
      (setq bndos-task--sessions (bndos-task-api-request "GET" "/v1/sessions"))
      (let ((snapshot (bndos-task-api-request "GET" "/v1/dashboard" nil :native t)))
        (bndos-task-dashboard-accept-snapshot
         (if (vectorp snapshot) (bndos-task-dashboard-data-plist snapshot) snapshot)))
      (bndos-task--flush-view)))
    (goto-char (or (funcall find-row)
                   (bndos-task-canvas--reveal-dashboard-row key id project)
                   (user-error "Session row is unavailable")))
    (let ((section (magit-current-section)) parents)
      (while (setq section (and section (oref section parent)))
        (push section parents))
      (mapc #'magit-section-show parents))))

(defvar-local bndos-task-canvas--preview-window nil)
(defvar-local bndos-task-canvas--preview-buffer nil)
(defvar-local bndos-task-canvas--preview-timer nil)
(defvar-local bndos-task-canvas--preview-target nil)

(defun bndos-task-canvas--release-preview (buffer)
  (when (and (buffer-live-p buffer)
             (buffer-local-value 'bndos-task-canvas--preview-owned buffer)
             (not (get-buffer-window buffer t)))
    (kill-buffer buffer)))

(defun bndos-task-canvas--close-preview ()
  (when bndos-task-canvas--preview-timer
    (cancel-timer bndos-task-canvas--preview-timer))
  (when (and (window-live-p bndos-task-canvas--preview-window)
             (eq (window-parameter bndos-task-canvas--preview-window 'bndos-task-canvas-owner)
                 (current-buffer)))
    (delete-window bndos-task-canvas--preview-window))
  (bndos-task-canvas--release-preview bndos-task-canvas--preview-buffer)
  (setq bndos-task-canvas--preview-window nil
        bndos-task-canvas--preview-buffer nil
        bndos-task-canvas--preview-timer nil
        bndos-task-canvas--preview-target nil)
  (remove-hook 'bndos-task-dashboard-render-hook #'bndos-task-canvas--schedule-preview t)
  (remove-hook 'post-command-hook #'bndos-task-canvas--schedule-preview t))

(defun bndos-task-canvas--preview-selection (source)
  (let* ((session (bndos-task--session-at-point))
         (id (plist-get session :id))
         (key (bndos-task--key-at-point-or-nil))
         (project (or bndos-task--project (bndos-task--project-at-point)
                      (and session (bndos-task-canvas--project-for
                                    session (bndos-task-dashboard-data-groups bndos-task--snapshot)))))
         (buffer (if id
                     (bndos-task-canvas-buffer id session (and key (bndos-task-store-peek key)) project t)
                   (get-buffer-create " *Scindo canvas preview*")))
         (previous bndos-task-canvas--preview-buffer)
         (other (get-window-with-predicate
                 (lambda (window) (window-parameter window 'bndos-task-canvas-owner))
                 nil (window-frame source)))
         (other-buffer (and other (window-buffer other)))
         (window (with-selected-window source
                   (display-buffer-in-side-window
                    buffer '((side . right) (slot . 1) (window-width . 0.42))))))
    (unless id
      (with-current-buffer buffer
        (unless (derived-mode-p 'special-mode)
          (insert "Select a session row to preview its canvas.")
          (special-mode))))
    (when (window-live-p window)
      (set-window-parameter window 'bndos-task-canvas-source source)
      (set-window-parameter window 'bndos-task-canvas-owner (current-buffer))
      (setq bndos-task-canvas--preview-window window
            bndos-task-canvas--preview-buffer buffer))
    (unless (eq other-buffer buffer) (bndos-task-canvas--release-preview other-buffer))
    (unless (eq previous buffer) (bndos-task-canvas--release-preview previous))))

(defun bndos-task-canvas--preview-source ()
  (when-let* ((preview bndos-task-canvas--preview-window)
              ((window-live-p preview))
              ((eq (window-parameter preview 'bndos-task-canvas-owner) (current-buffer)))
              (source (window-parameter preview 'bndos-task-canvas-source))
              ((window-live-p source))
              ((eq (window-buffer source) (current-buffer))))
    source))

(defun bndos-task-canvas--previewing-p (id)
  (equal id (buffer-local-value 'bndos-task-canvas--session
                                (window-buffer bndos-task-canvas--preview-window))))

(defun bndos-task-canvas--schedule-preview ()
  (if-let* ((source (bndos-task-canvas--preview-source)))
      (save-excursion
        (goto-char (window-point source))
        (let ((id (plist-get (bndos-task--session-at-point) :id)))
          ;; An unchanged selection leaves both the canvas and its timer alone.
          (unless (and bndos-task-canvas--preview-timer
                       (equal id bndos-task-canvas--preview-target))
            (when bndos-task-canvas--preview-timer
              (cancel-timer bndos-task-canvas--preview-timer)
              (setq bndos-task-canvas--preview-timer nil))
            (unless (bndos-task-canvas--previewing-p id)
              (setq bndos-task-canvas--preview-target id
                    bndos-task-canvas--preview-timer
                    (run-at-time 0.12 nil #'bndos-task-canvas--follow-preview (current-buffer)))))))
    (bndos-task-canvas--close-preview)))

(defun bndos-task-canvas--follow-preview (dashboard)
  (when (buffer-live-p dashboard)
    (with-current-buffer dashboard
      (setq bndos-task-canvas--preview-timer nil)
      (if-let* ((source (bndos-task-canvas--preview-source)))
          (save-excursion
            (goto-char (window-point source))
            (let ((id (plist-get (bndos-task--session-at-point) :id)))
              (unless (bndos-task-canvas--previewing-p id)
                (if (or (bndos-task--input-busy-p)
                        (not (equal id bndos-task-canvas--preview-target)))
                    (bndos-task-canvas--schedule-preview)
                  (bndos-task-canvas--preview-selection source)))))
        (bndos-task-canvas--close-preview)))))

(defun bndos-task-canvas-preview ()
  "Show a canvas beside this dashboard and follow the selected row."
  (unless (plist-get (bndos-task--session-at-point) :id)
    (user-error "No session on this line"))
  (bndos-task-canvas--preview-selection (selected-window))
  (add-hook 'post-command-hook #'bndos-task-canvas--schedule-preview nil t)
  (add-hook 'bndos-task-dashboard-render-hook #'bndos-task-canvas--schedule-preview nil t)
  (add-hook 'kill-buffer-hook #'bndos-task-canvas--close-preview nil t)
  (add-hook 'change-major-mode-hook #'bndos-task-canvas--close-preview nil t))

(defun bndos-task-canvas-quit ()
  "Close the canvas preview or quit this canvas window."
  (interactive)
  (if-let* ((source (window-parameter (selected-window) 'bndos-task-canvas-source))
            ((window-live-p source)))
      (with-current-buffer (window-buffer source) (bndos-task-canvas--close-preview))
    (agent-ui-quit)))

;;;###autoload
(defun bndos/task-canvas (id)
  "Open the live canvas for Scindo session ID."
  (interactive
   (list (completing-read "Scindo session: "
                          (mapcar (lambda (session) (plist-get session :id))
                                  (bndos-task-api-request "GET" "/v1/sessions"))
                          nil t)))
  (pop-to-buffer (bndos-task-canvas-buffer id)))

(provide 'bndos-task-canvas)
;;; bndos-task-canvas.el ends here
