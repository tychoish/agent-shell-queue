;;; agent-shell-queue-db.el --- SQLite backend for agent-shell-queue -*- lexical-binding: t -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Keywords: tools, agent-shell
;; Version: 0.1.0
;; URL: https://github.com/tychoish/agent-shell-queue
;; Package-Requires: ((emacs "29.1"))
;; This file is not part of GNU Emacs

;;; Commentary:
;; Provides a SQLite persistence backend for agent-shell-queue.
;;
;; Activation:
;;   (require 'agent-shell-queue-db)
;;   (agent-shell-queue-db-enable)
;;
;; This replaces the default file-based save/load with direct SQLite I/O.
;; All other queue operations (dispatch, capture, reload, etc.) are unchanged.
;;
;; The schema stores one row per queue item with an explicit position column
;; to preserve intra-bucket ordering.  All items, regardless of status, are
;; persisted — matching the plain-file backend semantics.
;;
;; Requires Emacs 29+ (built-in sqlite support).

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'agent-shell-queue-core)
(require 'agent-shell-queue-persistence)


;;; SQLite Storage Backend

(defvar agent-shell-queue-db-file nil
  "Path to the SQLite database file used by the queue DB backend.
When nil, the path is derived from `user-emacs-directory' as
\"agent-shell-queue.db\".  Set before calling `agent-shell-queue-db-enable'
to store the database at a custom location.")

(defvar agent-shell-queue-db--connection nil
  "Live sqlite connection object, or nil when not open.")

(defvar agent-shell-queue-db--saved-state-file-function nil
  "Saved value of `agent-shell-queue-state-file-function' before DB enable.")

(defvar agent-shell-queue-db--saved-save-function nil
  "Saved value of `agent-shell-queue-save-function' before DB enable.")

(defvar agent-shell-queue-db--saved-load-function nil
  "Saved value of `agent-shell-queue-load-function' before DB enable.")

;; Schema

(defconst agent-shell-queue-db--create-items
  "CREATE TABLE IF NOT EXISTS items (
     id         TEXT    PRIMARY KEY NOT NULL,
     bucket     TEXT    NOT NULL,
     prompt     TEXT    NOT NULL,
     status     TEXT    NOT NULL DEFAULT 'active',
     kind       TEXT    NOT NULL DEFAULT 'prompt',
     background INTEGER NOT NULL DEFAULT 0,
     created    REAL,
     dispatched REAL,
     completed  REAL,
     response   TEXT,
     position   INTEGER NOT NULL DEFAULT 0,
     executor   TEXT,
     proposal   TEXT,
     directory  TEXT,
     dependencies TEXT,
     shell_spec TEXT
   )"
  "DDL for the items table.")

(defconst agent-shell-queue-db--migrate-add-executor
  "ALTER TABLE items ADD COLUMN executor TEXT"
  "DDL to add the executor column to existing databases that predate it.")

(defconst agent-shell-queue-db--insert-item
  "INSERT OR REPLACE INTO items
     (id, bucket, prompt, status, kind, background,
      created, dispatched, completed, response, position, executor, proposal, directory,
      dependencies, shell_spec)
   VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
  "Parameterized INSERT for a single queue item.")

(defconst agent-shell-queue-db--create-sessions
  "CREATE TABLE IF NOT EXISTS sessions (
     buffer_name TEXT PRIMARY KEY,
     session_id TEXT,
     agent_id TEXT,
     cwd TEXT,
     plan_id TEXT,
     task_id TEXT,
     queue_item_id TEXT,
     updated_at REAL
   )"
  "DDL for the sessions table.")

(defconst agent-shell-queue-db--select-items
  "SELECT id, bucket, prompt, status, kind, background,
          created, dispatched, completed, response, executor, proposal, directory,
          dependencies, shell_spec
   FROM items
   ORDER BY bucket, position"
  "SELECT to reconstruct the full items alist on load.")

;; Connection management

(defun agent-shell-queue-db--default-file ()
  "Return the default SQLite database file path."
  (expand-file-name "agent-shell-queue.db" user-emacs-directory))

(defun agent-shell-queue-db--file ()
  "Return the database file path to use."
  (or agent-shell-queue-db-file (agent-shell-queue-db--default-file)))

(defun agent-shell-queue-db--init-schema (conn)
  "Initialize tables and column migrations on SQLite connection CONN."
  (sqlite-execute conn agent-shell-queue-db--create-items)
  ;; Migrate existing databases that predate the executor column.
  (condition-case nil
      (sqlite-execute conn agent-shell-queue-db--migrate-add-executor)
    (error nil))
  (seq-do (lambda (column)
            (unless (seq-some (lambda (row) (equal column (nth 1 row)))
                              (sqlite-select conn "PRAGMA table_info(items)"))
              (sqlite-execute conn (format "ALTER TABLE items ADD COLUMN %s TEXT" column))))
          '("proposal" "directory" "dependencies" "shell_spec"))
  (sqlite-execute conn agent-shell-queue-db--create-sessions))

(defun agent-shell-queue-db--ensure-connection ()
  "Return the open sqlite connection, opening and initialising it if necessary."
  (unless (fboundp 'sqlite-open)
    (error "Agent-shell-queue-db requires Emacs 29+ (built-in sqlite support)"))
  (when (or (null agent-shell-queue-db--connection)
            (not (sqlitep agent-shell-queue-db--connection)))
    (let ((file (agent-shell-queue-db--file)))
      (make-directory (file-name-directory file) t)
      (setq agent-shell-queue-db--connection (sqlite-open file))
      (sqlite-execute agent-shell-queue-db--connection
                      "PRAGMA journal_mode = WAL")
      (sqlite-execute agent-shell-queue-db--connection
                      "PRAGMA busy_timeout = 5000")
      (agent-shell-queue-db--init-schema agent-shell-queue-db--connection)))
  agent-shell-queue-db--connection)

(defun agent-shell-queue-db--close ()
  "Close the SQLite connection if open."
  (when (and agent-shell-queue-db--connection
             (sqlitep agent-shell-queue-db--connection))
    (sqlite-close agent-shell-queue-db--connection))
  (setq agent-shell-queue-db--connection nil))

;; Save

(defun agent-shell-queue-db--save ()
  "Persist all queue items to SQLite.
Called as `agent-shell-queue-save-function' when the DB backend is active."
  (let ((conn (agent-shell-queue-db--ensure-connection)))
    (condition-case err
        (progn
          (sqlite-execute conn "BEGIN TRANSACTION")
          (sqlite-execute conn "DELETE FROM items")
          (seq-do (lambda (pair)
                    (let ((pos 0))
                      (seq-do (lambda (item)
                                (sqlite-execute
                                 conn
                                 agent-shell-queue-db--insert-item
                                 (list (agent-shell-queue-item-id item)
                                       (car pair)
                                       (agent-shell-queue-item-args item)
                                       (symbol-name (agent-shell-queue-item-status item))
                                       (symbol-name (or (agent-shell-queue-item-kind item) 'prompt))
                                       (if (agent-shell-queue-item-background item) 1 0)
                                       (agent-shell-queue-item-created item)
                                       (agent-shell-queue-item-dispatched item)
                                       (agent-shell-queue-item-completed item)
                                       (agent-shell-queue-item-response item)
                                       pos
                                       (agent-shell-queue--executor-name (agent-shell-queue-item-executor item))
                                       (agent-shell-queue-item-proposal item)
                                       (agent-shell-queue-item-directory item)
                                       (when-let* ((deps (agent-shell-queue-item-dependencies item)))
                                         (prin1-to-string deps))
                                       (when-let* ((spec (agent-shell-queue-item-shell-spec item)))
                                         (prin1-to-string spec))))
                                (setq pos (1+ pos)))
                              (cdr pair))))
                  agent-shell-queue--items)
          (sqlite-execute conn "COMMIT"))
      (error
       (ignore-errors (sqlite-execute conn "ROLLBACK"))
       (error "Agent-shell-queue-db: save failed: %s" err))))
  (setq agent-shell-queue--last-flush-time (float-time))
  (when (bound-and-true-p agent-shell-queue-auto-flush-interval)
    (setq agent-shell-queue--next-flush-time
          (time-add (current-time)
                    (seconds-to-time agent-shell-queue-auto-flush-interval)))))

;; Load

(defun agent-shell-queue-db--load ()
  "Populate `agent-shell-queue--items' from the SQLite database.
Called as `agent-shell-queue-load-function' when the DB backend is active."
  (let ((conn (agent-shell-queue-db--ensure-connection))
        (result nil))
    (seq-do (lambda (row)
              (cl-destructuring-bind
                  (id bucket prompt status-str kind-str bg created dispatched completed
                      response executor-name proposal directory dependencies-str shell-spec-str)
                  row
                (let* ((status (condition-case nil (intern (or status-str "active")) (error 'active)))
                       (kind   (condition-case nil (intern (or kind-str "prompt"))   (error 'prompt)))
                       (deps   (when (and dependencies-str (not (string-empty-p dependencies-str)))
                                 (car (read-from-string dependencies-str))))
                       (spec   (when (and shell-spec-str (not (string-empty-p shell-spec-str)))
                                 (car (read-from-string shell-spec-str))))
                       (item   (agent-shell-queue-item--make
                                :id id
                                :args prompt
                                :status status
                                :kind kind
                                :background (eql bg 1)
                                :created created
                                :dispatched dispatched
                                :completed completed
                                :response response
                                :proposal proposal
                                :directory directory
                                :dependencies deps
                                :shell-spec spec
                                :executor (agent-shell-queue--executor-from-plist executor-name)))
                       (pair (assoc bucket result)))
                  (if pair
                      (setcdr pair (append (cdr pair) (list item)))
                    (setq result (append result (list (list bucket item))))))))
            (sqlite-select conn agent-shell-queue-db--select-items))
    (when (and (boundp 'agent-shell-queue--store) agent-shell-queue--store)
      (setf (agent-shell-queue-store-items agent-shell-queue--store) result))
    (setq agent-shell-queue--items result)))

;; Enable / disable

;;;###autoload
(defun agent-shell-queue-db-enable (&optional db-file)
  "Activate the SQLite persistence backend for agent-shell-queue.
When DB-FILE is non-nil, use it as the database path; otherwise the default
path under `user-emacs-directory' is used (see `agent-shell-queue-db-file').
Sets `agent-shell-queue-save-function', `agent-shell-queue-load-function',
and `agent-shell-queue-state-file-function' to SQLite-aware variants.
Saves the previous values so `agent-shell-queue-db-disable' can restore them."
  (interactive (list (when current-prefix-arg
                       (read-file-name "SQLite database file: " user-emacs-directory
                                       nil nil "agent-shell-queue.db"))))
  (unless (fboundp 'sqlite-open)
    (error "Agent-shell-queue-db requires Emacs 29+ (built-in sqlite support)"))
  (when db-file
    (setq agent-shell-queue-db-file db-file))
  (setq agent-shell-queue-db--saved-state-file-function
        agent-shell-queue-state-file-function
        agent-shell-queue-db--saved-save-function
        agent-shell-queue-save-function
        agent-shell-queue-db--saved-load-function
        agent-shell-queue-load-function)
  (setq agent-shell-queue-state-file-function #'agent-shell-queue-db--file
        agent-shell-queue-save-function       #'agent-shell-queue-db--save
        agent-shell-queue-load-function       #'agent-shell-queue-db--load)
  (agent-shell-queue-db--ensure-connection)
  (message "agent-shell-queue: SQLite backend enabled — %s"
           (agent-shell-queue-db--file)))

;;;###autoload
(defun agent-shell-queue-db-disable ()
  "Deactivate the SQLite backend and revert to the previous persistence settings.
Closes the database connection."
  (interactive)
  (setq agent-shell-queue-state-file-function
        (or agent-shell-queue-db--saved-state-file-function
            #'agent-shell-queue--default-state-file)
        agent-shell-queue-save-function
        agent-shell-queue-db--saved-save-function
        agent-shell-queue-load-function
        agent-shell-queue-db--saved-load-function)
  (agent-shell-queue-db--close)
  (message "agent-shell-queue: SQLite backend disabled"))

;; Show state

;;;###autoload
(defun agent-shell-queue-db-show-state ()
  "Display the SQLite database contents in a read-only popup buffer.
Shows per-bucket item counts and a tabular dump of all persisted rows."
  (interactive)
  (let* ((conn (agent-shell-queue-db--ensure-connection))
         (counts (sqlite-select
                  conn
                  "SELECT bucket, status, count(*) FROM items GROUP BY bucket, status ORDER BY bucket, status"))
         (rows (sqlite-select conn agent-shell-queue-db--select-items))
         (buf (get-buffer-create "*agent-shell-queue-db*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "SQLite database: %s\n" (agent-shell-queue-db--file)))
        (insert (format "Items stored:    %d\n\n" (length rows)))
        (when counts
          (insert "Bucket summary:\n")
          (seq-do (lambda (row)
                    (insert (format "  %-40s %-10s %d\n" (nth 0 row) (nth 1 row) (nth 2 row))))
                  counts)
          (insert "\n"))
        (when rows
          (let ((sep (make-string 100 ?─)))
            (insert (format "%-8s %-30s %-10s %-8s %-6s %s\n"
                            "ID" "Bucket" "Status" "Kind" "BG" "Prompt"))
            (insert sep "\n")
            (seq-do (lambda (row)
                      (cl-destructuring-bind
                          (id bucket prompt status-str kind-str bg _created
                              _dispatched _completed _response _executor _proposal _directory
                              _dependencies _shell-spec)
                          row
                        (insert (format "%-8s %-30s %-10s %-8s %-6s %s\n"
                                        id
                                        (truncate-string-to-width bucket 30 nil nil "…")
                                        status-str kind-str
                                        (if (eql bg 1) "yes" "no")
                                        (truncate-string-to-width prompt 40 nil nil "…")))))
                    rows)))
        (goto-char (point-min)))
      (setq buffer-read-only t)
      (setq-local revert-buffer-function
                  (lambda (_ignore-auto _noconfirm)
                    (let ((inhibit-read-only t))
                      (call-interactively #'agent-shell-queue-db-show-state))))
      (read-only-mode 1))
    (pop-to-buffer buf)))

;; Export

;;;###autoload
(defun agent-shell-queue-db-export ()
  "Export current queue items from SQLite to a YAML buffer.
Loads current state from the DB then delegates to `agent-shell-queue-export'."
  (interactive)
  (unless (fboundp 'yaml-encode)
    (error "Agent-shell-queue-db-export requires the `yaml' package"))
  (agent-shell-queue--ensure-loaded)
  (agent-shell-queue-export))

;; Import

;;;###autoload
(defun agent-shell-queue-db-import (&optional source)
  "Import queue items from YAML into the SQLite database.
SOURCE follows the same convention as `agent-shell-queue-import':
nil or `clipboard' reads from the clipboard; `file' prompts for a file.
After importing, the DB is flushed immediately."
  (interactive (list (if current-prefix-arg 'file 'clipboard)))
  (agent-shell-queue-import source)
  (agent-shell-queue-db--save)
  (message "Agent-shell-queue-db: import complete and flushed to database"))

;; Session persistence CRUD

(defun agent-shell-queue-db-save-session (session &rest args)
  "Insert or replace a session record in the `sessions' table.
SESSION may be a plist/alist (e.g. from
`agent-shell-queue-desktop-extract-metadata') or a leading keyword
followed by alternating key-value ARGS."
  (let* ((data (if (and (keywordp session) args)
                   (cons session args)
                 session))
         (buffer-name (map-elt data :buffer-name))
         (raw-agent (or (map-elt data :agent-id) (map-elt data :identifier)))
         (agent-id (cond
                    ((symbolp raw-agent) (and raw-agent (symbol-name raw-agent)))
                    ((stringp raw-agent) raw-agent))))
    (unless (and (stringp buffer-name) (not (string-empty-p buffer-name)))
      (user-error "Session :buffer-name must be a non-empty string"))
    (sqlite-execute
     (agent-shell-queue-db--ensure-connection)
     "INSERT OR REPLACE INTO sessions
        (buffer_name, session_id, agent_id, cwd, plan_id, task_id, queue_item_id, updated_at)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
     (list buffer-name
           (map-elt data :session-id)
           agent-id
           (map-elt data :cwd)
           (map-elt data :plan-id)
           (map-elt data :task-id)
           (map-elt data :queue-item-id)
           (or (map-elt data :updated-at) (float-time))))))

(defun agent-shell-queue-db-load-sessions (&optional buffer-name)
  "Return persisted session plists from the `sessions' table.
When BUFFER-NAME is non-nil, return only the matching session in a list."
  (let* ((conn (agent-shell-queue-db--ensure-connection))
         (rows (if buffer-name
                   (sqlite-select
                    conn
                    "SELECT buffer_name, session_id, agent_id, cwd, plan_id, task_id, queue_item_id, updated_at
                     FROM sessions WHERE buffer_name = ?"
                    (list buffer-name))
                 (sqlite-select
                  conn
                  "SELECT buffer_name, session_id, agent_id, cwd, plan_id, task_id, queue_item_id, updated_at
                   FROM sessions ORDER BY updated_at DESC, buffer_name ASC"))))
    (seq-map
     (lambda (row)
       (let ((aid (nth 2 row)))
         (list :buffer-name (nth 0 row)
               :session-id (nth 1 row)
               :agent-id (and aid (not (string-empty-p aid)) (intern aid))
               :cwd (nth 3 row)
               :plan-id (nth 4 row)
               :task-id (nth 5 row)
               :queue-item-id (nth 6 row)
               :updated-at (nth 7 row))))
     rows)))

(defun agent-shell-queue-db-delete-session (buffer-name)
  "Delete any persisted session row for BUFFER-NAME from `sessions'."
  (unless (and (stringp buffer-name) (not (string-empty-p buffer-name)))
    (user-error "Session buffer-name must be a non-empty string"))
  (sqlite-execute
   (agent-shell-queue-db--ensure-connection)
   "DELETE FROM sessions WHERE buffer_name = ?"
   (list buffer-name)))

;; Done-log hook (optional: record completed items in a separate DB table)

(defconst agent-shell-queue-db--create-done
  "CREATE TABLE IF NOT EXISTS done_items (
     id         TEXT    NOT NULL,
     bucket     TEXT    NOT NULL,
     prompt     TEXT    NOT NULL,
     kind       TEXT    NOT NULL DEFAULT 'prompt',
     background INTEGER NOT NULL DEFAULT 0,
     created    REAL,
     dispatched REAL,
     completed  REAL,
     archived   REAL    NOT NULL,
     instance   TEXT
   )"
  "DDL for the optional done_items history table.")

(defun agent-shell-queue-db-enable-done-log ()
  "Create the done_items table and register a hook to record completed items.
This supplements (does not replace) `agent-shell-queue-done-log-file'.
Call after `agent-shell-queue-db-enable'."
  (interactive)
  (let ((conn (agent-shell-queue-db--ensure-connection)))
    (sqlite-execute conn agent-shell-queue-db--create-done))
  (add-hook 'agent-shell-queue-item-done-hook #'agent-shell-queue-db--record-done))

(defun agent-shell-queue-db--record-done (buf-name item)
  "Insert BUF-NAME / ITEM into the done_items table."
  (when (and agent-shell-queue-db--connection
             (sqlitep agent-shell-queue-db--connection))
    (condition-case err
        (let* ((conn agent-shell-queue-db--connection)
               (instance (let ((n (bound-and-true-p agent-shell-queue-instance-name)))
                           (if (functionp n) (funcall n) (or n "")))))
          (sqlite-execute
           conn
           "INSERT INTO done_items
              (id, bucket, prompt, kind, background, created, dispatched, completed, archived, instance)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
           (list (agent-shell-queue-item-id item)
                 buf-name
                 (agent-shell-queue-item-args item)
                 (symbol-name (or (agent-shell-queue-item-kind item) 'prompt))
                 (if (agent-shell-queue-item-background item) 1 0)
                 (agent-shell-queue-item-created item)
                 (agent-shell-queue-item-dispatched item)
                 (agent-shell-queue-item-completed item)
                 (float-time)
                 instance)))
      (error (message "Agent-shell-queue-db: done-log write failed: %s" err)))))

(provide 'agent-shell-queue-db)

;;; agent-shell-queue-db.el ends here
