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
     updated_at REAL,
     runtime TEXT,
     runtime_meta TEXT,
     instance_id TEXT,
     target_id TEXT,
     role TEXT,
     parent_session_id TEXT,
     permission_profile TEXT,
     model_id TEXT,
     provider TEXT,
     train_id TEXT,
     status TEXT,
     usage_json TEXT
   )"
  "DDL for the sessions table.")

(defconst agent-shell-queue-db--session-extra-columns
  '("runtime" "runtime_meta" "instance_id" "target_id" "role"
    "parent_session_id" "permission_profile" "model_id" "provider"
    "train_id" "status" "usage_json")
  "Nullable fleet and runtime columns migrated onto existing sessions tables.")

(defconst agent-shell-queue-db--create-fleet-leases
  "CREATE TABLE IF NOT EXISTS fleet_leases (
     resource TEXT PRIMARY KEY NOT NULL,
     train_id TEXT,
     task_id TEXT,
     attempt_id TEXT NOT NULL,
     mode TEXT NOT NULL DEFAULT 'mutating',
     instance_id TEXT,
     pid INTEGER,
     host TEXT,
     target_id TEXT,
     acquired_at REAL,
     heartbeat_at REAL,
     expires_at REAL
   )"
  "DDL for the cross-instance fleet_leases table.")

(defconst agent-shell-queue-db--create-fleet-instances
  "CREATE TABLE IF NOT EXISTS fleet_instances (
     instance_id TEXT PRIMARY KEY NOT NULL,
     role TEXT,
     pid INTEGER,
     host TEXT,
     target_id TEXT,
     mcp_port INTEGER,
     socket_path TEXT,
     status TEXT,
     started_at REAL,
     heartbeat_at REAL
   )"
  "DDL for the cross-instance fleet_instances registry table.")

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
  (sqlite-execute conn agent-shell-queue-db--create-sessions)
  (seq-do (lambda (column)
            (unless (seq-some (lambda (row) (equal column (nth 1 row)))
                              (sqlite-select conn "PRAGMA table_info(sessions)"))
              (sqlite-execute
               conn (format "ALTER TABLE sessions ADD COLUMN %s TEXT" column))))
          agent-shell-queue-db--session-extra-columns)
  (sqlite-execute conn agent-shell-queue-db--create-fleet-leases)
  (sqlite-execute conn agent-shell-queue-db--create-fleet-instances))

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

(defun agent-shell-queue-db--symbol-or-string (val)
  "Convert symbol VAL to string, returning strings as-is or nil."
  (cond
   ((symbolp val) (and val (symbol-name val)))
   ((stringp val) val)))

(defun agent-shell-queue-db--parse-symbol (val)
  "Convert non-empty string VAL to an interned symbol, or nil."
  (cond
   ((symbolp val) val)
   ((and (stringp val) (not (string-empty-p val))) (intern val))))

(defun agent-shell-queue-db--pid-alive-p (pid)
  "Return non-nil when local OS process PID is alive."
  (and (integerp pid)
       (> pid 0)
       (or (= pid (emacs-pid))
           (and (fboundp 'process-attributes)
                (not (null (process-attributes pid))))
           (and (file-directory-p "/proc")
                (file-exists-p (format "/proc/%d" pid)))
           (and (not (file-directory-p "/proc"))
                (fboundp 'signal-process)
                (eq 0 (ignore-errors (signal-process pid 0)))))))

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
         (agent-id (agent-shell-queue-db--symbol-or-string raw-agent))
         (runtime (or (agent-shell-queue-db--symbol-or-string
                       (map-elt data :runtime))
                      "agent-shell"))
         (runtime-meta (when-let* ((rm (map-elt data :runtime-meta)))
                         (if (stringp rm) rm (prin1-to-string rm))))
         (role (agent-shell-queue-db--symbol-or-string (map-elt data :role)))
         (profile (agent-shell-queue-db--symbol-or-string
                   (map-elt data :permission-profile)))
         (status (agent-shell-queue-db--symbol-or-string (map-elt data :status)))
         (usage-raw (map-elt data :usage))
         (usage-str (or (map-elt data :usage-json)
                        (when usage-raw (prin1-to-string usage-raw)))))
    (unless (and (stringp buffer-name) (not (string-empty-p buffer-name)))
      (user-error "Session :buffer-name must be a non-empty string"))
    (sqlite-execute
     (agent-shell-queue-db--ensure-connection)
     "INSERT OR REPLACE INTO sessions
        (buffer_name, session_id, agent_id, cwd, plan_id, task_id,
         queue_item_id, updated_at, runtime, runtime_meta, instance_id,
         target_id, role, parent_session_id, permission_profile,
         model_id, provider, train_id, status, usage_json)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
     (list buffer-name
           (map-elt data :session-id)
           agent-id
           (map-elt data :cwd)
           (map-elt data :plan-id)
           (map-elt data :task-id)
           (map-elt data :queue-item-id)
           (or (map-elt data :updated-at) (float-time))
           runtime
           runtime-meta
           (map-elt data :instance-id)
           (map-elt data :target-id)
           role
           (map-elt data :parent-session-id)
           profile
           (map-elt data :model-id)
           (map-elt data :provider)
           (map-elt data :train-id)
           status
           usage-str))))

(defun agent-shell-queue-db--decode-sexp-field (raw)
  "Decode serialized Elisp string RAW, or return nil if empty."
  (when (and (stringp raw) (not (string-empty-p raw)))
    (ignore-errors (car (read-from-string raw)))))

(defun agent-shell-queue-db--row-to-session (row)
  "Convert a `sessions' SELECT ROW into a normalized session plist."
  (let ((aid (nth 2 row))
        (rt (nth 8 row)))
    (list :buffer-name (nth 0 row)
          :session-id (nth 1 row)
          :agent-id (agent-shell-queue-db--parse-symbol aid)
          :cwd (nth 3 row)
          :plan-id (nth 4 row)
          :task-id (nth 5 row)
          :queue-item-id (nth 6 row)
          :updated-at (nth 7 row)
          :runtime (or (agent-shell-queue-db--parse-symbol rt) 'agent-shell)
          :runtime-meta (agent-shell-queue-db--decode-sexp-field (nth 9 row))
          :instance-id (nth 10 row)
          :target-id (nth 11 row)
          :role (agent-shell-queue-db--parse-symbol (nth 12 row))
          :parent-session-id (nth 13 row)
          :permission-profile (agent-shell-queue-db--parse-symbol (nth 14 row))
          :model-id (nth 15 row)
          :provider (nth 16 row)
          :train-id (nth 17 row)
          :status (agent-shell-queue-db--parse-symbol (nth 18 row))
          :usage (agent-shell-queue-db--decode-sexp-field (nth 19 row)))))

(defun agent-shell-queue-db-load-sessions (&optional buffer-name)
  "Return persisted session plists from the `sessions' table.
When BUFFER-NAME is non-nil, return only the matching session in a list."
  (let* ((conn (agent-shell-queue-db--ensure-connection))
         (cols (concat "buffer_name, session_id, agent_id, cwd, plan_id, "
                       "task_id, queue_item_id, updated_at, runtime, "
                       "runtime_meta, instance_id, target_id, role, "
                       "parent_session_id, permission_profile, model_id, "
                       "provider, train_id, status, usage_json"))
         (rows (if buffer-name
                   (sqlite-select
                    conn
                    (format "SELECT %s FROM sessions WHERE buffer_name = ?" cols)
                    (list buffer-name))
                 (sqlite-select
                  conn
                  (format (concat "SELECT %s FROM sessions "
                                  "ORDER BY updated_at DESC, buffer_name ASC")
                          cols)))))
    (seq-map #'agent-shell-queue-db--row-to-session rows)))

(defun agent-shell-queue-db-delete-session (buffer-name)
  "Delete any persisted session row for BUFFER-NAME from `sessions'."
  (unless (and (stringp buffer-name) (not (string-empty-p buffer-name)))
    (user-error "Session buffer-name must be a non-empty string"))
  (sqlite-execute
   (agent-shell-queue-db--ensure-connection)
   "DELETE FROM sessions WHERE buffer_name = ?"
   (list buffer-name)))

;; Cross-instance fleet leases (SQLite WAL atomic transactions)

(defun agent-shell-queue-db--row-to-lease (row)
  "Convert a `fleet_leases' SELECT ROW into a lease plist."
  (list :resource (nth 0 row)
        :train-id (nth 1 row)
        :task-id (nth 2 row)
        :attempt-id (nth 3 row)
        :mode (agent-shell-queue-db--parse-symbol (nth 4 row))
        :instance-id (nth 5 row)
        :pid (nth 6 row)
        :host (nth 7 row)
        :target-id (nth 8 row)
        :acquired-at (nth 9 row)
        :heartbeat-at (nth 10 row)
        :expires-at (nth 11 row)))

(defun agent-shell-queue-db--lease-stale-p (lease now host liveness-fn)
  "Return non-nil when LEASE is expired or its owning local PID is dead."
  (let* ((expires (plist-get lease :expires-at))
         (pid (plist-get lease :pid))
         (lhost (plist-get lease :host))
         (check (or liveness-fn #'agent-shell-queue-db--pid-alive-p)))
    (or (and (numberp expires) (<= expires now))
        (and (equal lhost host)
             (integerp pid)
             (> pid 0)
             (not (funcall check pid))))))

(cl-defun agent-shell-queue-db-acquire-lease
    (&key resource train-id task-id attempt-id (mode 'mutating)
          instance-id pid target-id now (ttl 120) host liveness-fn)
  "Atomically acquire or renew RESOURCE lease for ATTEMPT-ID in SQLite WAL.
Reclaims expired leases or leases whose owning local PID is no longer alive.
Returns plist (:granted BOOL :reclaimed BOOL :renewed BOOL :holder PLIST)."
  (let* ((conn (agent-shell-queue-db--ensure-connection))
         (canon (if (and (stringp resource) (file-name-absolute-p resource))
                    (directory-file-name (expand-file-name resource))
                  resource))
         (ts (or now (float-time)))
         (exp (+ ts ttl))
         (eff-host (or host (system-name)))
         (eff-pid (or pid (emacs-pid)))
         (mode-str (agent-shell-queue-db--symbol-or-string mode)))
    (condition-case err
        (progn
          (sqlite-execute conn "BEGIN IMMEDIATE")
          (let* ((row (car (sqlite-select
                            conn
                            (concat "SELECT resource, train_id, task_id, "
                                    "attempt_id, mode, instance_id, pid, host, "
                                    "target_id, acquired_at, heartbeat_at, "
                                    "expires_at FROM fleet_leases "
                                    "WHERE resource = ?")
                            (list canon))))
                 (holder (and row (agent-shell-queue-db--row-to-lease row)))
                 (same-p (and holder
                              (equal (plist-get holder :attempt-id) attempt-id)))
                 (stale-p (and holder
                               (not same-p)
                               (agent-shell-queue-db--lease-stale-p
                                holder ts eff-host liveness-fn))))
            (cond
             ((and holder (not same-p) (not stale-p))
              (sqlite-execute conn "ROLLBACK")
              (list :granted nil :holder holder))
             (t
              (sqlite-execute
               conn
               "INSERT OR REPLACE INTO fleet_leases
                  (resource, train_id, task_id, attempt_id, mode, instance_id,
                   pid, host, target_id, acquired_at, heartbeat_at, expires_at)
                VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
               (list canon train-id task-id attempt-id mode-str instance-id
                     eff-pid eff-host target-id
                     (if same-p (plist-get holder :acquired-at) ts)
                     ts exp))
              (sqlite-execute conn "COMMIT")
              (list :granted t
                    :reclaimed (and stale-p t)
                    :renewed (and same-p t)
                    :resource canon
                    :expires-at exp)))))
      (error
       (ignore-errors (sqlite-execute conn "ROLLBACK"))
       (signal (car err) (cdr err))))))

(cl-defun agent-shell-queue-db-heartbeat-lease
    (resource attempt-id &key now (ttl 120))
  "Refresh heartbeat and expiration for RESOURCE lease held by ATTEMPT-ID.
Returns non-nil when a matching lease was updated."
  (let* ((conn (agent-shell-queue-db--ensure-connection))
         (canon (if (and (stringp resource) (file-name-absolute-p resource))
                    (directory-file-name (expand-file-name resource))
                  resource))
         (ts (or now (float-time)))
         (exp (+ ts ttl))
         (row (sqlite-select
               conn
               "SELECT 1 FROM fleet_leases WHERE resource = ? AND attempt_id = ?"
               (list canon attempt-id))))
    (when row
      (sqlite-execute
       conn
       "UPDATE fleet_leases SET heartbeat_at = ?, expires_at = ?
        WHERE resource = ? AND attempt_id = ?"
       (list ts exp canon attempt-id))
      t)))

(defun agent-shell-queue-db-release-lease (resource attempt-id)
  "Release RESOURCE lease if currently held by ATTEMPT-ID."
  (let* ((conn (agent-shell-queue-db--ensure-connection))
         (canon (if (and (stringp resource) (file-name-absolute-p resource))
                    (directory-file-name (expand-file-name resource))
                  resource))
         (row (sqlite-select
               conn
               "SELECT 1 FROM fleet_leases WHERE resource = ? AND attempt_id = ?"
               (list canon attempt-id))))
    (when row
      (sqlite-execute
       conn
       "DELETE FROM fleet_leases WHERE resource = ? AND attempt_id = ?"
       (list canon attempt-id))
      t)))

(defun agent-shell-queue-db-list-leases ()
  "Return all active rows from `fleet_leases' as plists."
  (let ((rows (sqlite-select
               (agent-shell-queue-db--ensure-connection)
               (concat "SELECT resource, train_id, task_id, attempt_id, mode, "
                       "instance_id, pid, host, target_id, acquired_at, "
                       "heartbeat_at, expires_at FROM fleet_leases "
                       "ORDER BY resource ASC"))))
    (seq-map #'agent-shell-queue-db--row-to-lease rows)))

(cl-defun agent-shell-queue-db-reclaim-stale-leases (&key now host liveness-fn)
  "Delete expired or dead-PID leases from `fleet_leases'.
Returns list of reclaimed lease plists."
  (let* ((conn (agent-shell-queue-db--ensure-connection))
         (ts (or now (float-time)))
         (eff-host (or host (system-name)))
         (reclaimed nil))
    (seq-do
     (lambda (lease)
       (when (agent-shell-queue-db--lease-stale-p lease ts eff-host liveness-fn)
         (sqlite-execute conn "DELETE FROM fleet_leases WHERE resource = ?"
                         (list (plist-get lease :resource)))
         (push lease reclaimed)))
     (agent-shell-queue-db-list-leases))
    (nreverse reclaimed)))

;; Cross-instance fleet instance registry

(cl-defun agent-shell-queue-db-register-instance
    (&key instance-id role pid host target-id mcp-port socket-path
          (status 'active) now)
  "Insert or update an instance record in `fleet_instances'."
  (unless (and (stringp instance-id) (not (string-empty-p instance-id)))
    (user-error "Instance :instance-id must be a non-empty string"))
  (let ((ts (or now (float-time))))
    (sqlite-execute
     (agent-shell-queue-db--ensure-connection)
     "INSERT OR REPLACE INTO fleet_instances
        (instance_id, role, pid, host, target_id, mcp_port,
         socket_path, status, started_at, heartbeat_at)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
     (list instance-id
           (agent-shell-queue-db--symbol-or-string role)
           (or pid (emacs-pid))
           (or host (system-name))
           target-id
           mcp-port
           socket-path
           (agent-shell-queue-db--symbol-or-string status)
           ts ts))
    instance-id))

(defun agent-shell-queue-db-heartbeat-instance (instance-id &optional now status)
  "Update heartbeat timestamp (and optional STATUS) for INSTANCE-ID."
  (let ((ts (or now (float-time)))
        (conn (agent-shell-queue-db--ensure-connection)))
    (if status
        (sqlite-execute
         conn
         "UPDATE fleet_instances SET heartbeat_at = ?, status = ?
          WHERE instance_id = ?"
         (list ts (agent-shell-queue-db--symbol-or-string status) instance-id))
      (sqlite-execute
       conn
       "UPDATE fleet_instances SET heartbeat_at = ? WHERE instance_id = ?"
       (list ts instance-id)))
    t))

(defun agent-shell-queue-db-list-instances ()
  "Return all registered fleet instances as plists."
  (let ((rows (sqlite-select
               (agent-shell-queue-db--ensure-connection)
               (concat "SELECT instance_id, role, pid, host, target_id, "
                       "mcp_port, socket_path, status, started_at, "
                       "heartbeat_at FROM fleet_instances "
                       "ORDER BY instance_id ASC"))))
    (seq-map
     (lambda (row)
       (list :instance-id (nth 0 row)
             :role (agent-shell-queue-db--parse-symbol (nth 1 row))
             :pid (nth 2 row)
             :host (nth 3 row)
             :target-id (nth 4 row)
             :mcp-port (nth 5 row)
             :socket-path (nth 6 row)
             :status (agent-shell-queue-db--parse-symbol (nth 7 row))
             :started-at (nth 8 row)
             :heartbeat-at (nth 9 row)))
     rows)))

(defun agent-shell-queue-db-unregister-instance (instance-id)
  "Remove INSTANCE-ID from `fleet_instances'."
  (sqlite-execute
   (agent-shell-queue-db--ensure-connection)
   "DELETE FROM fleet_instances WHERE instance_id = ?"
   (list instance-id)))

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
