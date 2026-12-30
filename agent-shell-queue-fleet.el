;;; agent-shell-queue-fleet.el --- Shared cross-instance fleet store -*- lexical-binding: t; -*-

;;; Commentary:
;; Instance-neutral shared fleet directory, SQLite WAL cross-instance lease
;; coordination, instance registry, and `mcpkit-proxy' route synchronization
;; for `agent-shell-queue'.
;;
;; Load-time pure: enabling fleet mode is explicit via
;; `agent-shell-queue-fleet-enable'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-queue-db)
(require 'agent-shell-queue-train)
(require 'agent-shell-queue-dispatcher)
(require 'agent-shell-queue-runtime)

(declare-function mcpkit-proxy-register-route "mcpkit-proxy" (target-id port))
(declare-function mcpkit-proxy-unregister-route "mcpkit-proxy" (target-id))
(declare-function mcpkit-proxy-list-routes "mcpkit-proxy" ())
(declare-function sprite-instance-name "sprite" ())
(declare-function sprite-mcp-spawn "sprite-mcp" (&rest args))
(declare-function sprite-mcp-kill "sprite-mcp" (sprite-or-id &rest args))
(declare-function sprite-mcp-sprite-id "sprite-mcp" (entry))
(declare-function sprite-mcp-full-name "sprite-mcp" (entry))
(declare-function sprite-mcp-worktree "sprite-mcp" (entry))
(declare-function sprite-mcp-port "sprite-mcp" (entry))
(declare-function sprite-mcp-p "sprite-mcp" (obj))
(declare-function agent-shell-workflow-worker-bind
                  "agent-shell-workflow-worker" (attempt-id &rest args))
(declare-function agent-shell-queue-router-select
                  "agent-shell-queue-router" (&rest args))
(declare-function agent-shell-queue-interjection-begin
                  "agent-shell-queue-core" (&optional id force))
(declare-function agent-shell-queue-interjection-submit
                  "agent-shell-queue-core" (id text))
(declare-function agent-shell-queue-add
                  "agent-shell-queue-core"
                  (prompt buf &optional background delay-before delay-after from-id))

(defvar agent-shell-queue-fleet-sprite-spawner nil
  "Optional sprite spawner function accepting `:name' and `:repo-root'.
Defaults to `sprite-mcp-spawn' when bound.")

(defvar agent-shell-queue-fleet-sprite-stopper nil
  "Optional sprite stopper function accepting TARGET-ID and `:cleanup-worktree'.
Defaults to `sprite-mcp-kill' when bound.")

(defconst agent-shell-queue-fleet-protected-targets
  '("main" "self" "coordinator")
  "Target IDs refused for isolated sprite worker spawning or killing.")

(defvar sprite-instance-id)
(defvar server-name)
(defvar agent-shell-queue-fleet-directory)

;;; Configuration and Runtime State

(defcustom agent-shell-queue-fleet-instance-max-age 180
  "Maximum seconds since last heartbeat before an instance is considered stale."
  :type 'integer
  :group 'agent-shell-queue)

(defvar agent-shell-queue-fleet--enabled nil
  "Non-nil when shared cross-instance fleet coordination is enabled.")

(defvar agent-shell-queue-fleet--saved-db-file nil
  "Saved `agent-shell-queue-db-file' prior to enabling fleet mode.")

(defvar agent-shell-queue-fleet--saved-lease-backend nil
  "Saved `agent-shell-queue-dispatcher-lease-backend' before fleet mode.")

(defvar agent-shell-queue-fleet--saved-fleet-directory nil
  "Saved `agent-shell-queue-fleet-directory' before fleet mode.")

(defvar agent-shell-queue-fleet--sessions (make-hash-table :test #'equal)
  "In-memory map of session-id string to fleet session metadata plist.")

;;; Instance-Neutral Path and Identity Resolution

(defun agent-shell-queue-fleet-default-directory ()
  "Return the default instance-neutral shared fleet state directory.
Ignores `sprite-instance-id' so GUI Emacs, daemons, and worker sprites
share a single root."
  (let ((xdg (getenv "XDG_STATE_HOME")))
    (if (and xdg (not (string-empty-p xdg)))
        (expand-file-name "emacs-agent-fleet" xdg)
      (expand-file-name ".local/state/emacs-agent-fleet"
                        (or (getenv "HOME") "~")))))

(defun agent-shell-queue-fleet-state-directory ()
  "Return active shared fleet state directory path."
  (or (and (boundp 'agent-shell-queue-fleet-directory)
           agent-shell-queue-fleet-directory)
      (agent-shell-queue-fleet-default-directory)))

(defun agent-shell-queue-fleet-db-file (&optional directory)
  "Return shared SQLite WAL database file path under DIRECTORY."
  (expand-file-name "fleet.db"
                    (or directory (agent-shell-queue-fleet-state-directory))))

(defun agent-shell-queue-fleet-instance-id ()
  "Return a stable identifier string for the current Emacs instance."
  (cond
   ((and (boundp 'sprite-instance-id)
         (stringp sprite-instance-id)
         (not (string-empty-p sprite-instance-id)))
    sprite-instance-id)
   ((fboundp 'sprite-instance-name)
    (sprite-instance-name))
   ((stringp (daemonp))
    (daemonp))
   ((and (boundp 'server-name)
         (stringp server-name)
         (not (string-empty-p server-name)))
    server-name)
   (t
    (format "%s-%d" (system-name) (emacs-pid)))))

;;; Lease Backend Adapter

(defun agent-shell-queue-fleet--make-lease-backend ()
  "Build dispatcher lease backend plist backed by SQLite WAL `fleet_leases'."
  (list
   :acquire
   (lambda (resource train-id task-id attempt-id &rest plist)
     (agent-shell-queue-db-acquire-lease
      :resource resource
      :train-id train-id
      :task-id task-id
      :attempt-id attempt-id
      :mode (or (plist-get plist :mode) 'mutating)
      :instance-id (or (plist-get plist :instance-id)
                       (agent-shell-queue-fleet-instance-id))
      :pid (or (plist-get plist :pid) (emacs-pid))
      :target-id (plist-get plist :target-id)
      :now (plist-get plist :now)
      :ttl (or (plist-get plist :ttl) agent-shell-queue-dispatcher-lease-ttl)
      :host (or (plist-get plist :host) (system-name))
      :liveness-fn (plist-get plist :liveness-fn)))
   :release
   (lambda (resource attempt-id)
     (agent-shell-queue-db-release-lease resource attempt-id))
   :heartbeat
   (lambda (resource attempt-id &rest plist)
     (agent-shell-queue-db-heartbeat-lease
      resource attempt-id
      :now (plist-get plist :now)
      :ttl (or (plist-get plist :ttl) agent-shell-queue-dispatcher-lease-ttl)))
   :reclaim
   (lambda (&rest plist)
     (agent-shell-queue-db-reclaim-stale-leases
      :now (plist-get plist :now)
      :host (or (plist-get plist :host) (system-name))
      :liveness-fn (plist-get plist :liveness-fn)))
   :list
   (lambda ()
     (agent-shell-queue-db-list-leases))))

;;; Enable / Disable Shared Fleet Mode

(cl-defun agent-shell-queue-fleet-enable
    (&optional directory &key (role 'client) target-id mcp-port socket-path now)
  "Enable shared cross-instance fleet coordination under DIRECTORY.
Opens the shared SQLite WAL database, installs the DB-backed dispatcher
lease backend, registers this instance in `fleet_instances', and
registers an `mcpkit-proxy' route when TARGET-ID and MCP-PORT are given."
  (let* ((dir (expand-file-name
               (or directory (agent-shell-queue-fleet-state-directory))))
         (db-file (agent-shell-queue-fleet-db-file dir))
         (inst-id (agent-shell-queue-fleet-instance-id)))
    (make-directory dir t)
    (unless agent-shell-queue-fleet--enabled
      (setq agent-shell-queue-fleet--saved-db-file agent-shell-queue-db-file)
      (setq agent-shell-queue-fleet--saved-lease-backend
            agent-shell-queue-dispatcher-lease-backend)
      (setq agent-shell-queue-fleet--saved-fleet-directory
            (and (boundp 'agent-shell-queue-fleet-directory)
                 agent-shell-queue-fleet-directory)))
    (setq agent-shell-queue-fleet-directory dir)
    (setq agent-shell-queue-db-file db-file)
    (agent-shell-queue-db-enable db-file)
    (setq agent-shell-queue-dispatcher-lease-backend
          (agent-shell-queue-fleet--make-lease-backend))
    (agent-shell-queue-db-register-instance
     :instance-id inst-id
     :role role
     :pid (emacs-pid)
     :host (system-name)
     :target-id target-id
     :mcp-port mcp-port
     :socket-path socket-path
     :status 'active
     :now now)
    (when (and target-id mcp-port (fboundp 'mcpkit-proxy-register-route))
      (mcpkit-proxy-register-route target-id mcp-port))
    (setq agent-shell-queue-fleet--enabled t)
    (list :ok t
          :directory dir
          :db-file db-file
          :instance-id inst-id
          :role role
          :target-id target-id)))

(defun agent-shell-queue-fleet-disable ()
  "Disable shared cross-instance fleet coordination and unregister instance."
  (when agent-shell-queue-fleet--enabled
    (ignore-errors
      (agent-shell-queue-db-unregister-instance
       (agent-shell-queue-fleet-instance-id)))
    (setq agent-shell-queue-dispatcher-lease-backend
          agent-shell-queue-fleet--saved-lease-backend)
    (setq agent-shell-queue-fleet-directory
          agent-shell-queue-fleet--saved-fleet-directory)
    (agent-shell-queue-db-disable)
    (setq agent-shell-queue-db-file agent-shell-queue-fleet--saved-db-file)
    (setq agent-shell-queue-fleet--enabled nil))
  t)

;;; Proxy Route Synchronization

(defun agent-shell-queue-fleet--instance-live-p (inst now max-age liveness-fn)
  "Return non-nil when instance plist INST is fresh and alive at NOW."
  (let* ((hb (or (plist-get inst :heartbeat-at) 0))
         (fresh (<= (- now hb) max-age))
         (pid (plist-get inst :pid))
         (host (plist-get inst :host))
         (check (or liveness-fn #'agent-shell-queue-train--pid-alive-p)))
    (and fresh
         (or (not (equal host (system-name)))
             (funcall check pid)))))

(cl-defun agent-shell-queue-fleet-sync-proxy-routes
    (&key now max-age liveness-fn)
  "Synchronize `mcpkit-proxy' routes from live `fleet_instances' records.
Returns plist with `:registered' and `:unregistered' target ID lists."
  (let* ((ts (or now (float-time)))
         (age (or max-age agent-shell-queue-fleet-instance-max-age))
         (instances (agent-shell-queue-db-list-instances))
         (registered nil)
         (unregistered nil))
    (seq-do
     (lambda (inst)
       (let ((tid (plist-get inst :target-id))
             (port (plist-get inst :mcp-port)))
         (when (and (stringp tid) (not (string-empty-p tid)))
           (if (and (integerp port)
                    (> port 0)
                    (agent-shell-queue-fleet--instance-live-p
                     inst ts age liveness-fn))
               (when (fboundp 'mcpkit-proxy-register-route)
                 (mcpkit-proxy-register-route tid port)
                 (push tid registered))
             (when (fboundp 'mcpkit-proxy-unregister-route)
               (mcpkit-proxy-unregister-route tid)
               (push tid unregistered))))))
     instances)
    (list :registered (nreverse registered)
          :unregistered (nreverse unregistered))))

;;; Session Lifecycle and Subagent Dispatch

(defun agent-shell-queue-fleet--validate-target (target-id)
  "Signal `user-error' if TARGET-ID names the protected coordinator Emacs."
  (when (and (stringp target-id)
             (member target-id agent-shell-queue-fleet-protected-targets))
    (user-error "Refusing to target protected coordinator instance: %s"
                target-id)))

(defun agent-shell-queue-fleet--unpack-sprite (entry)
  "Extract (:target-id :full-name :worktree :port) from sprite ENTRY."
  (if (and (fboundp 'sprite-mcp-p) (sprite-mcp-p entry))
      (list :target-id (sprite-mcp-sprite-id entry)
            :full-name (sprite-mcp-full-name entry)
            :worktree (sprite-mcp-worktree entry)
            :port (sprite-mcp-port entry))
    (list :target-id (or (plist-get entry :target-id)
                         (plist-get entry :sprite-id))
          :full-name (or (plist-get entry :full-name)
                         (plist-get entry :name)
                         (plist-get entry :target-id))
          :worktree (or (plist-get entry :worktree)
                        (plist-get entry :directory))
          :port (plist-get entry :port))))

(defun agent-shell-queue-fleet--persist-session (rec)
  "Save fleet session plist REC in memory and SQLite when DB is active."
  (let ((sid (plist-get rec :session-id)))
    (setf (map-elt agent-shell-queue-fleet--sessions sid) rec)
    (when (and (boundp 'agent-shell-queue-db--connection)
               agent-shell-queue-db--connection)
      (apply #'agent-shell-queue-db-save-session
             :buffer-name (or (plist-get rec :buffer-name) sid)
             :session-id sid
             :cwd (plist-get rec :directory)
             :runtime (plist-get rec :runtime)
             :runtime-meta (plist-get rec :runtime-meta)
             :instance-id (plist-get rec :instance-id)
             :target-id (plist-get rec :target-id)
             :role (plist-get rec :role)
             :parent-session-id (plist-get rec :parent-session-id)
             :permission-profile (plist-get rec :permission-profile)
             :model-id (plist-get rec :model-id)
             :provider (plist-get rec :provider)
             :train-id (plist-get rec :train-id)
             :task-id (plist-get rec :task-id)
             :status (plist-get rec :status)
             :usage (plist-get rec :usage)
             nil))
    rec))

(defun agent-shell-queue-fleet--spawn-sprite-target (name repo-root)
  "Spawn an isolated worktree sprite for NAME under REPO-ROOT."
  (agent-shell-queue-fleet--validate-target name)
  (let ((spawner (or agent-shell-queue-fleet-sprite-spawner
                     (and (fboundp 'sprite-mcp-spawn) #'sprite-mcp-spawn))))
    (unless (functionp spawner)
      (user-error "No sprite spawner available (load `sprite-mcp' or set spawner)"))
    (let* ((entry (funcall spawner :name name :repo-root repo-root))
           (info (agent-shell-queue-fleet--unpack-sprite entry))
           (tid (plist-get info :target-id))
           (port (plist-get info :port)))
      (agent-shell-queue-fleet--validate-target tid)
      (when (and tid (integerp port) (> port 0)
                 (fboundp 'mcpkit-proxy-register-route))
        (mcpkit-proxy-register-route tid port))
      info)))

(cl-defun agent-shell-queue-fleet-spawn-session
    (&key session-id (role 'leaf) runtime directory worktree-policy
          providers model-id thought-level permission-profile
          parent-session-id train-id task-id display headless
          sprite-name mcp-role mcp-token attempt-id)
  "Spawn a fleet session locally via runtime API or in a `sprite-mcp' daemon.
Returns a session record plist containing `:session-id', `:runtime',
`:target-id', `:directory', and optional `:buffer-name'."
  (let* ((sid (or session-id (agent-shell-queue-train--generate-id "sess")))
         (eff-runtime (or runtime agent-shell-queue-default-runtime 'agent-shell))
         (eff-dir (expand-file-name (or directory default-directory)))
         (use-sprite (or (eq worktree-policy 'sprite)
                         (and (stringp sprite-name)
                              (not (string-empty-p sprite-name)))))
         (sprite-info (when use-sprite
                        (agent-shell-queue-fleet--spawn-sprite-target
                         (or sprite-name sid) eff-dir)))
         (target-id (if sprite-info
                        (plist-get sprite-info :target-id)
                      (agent-shell-queue-fleet-instance-id)))
         (session-dir (or (plist-get sprite-info :worktree) eff-dir))
         (buf (unless sprite-info
                (agent-shell-queue-runtime-spawn
                 (list :runtime eff-runtime
                       :dir session-dir
                       :providers providers
                       :display (or display (if headless :background :foreground))
                       :headless headless
                       :permission-profile permission-profile
                       :role (or mcp-role role)
                       :mcp-token mcp-token
                       :item-id sid))))
         (rec (list :session-id sid
                    :role role
                    :runtime eff-runtime
                    :instance-id (agent-shell-queue-fleet-instance-id)
                    :target-id target-id
                    :sprite-p (and sprite-info t)
                    :directory session-dir
                    :buffer-name (and (buffer-live-p buf) (buffer-name buf))
                    :provider (car providers)
                    :model-id model-id
                    :thought-level thought-level
                    :permission-profile permission-profile
                    :parent-session-id parent-session-id
                    :train-id train-id
                    :task-id task-id
                    :attempt-id attempt-id
                    :status 'active
                    :created-at (float-time))))
    (when (and sprite-info (or attempt-id task-id)
               (fboundp 'agent-shell-workflow-worker-bind))
      (agent-shell-workflow-worker-bind
       (or attempt-id task-id)
       :sprite-name (plist-get sprite-info :full-name)
       :target-id target-id
       :checkout session-dir))
    (when (and (buffer-live-p buf) (or model-id thought-level))
      (agent-shell-queue-runtime-configure
       buf (list :model-id model-id :thought-level thought-level)))
    (agent-shell-queue-fleet--persist-session rec)))

(defun agent-shell-queue-fleet--resolve-dispatch-model
    (model-tier provider model-id thought-level runtime)
  "Resolve model/runtime selection via router when MODEL-TIER is supplied."
  (if (and model-tier (fboundp 'agent-shell-queue-router-select))
      (agent-shell-queue-router-select
       :tier model-tier
       :provider provider
       :model-id model-id
       :thought-level thought-level
       :runtime runtime)
    (list :ok t
          :provider provider
          :model-id model-id
          :thought-level thought-level
          :runtime (or runtime agent-shell-queue-default-runtime 'agent-shell))))

(defun agent-shell-queue-fleet--submit-to-session (rec prompt)
  "Submit PROMPT to spawned session REC via runtime or ASQ queue."
  (let* ((buf-name (plist-get rec :buffer-name))
         (buf (and buf-name (get-buffer buf-name)))
         (rt (and (buffer-live-p buf)
                  (agent-shell-queue-runtime-for-buffer buf))))
    (when (and (buffer-live-p buf) rt)
      (agent-shell-queue-runtime-call rt 'submit buf prompt
                                      (list :display :background)))))

(cl-defun agent-shell-queue-dispatch-subagent
    (&key train-id task-id objective directory worktree-policy
          (role 'leaf) runtime model-tier model-id thought-level
          permission-profile task-source-ref denote-links
          verify-command parent-session-id session-id read-only
          sprite-name)
  "Spawn or claim a leaf session and dispatch TASK-ID.
Returns (:ok t :session-id SID :target-id TID :runtime RT
:dispatch-token TOK :buffer BUF-NAME) or a blocked/error plist."
  (let* ((sel (agent-shell-queue-fleet--resolve-dispatch-model
               model-tier nil model-id thought-level runtime))
         (att-id (agent-shell-queue-train--generate-id "att"))
         (tid (or train-id "fleet"))
         (tk-id (or task-id (agent-shell-queue-train--generate-id "task")))
         (eff-dir (expand-file-name (or directory default-directory)))
         (dtok (format "dt:%s:%s:%s" tid tk-id att-id)))
    (cond
     ((not (plist-get sel :ok))
      (list :ok nil
            :status (or (plist-get sel :status) 'blocked)
            :reason (plist-get sel :reason)
            :train-id tid
            :task-id tk-id))
     ((not (agent-shell-queue-dispatcher-acquire-lease
            eff-dir tid tk-id att-id read-only))
      (list :ok nil
            :status 'blocked
            :reason "resource-lease-held"
            :resource eff-dir
            :train-id tid
            :task-id tk-id))
     (t
      (let* ((providers (when-let* ((p (plist-get sel :provider))) (list p)))
             (rec (agent-shell-queue-fleet-spawn-session
                   :session-id session-id
                   :role role
                   :runtime (plist-get sel :runtime)
                   :directory eff-dir
                   :worktree-policy worktree-policy
                   :providers providers
                   :model-id (plist-get sel :model-id)
                   :thought-level (plist-get sel :thought-level)
                   :permission-profile (or permission-profile 'leaf-worktree)
                   :parent-session-id parent-session-id
                   :train-id tid
                   :task-id tk-id
                   :attempt-id att-id
                   :headless t
                   :sprite-name sprite-name))
             (item-rec (list :train-id tid
                             :task-id tk-id
                             :attempt-id att-id
                             :session-id (plist-get rec :session-id)
                             :target-id (plist-get rec :target-id)
                             :runtime (plist-get rec :runtime)
                             :task-source-ref task-source-ref
                             :denote-links denote-links
                             :verify-command verify-command)))
        (agent-shell-queue-register-dispatch dtok item-rec)
        (when objective
          (agent-shell-queue-fleet--submit-to-session rec objective))
        (list :ok t
              :session-id (plist-get rec :session-id)
              :target-id (plist-get rec :target-id)
              :runtime (plist-get rec :runtime)
              :dispatch-token dtok
              :attempt-id att-id
              :buffer (plist-get rec :buffer-name)))))))

(cl-defun agent-shell-queue-fleet-steer-session (session-id prompt &key mode)
  "Steer SESSION-ID with PROMPT using native steering or ASQ fallback.
Returns plist (:ok BOOL :session-id SID :delivery SYM)."
  (let ((rec (map-elt agent-shell-queue-fleet--sessions session-id)))
    (if (null rec)
        (list :ok nil :session-id session-id :reason "session-not-found")
      (let* ((buf-name (plist-get rec :buffer-name))
             (buf (and buf-name (get-buffer buf-name)))
             (native (if (buffer-live-p buf)
                         (agent-shell-queue-runtime-steer buf prompt)
                       'unsupported)))
        (cond
         ((eq native 'steered)
          (list :ok t :session-id session-id :delivery 'steered))
         ((and (eq mode 'interject)
               (fboundp 'agent-shell-queue-interjection-begin)
               (fboundp 'agent-shell-queue-interjection-submit))
          (let* ((pair (agent-shell-queue-interjection-begin nil t))
                 (iid (plist-get (cdr pair) :id))
                 (deliv (agent-shell-queue-interjection-submit iid prompt)))
            (list :ok t :session-id session-id :delivery deliv)))
         ((and (buffer-live-p buf) (fboundp 'agent-shell-queue-add))
          (agent-shell-queue-add prompt buf t)
          (list :ok t :session-id session-id :delivery 'queued))
         (t
          (list :ok nil :session-id session-id :reason "session-unreachable")))))))

(cl-defun agent-shell-queue-fleet-session-status
    (&optional session-id &key role train-id instance-id)
  "Return status plist for SESSION-ID, or list of matching session plists."
  (if session-id
      (let ((rec (map-elt agent-shell-queue-fleet--sessions session-id)))
        (if (null rec)
            (list :found nil :session-id session-id)
          (let* ((buf-name (plist-get rec :buffer-name))
                 (buf (and buf-name (get-buffer buf-name)))
                 (usage (and (buffer-live-p buf)
                             (agent-shell-queue-runtime-usage buf))))
            (thread-first (copy-sequence rec)
              (plist-put :found t)
              (plist-put :usage (or usage (plist-get rec :usage)))))))
    (let (out)
      (map-do
       (lambda (_id rec)
         (when (and (or (null role) (eq (plist-get rec :role) role))
                    (or (null train-id) (equal (plist-get rec :train-id) train-id))
                    (or (null instance-id)
                        (equal (plist-get rec :instance-id) instance-id)))
           (push (copy-sequence rec) out)))
       agent-shell-queue-fleet--sessions)
      (list :count (length out) :sessions (nreverse out)))))

(defun agent-shell-queue-fleet-snapshot ()
  "Return a combined plain-data snapshot of sessions, leases, and instances."
  (let* ((sessions (plist-get (agent-shell-queue-fleet-session-status) :sessions))
         (leases (agent-shell-queue-dispatcher-list-leases))
         (instances (when (and (boundp 'agent-shell-queue-db--connection)
                               agent-shell-queue-db--connection)
                      (agent-shell-queue-db-list-instances)))
         (trains (agent-shell-queue-train-list)))
    (list :sessions sessions
          :leases leases
          :instances instances
          :trains trains
          :captured-at (float-time))))

(cl-defun agent-shell-queue-fleet-kill-session
    (session-id &key (cleanup-worktree t))
  "Terminate fleet SESSION-ID and release any owned sprite or lease."
  (let ((rec (map-elt agent-shell-queue-fleet--sessions session-id)))
    (if (null rec)
        (list :ok nil :session-id session-id :reason "session-not-found")
      (let* ((tid (plist-get rec :target-id))
             (buf-name (plist-get rec :buffer-name))
             (buf (and buf-name (get-buffer buf-name)))
             (att-id (plist-get rec :attempt-id))
             (dir (plist-get rec :directory))
             (stopper (or agent-shell-queue-fleet-sprite-stopper
                          (and (fboundp 'sprite-mcp-kill) #'sprite-mcp-kill))))
        (when (plist-get rec :sprite-p)
          (agent-shell-queue-fleet--validate-target tid)
          (when (functionp stopper)
            (funcall stopper tid :cleanup-worktree cleanup-worktree))
          (when (fboundp 'mcpkit-proxy-unregister-route)
            (mcpkit-proxy-unregister-route tid)))
        (when (buffer-live-p buf)
          (agent-shell-queue-runtime-kill-session buf))
        (when (and att-id dir)
          (agent-shell-queue-dispatcher-release-lease dir att-id))
        (map-delete agent-shell-queue-fleet--sessions session-id)
        (when (and buf-name (boundp 'agent-shell-queue-db--connection)
                   agent-shell-queue-db--connection)
          (ignore-errors (agent-shell-queue-db-delete-session buf-name)))
        (list :ok t :session-id session-id :killed t)))))

(provide 'agent-shell-queue-fleet)
;;; agent-shell-queue-fleet.el ends here