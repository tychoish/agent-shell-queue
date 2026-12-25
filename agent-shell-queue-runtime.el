;;; agent-shell-queue-runtime.el --- Session runtime abstraction -*- lexical-binding: t; -*-

;;; Commentary:
;; Backend-agnostic session runtime struct, lazy registry, and default
;; `agent-shell' implementation for `agent-shell-queue' and fleet
;; orchestration.  Alternate runtimes such as `gptel-agent' register
;; through `agent-shell-queue-register-runtime' without modifying queue,
;; permission, router, role, or dashboard modules.
;;
;; Load-time pure: starts no timers, buffers, or external processes.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-interrupt "agent-shell" (&optional force))
(declare-function agent-shell-insert "agent-shell" (&rest args))
(declare-function agent-shell-subscribe-to "agent-shell" (&rest args))
(declare-function agent-shell-unsubscribe "agent-shell" (&rest args))
(declare-function agent-shell--active-requests-p "agent-shell" (&optional state))
(declare-function agent-shell--config-option-set-model-id "agent-shell" (&rest args))
(declare-function agent-shell--config-option-set-mode-id "agent-shell" (&rest args))
(declare-function agent-shell--config-option-set-thought-level-id
                  "agent-shell" (&rest args))
(declare-function agent-shell-queue--spawn-shell
                  "agent-shell-queue-core"
                  (dir providers display fork-session-id config item-id))
(declare-function agent-shell-queue--resolve-agent-config
                  "agent-shell-queue-core" (providers))
(declare-function agent-shell-queue--buffer-busy-p
                  "agent-shell-queue-core" (buf))
(declare-function agent-shell-queue--collect-visible-response-text
                  "agent-shell-queue-core" (&rest args))
(declare-function agent-shell-queue-permissions-apply-buffer
                  "agent-shell-queue-permissions" (buf profile &rest args))
(declare-function agent-shell-queue-permissions-wrap-agent-config
                  "agent-shell-queue-permissions" (config profile &rest args))
(declare-function shell-maker-busy "shell-maker" ())

(defvar agent-shell--state)
(defvar agent-shell-queue-blocked-session-modes)

;;; Customization and State

(defcustom agent-shell-queue-default-runtime 'agent-shell
  "Default runtime identifier symbol for newly spawned fleet sessions."
  :type 'symbol
  :group 'agent-shell-queue)

(defvar-local agent-shell-queue-runtime-id nil
  "Explicit runtime identifier symbol associated with the current buffer.")

(defvar agent-shell-queue-runtime--registry (make-hash-table :test #'eq)
  "Hash table mapping runtime ID symbol to `agent-shell-queue-runtime'.")

;;; Runtime Struct Definition

(cl-defstruct (agent-shell-queue-runtime
               (:constructor agent-shell-queue-runtime-create)
               (:conc-name agent-shell-queue-runtime--slot-)
               (:copier nil))
  "Vtable struct describing a pluggable agent session runtime backend."
  id
  buffer-p
  list-buffers
  session-info
  busy-p
  fresh-p
  mode-blocked-p
  spawn
  fork
  submit
  subscribe
  unsubscribe
  extract-response
  interrupt
  steer
  clear-context
  usage
  configure
  apply-policy
  kill-session)

;;; Built-in `agent-shell' Runtime Helpers

(defun agent-shell-queue-runtime--as-buffer-p (buf)
  "Return non-nil when BUF is a live `agent-shell-mode' buffer."
  (and (bufferp buf)
       (buffer-live-p buf)
       (with-current-buffer buf
         (derived-mode-p 'agent-shell-mode))))

(defun agent-shell-queue-runtime--as-list-buffers ()
  "Return all live `agent-shell' buffers."
  (when (fboundp 'agent-shell-buffers)
    (agent-shell-buffers)))

(defun agent-shell-queue-runtime--as-state (buf)
  "Return buffer-local `agent-shell--state' for BUF, or nil."
  (when (and (buffer-live-p buf)
             (local-variable-p 'agent-shell--state buf))
    (buffer-local-value 'agent-shell--state buf)))

(defun agent-shell-queue-runtime--as-session-info (buf)
  "Return normalized session metadata plist for `agent-shell' buffer BUF."
  (when-let* ((state (agent-shell-queue-runtime--as-state buf)))
    (list :runtime 'agent-shell
          :buffer-name (buffer-name buf)
          :provider (map-nested-elt state '(:agent-config :identifier))
          :model (or (map-nested-elt state '(:session :model-id))
                     (map-nested-elt state '(:agent-config :default-model-id)))
          :cwd (buffer-local-value 'default-directory buf)
          :title (map-nested-elt state '(:session :title))
          :session-id (map-nested-elt state '(:session :id))
          :mode (map-nested-elt state '(:session :mode-id))
          :supports-fork (and (map-elt state :supports-session-fork) t)
          :supports-steer nil
          :supports-resume (and (map-nested-elt state '(:session :id)) t))))

(defun agent-shell-queue-runtime--as-busy-p (buf)
  "Return non-nil when `agent-shell' buffer BUF is currently busy."
  (cond
   ((not (buffer-live-p buf)) nil)
   ((fboundp 'agent-shell-queue--buffer-busy-p)
    (agent-shell-queue--buffer-busy-p buf))
   (t
    (with-current-buffer buf
      (or (and (fboundp 'shell-maker-busy) (shell-maker-busy))
          (and (fboundp 'agent-shell--active-requests-p)
               (bound-and-true-p agent-shell--state)
               (agent-shell--active-requests-p agent-shell--state)))))))

(defun agent-shell-queue-runtime--as-fresh-p (buf)
  "Return non-nil when `agent-shell' buffer BUF has no completed turns."
  (when-let* ((state (agent-shell-queue-runtime--as-state buf)))
    (let ((usage (map-elt state :usage)))
      (and (zerop (or (map-elt usage :total-tokens) 0))
           (zerop (or (map-elt usage :input-tokens) 0))
           (zerop (or (map-elt usage :output-tokens) 0))))))

(defun agent-shell-queue-runtime--as-mode-blocked-p (buf blocked-modes)
  "Return non-nil if BUF's session mode is in BLOCKED-MODES."
  (when-let* ((state (agent-shell-queue-runtime--as-state buf))
              (mode-id (map-nested-elt state '(:session :mode-id))))
    (and (member mode-id blocked-modes) t)))

(defun agent-shell-queue-runtime--as-resolve-config (spec)
  "Resolve and wrap agent config from spawn SPEC plist."
  (let* ((config (or (plist-get spec :config)
                     (and (fboundp 'agent-shell-queue--resolve-agent-config)
                          (agent-shell-queue--resolve-agent-config
                           (plist-get spec :providers)))))
         (profile (plist-get spec :permission-profile)))
    (if (and config profile
             (fboundp 'agent-shell-queue-permissions-wrap-agent-config))
        (agent-shell-queue-permissions-wrap-agent-config
         config profile
         :worktree (plist-get spec :dir)
         :mcp-url (plist-get spec :mcp-url)
         :mcp-headers (plist-get spec :mcp-headers)
         :sandbox-cmd (plist-get spec :sandbox-cmd))
      config)))

(defun agent-shell-queue-runtime--as-spawn (spec)
  "Spawn an `agent-shell' buffer from SPEC plist."
  (let* ((dir (or (plist-get spec :dir) default-directory))
         (providers (plist-get spec :providers))
         (display (if (plist-get spec :headless)
                      :background
                    (plist-get spec :display)))
         (fork-id (plist-get spec :fork-session-id))
         (item-id (plist-get spec :item-id))
         (config (agent-shell-queue-runtime--as-resolve-config spec))
         (buf (agent-shell-queue--spawn-shell
               dir providers display fork-id config item-id)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq-local agent-shell-queue-runtime-id 'agent-shell))
      (when-let* ((profile (plist-get spec :permission-profile)))
        (when (fboundp 'agent-shell-queue-permissions-apply-buffer)
          (agent-shell-queue-permissions-apply-buffer
           buf profile
           :worktree dir
           :sandbox-active (plist-get spec :sandbox-active)
           :mcp-role (plist-get spec :role)
           :mcp-token (plist-get spec :mcp-token)))))
    buf))

(defun agent-shell-queue-runtime--as-fork (src-buf spec)
  "Fork `agent-shell' SRC-BUF using SPEC plist, or return nil if unsupported."
  (when-let* ((state (agent-shell-queue-runtime--as-state src-buf))
              (session-id (map-nested-elt state '(:session :id)))
              ((map-elt state :supports-session-fork)))
    (agent-shell-queue-runtime--as-spawn
     (thread-first (copy-sequence spec)
       (plist-put :fork-session-id session-id)
       (plist-put :config (or (plist-get spec :config)
                              (map-elt state :agent-config)))))))

(defun agent-shell-queue-runtime--as-submit (buf text &optional spec)
  "Submit TEXT to `agent-shell' buffer BUF with optional SPEC plist."
  (when (and (buffer-live-p buf) (fboundp 'agent-shell-insert))
    (let ((start (with-current-buffer buf (point-max))))
      (agent-shell-insert
       :text text
       :submit t
       :no-focus (if spec (not (eq (plist-get spec :display) :foreground)) t)
       :shell-buffer buf)
      start)))

(defun agent-shell-queue-runtime--as-subscribe (buf event callback)
  "Subscribe CALLBACK to normalized EVENT on `agent-shell' buffer BUF."
  (when (and (buffer-live-p buf) (fboundp 'agent-shell-subscribe-to))
    (agent-shell-subscribe-to :shell-buffer buf :event event :on-event callback)))

(defun agent-shell-queue-runtime--as-unsubscribe (buf handle)
  "Unsubscribe HANDLE on `agent-shell' buffer BUF."
  (when (and (buffer-live-p buf) handle (fboundp 'agent-shell-unsubscribe))
    (agent-shell-unsubscribe :shell-buffer buf :subscription handle)))

(defun agent-shell-queue-runtime--as-extract-response (buf _start-token)
  "Extract visible response text from `agent-shell' buffer BUF."
  (when (and (buffer-live-p buf)
             (fboundp 'agent-shell-queue--collect-visible-response-text))
    (with-current-buffer buf
      (agent-shell-queue--collect-visible-response-text))))

(defun agent-shell-queue-runtime--as-interrupt (buf &optional force)
  "Interrupt active turn in `agent-shell' buffer BUF with optional FORCE."
  (when (and (buffer-live-p buf) (fboundp 'agent-shell-interrupt))
    (with-current-buffer buf
      (agent-shell-interrupt force))))

(defun agent-shell-queue-runtime--as-steer (_buf _text)
  "Report that `agent-shell' does not support native mid-tool steering."
  'unsupported)

(defun agent-shell-queue-runtime--as-clear-context (buf &optional spec)
  "Clear or compact context in `agent-shell' buffer BUF per SPEC."
  (let* ((mode (or (plist-get spec :mode) :clear))
         (cmd (if (eq mode :compact) "/compact" "/clear")))
    (agent-shell-queue-runtime--as-submit buf cmd spec)))

(defun agent-shell-queue-runtime--as-usage (buf)
  "Return normalized token and cost usage plist for `agent-shell' BUF."
  (let* ((state (agent-shell-queue-runtime--as-state buf))
         (usage (and state (map-elt state :usage)))
         (input (or (map-elt usage :input-tokens) 0))
         (output (or (map-elt usage :output-tokens) 0))
         (thought (or (map-elt usage :thought-tokens) 0))
         (cached (or (map-elt usage :cached-read-tokens) 0))
         (ctx-used (or (map-elt usage :context-used) 0))
         (ctx-size (or (map-elt usage :context-size) 0))
         (ctx-pct (if (> ctx-size 0)
                      (/ (* 100.0 ctx-used) ctx-size)
                    0.0))
         (cost (or (map-elt usage :cost-amount) 0.0)))
    (list :runtime 'agent-shell
          :input-tokens input
          :output-tokens output
          :thought-tokens thought
          :cached-read-tokens cached
          :total-tokens (or (map-elt usage :total-tokens)
                            (+ input output thought))
          :context-used ctx-used
          :context-size ctx-size
          :context-percent ctx-pct
          :cost-usd cost
          :cost-currency (or (map-elt usage :cost-currency) "USD"))))

(defun agent-shell-queue-runtime--as-configure (buf spec)
  "Apply model, mode, or thought-level overrides from SPEC to BUF."
  (when (buffer-live-p buf)
    (let ((model-id (plist-get spec :model-id))
          (mode-id (plist-get spec :mode-id))
          (thought-level (plist-get spec :thought-level))
          (on-success (plist-get spec :on-success))
          (on-failure (plist-get spec :on-failure))
          (applied nil)
          (errors nil))
      (with-current-buffer buf
        (when (and model-id (fboundp 'agent-shell--config-option-set-model-id))
          (condition-case err
              (progn
                (agent-shell--config-option-set-model-id
                 :model-id model-id
                 :on-success on-success
                 :on-failure on-failure)
                (push (cons :model-id model-id) applied))
            (error (push (error-message-string err) errors))))
        (when (and mode-id (fboundp 'agent-shell--config-option-set-mode-id))
          (condition-case err
              (progn
                (agent-shell--config-option-set-mode-id
                 :mode-id mode-id
                 :on-success on-success
                 :on-failure on-failure)
                (push (cons :mode-id mode-id) applied))
            (error (push (error-message-string err) errors))))
        (when (and thought-level
                   (fboundp 'agent-shell--config-option-set-thought-level-id))
          (condition-case err
              (progn
                (agent-shell--config-option-set-thought-level-id
                 :thought-level-id thought-level
                 :on-success on-success
                 :on-failure on-failure)
                (push (cons :thought-level thought-level) applied))
            (error (push (error-message-string err) errors)))))
      (list :ok (null errors)
            :applied (nreverse applied)
            :errors (nreverse errors)))))

(defun agent-shell-queue-runtime--as-apply-policy (buf profile &optional spec)
  "Apply permission PROFILE and optional SPEC to `agent-shell' buffer BUF."
  (when (and (buffer-live-p buf)
             (fboundp 'agent-shell-queue-permissions-apply-buffer))
    (apply #'agent-shell-queue-permissions-apply-buffer buf profile spec)))

(defun agent-shell-queue-runtime--as-kill-session (buf)
  "Kill `agent-shell' buffer BUF if live."
  (when (buffer-live-p buf)
    (kill-buffer buf)))

(defun agent-shell-queue-runtime--make-agent-shell ()
  "Construct the built-in `agent-shell' runtime descriptor."
  (agent-shell-queue-runtime-create
   :id 'agent-shell
   :buffer-p #'agent-shell-queue-runtime--as-buffer-p
   :list-buffers #'agent-shell-queue-runtime--as-list-buffers
   :session-info #'agent-shell-queue-runtime--as-session-info
   :busy-p #'agent-shell-queue-runtime--as-busy-p
   :fresh-p #'agent-shell-queue-runtime--as-fresh-p
   :mode-blocked-p #'agent-shell-queue-runtime--as-mode-blocked-p
   :spawn #'agent-shell-queue-runtime--as-spawn
   :fork #'agent-shell-queue-runtime--as-fork
   :submit #'agent-shell-queue-runtime--as-submit
   :subscribe #'agent-shell-queue-runtime--as-subscribe
   :unsubscribe #'agent-shell-queue-runtime--as-unsubscribe
   :extract-response #'agent-shell-queue-runtime--as-extract-response
   :interrupt #'agent-shell-queue-runtime--as-interrupt
   :steer #'agent-shell-queue-runtime--as-steer
   :clear-context #'agent-shell-queue-runtime--as-clear-context
   :usage #'agent-shell-queue-runtime--as-usage
   :configure #'agent-shell-queue-runtime--as-configure
   :apply-policy #'agent-shell-queue-runtime--as-apply-policy
   :kill-session #'agent-shell-queue-runtime--as-kill-session))

;;; Public Registry API

(defun agent-shell-queue-register-runtime (runtime)
  "Register `agent-shell-queue-runtime' struct RUNTIME by its `:id'."
  (unless (agent-shell-queue-runtime-p runtime)
    (user-error "Runtime must be an `agent-shell-queue-runtime' struct"))
  (let ((id (agent-shell-queue-runtime--slot-id runtime)))
    (unless (symbolp id)
      (user-error "Runtime ID must be a symbol: %S" id))
    (setf (map-elt agent-shell-queue-runtime--registry id) runtime)
    runtime))

(defun agent-shell-queue-unregister-runtime (id)
  "Remove runtime registered under symbol ID."
  (map-delete agent-shell-queue-runtime--registry id))

(defun agent-shell-queue-runtime--ensure-default ()
  "Lazily register the built-in `agent-shell' runtime when missing."
  (unless (map-elt agent-shell-queue-runtime--registry 'agent-shell)
    (agent-shell-queue-register-runtime
     (agent-shell-queue-runtime--make-agent-shell))))

(defun agent-shell-queue-get-runtime (id)
  "Return registered runtime struct for symbol ID, or nil."
  (agent-shell-queue-runtime--ensure-default)
  (let ((sym (cond
              ((symbolp id) id)
              ((stringp id) (intern id))
              (t nil))))
    (and sym (map-elt agent-shell-queue-runtime--registry sym))))

(defun agent-shell-queue-list-runtimes ()
  "Return list of all registered `agent-shell-queue-runtime' structs."
  (agent-shell-queue-runtime--ensure-default)
  (let (out)
    (map-do (lambda (_id rt) (push rt out))
            agent-shell-queue-runtime--registry)
    (nreverse out)))

(defun agent-shell-queue-runtime-for-buffer (buf)
  "Return the runtime struct owning live buffer BUF, or nil."
  (when (and (bufferp buf) (buffer-live-p buf))
    (agent-shell-queue-runtime--ensure-default)
    (or (when-let* ((explicit (buffer-local-value
                               'agent-shell-queue-runtime-id buf)))
          (map-elt agent-shell-queue-runtime--registry explicit))
        (seq-find (lambda (rt)
                    (when-let* ((pred (agent-shell-queue-runtime--slot-buffer-p rt)))
                      (funcall pred buf)))
                  (agent-shell-queue-list-runtimes)))))

(defun agent-shell-queue-runtime-for-spec (&optional spec)
  "Resolve runtime struct from SPEC plist, defaulting to `default-runtime'."
  (let* ((rt-id (or (and (listp spec) (plist-get spec :runtime))
                    agent-shell-queue-default-runtime
                    'agent-shell))
         (rt (agent-shell-queue-get-runtime rt-id)))
    (unless rt
      (user-error "Unknown session runtime: %S" rt-id))
    rt))

;;; Public Dispatch Helpers

(defun agent-shell-queue-runtime-call (runtime slot &rest args)
  "Invoke SLOT function on RUNTIME with ARGS, signaling when unsupported."
  (unless (agent-shell-queue-runtime-p runtime)
    (user-error "Expected an `agent-shell-queue-runtime' struct: %S" runtime))
  (let ((fn (funcall (intern (format "agent-shell-queue-runtime--slot-%s" slot))
                     runtime)))
    (unless (functionp fn)
      (error "Runtime %S does not implement %s"
             (agent-shell-queue-runtime--slot-id runtime) slot))
    (apply fn args)))

(defun agent-shell-queue-runtime-buffer-p (buf)
  "Return non-nil when BUF belongs to any registered session runtime."
  (not (null (agent-shell-queue-runtime-for-buffer buf))))

(defun agent-shell-queue-runtime-list-buffers (&optional runtime-id)
  "Return live session buffers across all runtimes, or only RUNTIME-ID."
  (let ((runtimes (if runtime-id
                      (when-let* ((rt (agent-shell-queue-get-runtime runtime-id)))
                        (list rt))
                    (agent-shell-queue-list-runtimes))))
    (thread-last runtimes
      (seq-mapcat (lambda (rt)
                    (when-let* ((fn (agent-shell-queue-runtime--slot-list-buffers rt)))
                      (funcall fn))))
      (seq-filter #'buffer-live-p)
      seq-uniq)))

(defun agent-shell-queue-runtime-session-info (buf)
  "Return normalized session metadata plist for BUF, or nil."
  (when-let* ((rt (agent-shell-queue-runtime-for-buffer buf)))
    (agent-shell-queue-runtime-call rt 'session-info buf)))

(defun agent-shell-queue-runtime-usage (buf)
  "Return normalized usage plist for BUF, or nil."
  (when-let* ((rt (agent-shell-queue-runtime-for-buffer buf)))
    (agent-shell-queue-runtime-call rt 'usage buf)))

(defun agent-shell-queue-runtime-spawn (spec)
  "Spawn a session buffer according to SPEC plist using its target runtime."
  (let ((rt (agent-shell-queue-runtime-for-spec spec)))
    (agent-shell-queue-runtime-call rt 'spawn spec)))

(defun agent-shell-queue-runtime-steer (buf text)
  "Attempt native steering on BUF with TEXT; returns `steered' or `unsupported'."
  (if-let* ((rt (agent-shell-queue-runtime-for-buffer buf)))
      (if-let* ((fn (agent-shell-queue-runtime--slot-steer rt)))
          (funcall fn buf text)
        'unsupported)
    'unsupported))

(defun agent-shell-queue-runtime-configure (buf spec)
  "Apply model, mode, or thought-level overrides in SPEC to BUF."
  (if-let* ((rt (agent-shell-queue-runtime-for-buffer buf)))
      (agent-shell-queue-runtime-call rt 'configure buf spec)
    (list :ok nil :errors (list "Buffer has no registered session runtime"))))

(defun agent-shell-queue-runtime-apply-policy (buf profile &optional spec)
  "Apply permission PROFILE and SPEC to BUF through its owning runtime."
  (when-let* ((rt (agent-shell-queue-runtime-for-buffer buf)))
    (agent-shell-queue-runtime-call rt 'apply-policy buf profile spec)))

(defun agent-shell-queue-runtime-kill-session (buf)
  "Terminate session buffer BUF through its owning runtime."
  (when-let* ((rt (agent-shell-queue-runtime-for-buffer buf)))
    (agent-shell-queue-runtime-call rt 'kill-session buf)))

(provide 'agent-shell-queue-runtime)
;;; agent-shell-queue-runtime.el ends here