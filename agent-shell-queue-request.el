;;; agent-shell-queue-request.el --- Request facade over session runtimes -*- lexical-binding: t; -*-

;;; Commentary:
;; Narrow `gptel-request'-shaped callback facade over the backend-agnostic
;; `agent-shell-queue-runtime' vtable contract.
;;
;; This module intentionally does NOT emulate a stateless HTTP
;; `gptel-backend'.  External ACP harnesses (`agent-shell') own their own
;; conversation history, built-in CLI tools, and system prompts, so this
;; facade maps only the ergonomic subset cleanly and fails explicitly on
;; unsupported capabilities:
;;
;; - Supported cleanly on all runtimes:
;;   - Prompt submission into a fresh headless session or an existing
;;     buffer, returning a handle plist with `:abort' and `:cleanup'.
;;   - Terminal callback `(response info)' on `done', and `(err info)'
;;     on `error' or `aborted'.
;;   - Best-effort structured JSON `:schema' extraction and validation
;;     with optional `:schema-retries' repair turns.
;;   - Normalized `:usage' plist in `info'.
;; - Explicit error modes (never silently faked):
;;   - `:temperature' and `:max-tokens' on non-`gptel-agent' runtimes
;;     signal `:unsupported-parameter'.
;;   - `:tools' on non-`gptel-agent' runtimes signal `:unsupported-tools'
;;     unless `:allow-ephemeral-mcp' is non-nil (opt-in prototype that
;;     registers a temporary token-gated `mcpkit' role and tears it down
;;     on completion, error, abort, timeout, or buffer kill; fails closed
;;     with `:mcpkit-unavailable' when `mcpkit' is absent).
;;   - `:system' on non-`gptel-agent' runtimes cannot replace the harness
;;     system prompt; it is appended to the prompt and reported via
;;     `:system-mode' = `appended' in `info'.
;;
;; Note: the design plan refers to this helper conceptually as
;; `agent-request'.  The public symbol here uses the package prefix
;; `agent-shell-queue-request' for ELPA/package-lint compliance.
;;
;; Load-time pure: starts no timers, buffers, services, or processes.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-queue-runtime)

(declare-function gptel-tool-name "gptel-request" (tool))
(declare-function gptel-tool-description "gptel-request" (tool))
(declare-function gptel-tool-args "gptel-request" (tool))
(declare-function gptel-tool-function "gptel-request" (tool))
(declare-function gptel-tool-async "gptel-request" (tool))
(declare-function mcpkit-define-service "mcpkit" (name &rest args))
(declare-function mcpkit-remove-service "mcpkit" (name-or-service))
(declare-function mcpkit-service-tools "mcpkit" (service))
(declare-function make-mcpkit-tool "mcpkit" (&rest args))
(declare-function mcpkit-register-role-policy "mcpkit" (role &rest args))
(declare-function mcpkit-unregister-role-policy "mcpkit" (role))
(declare-function mcpkit--invalidate-snapshots "mcpkit" ())

(defvar agent-shell-queue-request--counter 0
  "Monotonic counter used to name ephemeral MCP services and roles.")

;;; Error Reporting

(defun agent-shell-queue-request--fail (on-error code message &optional info)
  "Report error CODE with MESSAGE via ON-ERROR, or signal `user-error'.
INFO is merged into the error payload passed to ON-ERROR."
  (let ((err (list :code code :message message)))
    (if (functionp on-error)
        (funcall on-error err (append info err))
      (user-error "%s (%s)" message code))
    nil))

;;; Capability Validation and Prompt Assembly

(defun agent-shell-queue-request--gptel-runtime-p (runtime-id)
  "Return non-nil when RUNTIME-ID denotes the `gptel-agent' runtime."
  (eq runtime-id 'gptel-agent))

(defun agent-shell-queue-request--mcpkit-available-p ()
  "Return non-nil when `mcpkit' ephemeral registration APIs are available."
  (and (fboundp 'mcpkit-define-service)
       (fboundp 'mcpkit-remove-service)
       (fboundp 'mcpkit-service-tools)
       (fboundp 'make-mcpkit-tool)
       (fboundp 'mcpkit-register-role-policy)
       (fboundp 'mcpkit-unregister-role-policy)))

(defun agent-shell-queue-request--validate-options
    (prompt runtime-id temperature max-tokens tools allow-ephemeral-mcp
            has-temp has-max-tokens)
  "Validate PROMPT and request options for RUNTIME-ID.
TEMPERATURE, MAX-TOKENS, TOOLS, and ALLOW-EPHEMERAL-MCP are checked
against RUNTIME-ID capabilities; HAS-TEMP and HAS-MAX-TOKENS indicate
explicitly supplied keyword arguments.  Returns nil when valid, or a
cons (ERROR-CODE . MESSAGE)."
  (let ((gptel-p (agent-shell-queue-request--gptel-runtime-p runtime-id)))
    (cond
     ((or (not (stringp prompt)) (string-empty-p (string-trim prompt)))
      (cons :invalid-prompt "Prompt must be a non-empty string"))
     ((and (not gptel-p) has-temp (not (null temperature)))
      (cons :unsupported-parameter
            (format "Runtime `%s' does not support :temperature" runtime-id)))
     ((and (not gptel-p) has-max-tokens (not (null max-tokens)))
      (cons :unsupported-parameter
            (format "Runtime `%s' does not support :max-tokens" runtime-id)))
     ((and (not gptel-p) tools (not allow-ephemeral-mcp))
      (cons :unsupported-tools
            (format
             "Runtime `%s' cannot invoke raw Elisp :tools directly; pass :allow-ephemeral-mcp t or expose via mcpkit"
             runtime-id)))
     ((and (not gptel-p) tools allow-ephemeral-mcp
           (not (agent-shell-queue-request--mcpkit-available-p)))
      (cons :mcpkit-unavailable
            "Ephemeral MCP tool exposure requested, but mcpkit is unavailable"))
     (t nil))))

(defun agent-shell-queue-request--schema-instructions (schema)
  "Render strict JSON response instructions for SCHEMA."
  (let ((json-schema
         (condition-case nil
             (json-serialize (agent-shell-queue-request--plist-to-json schema))
           (error (prin1-to-string schema)))))
    (concat
     "\n\nRespond ONLY with valid JSON matching this schema inside a "
     "```json fenced code block (no extra prose):\n```json\n"
     json-schema
     "\n```")))

(defun agent-shell-queue-request--plist-to-json (obj)
  "Convert keyword plist OBJ recursively into an alist suitable for JSON."
  (cond
   ((null obj) nil)
   ((and (listp obj) (keywordp (car obj)))
    (let (alist)
      (while obj
        (let ((key (intern (substring (symbol-name (pop obj)) 1)))
              (val (pop obj)))
          (push (cons key (agent-shell-queue-request--plist-to-json val))
                alist)))
      (nreverse alist)))
   ((listp obj)
    (apply #'vector
           (seq-map #'agent-shell-queue-request--plist-to-json obj)))
   (t obj)))

(defun agent-shell-queue-request--system-mode (runtime-id system)
  "Return `native', `appended', or nil for SYSTEM on RUNTIME-ID."
  (cond
   ((null system) nil)
   ((agent-shell-queue-request--gptel-runtime-p runtime-id) 'native)
   (t 'appended)))

(defun agent-shell-queue-request--assemble-prompt
    (prompt runtime-id system schema)
  "Assemble PROMPT text for RUNTIME-ID with SYSTEM and SCHEMA.
Returns a cons (TEXT . SYSTEM-MODE)."
  (let* ((sys-mode (agent-shell-queue-request--system-mode runtime-id system))
         (parts (if (eq sys-mode 'appended)
                    (list (format "Additional instructions:\n%s\n\n%s"
                                  system prompt))
                  (list prompt))))
    (when schema
      (setq parts (append parts
                          (list (agent-shell-queue-request--schema-instructions
                                 schema)))))
    (cons (string-join parts "") sys-mode)))

;;; JSON Extraction and Schema Validation

(defun agent-shell-queue-request--extract-json-text (text)
  "Extract candidate JSON string from response TEXT, or nil."
  (when (stringp text)
    (let ((trimmed (string-trim text)))
      (cond
       ((string-match "```json[[:space:]]*\n\\(\\(?:.\\|\n\\)*?\\)```" trimmed)
        (string-trim (match-string 1 trimmed)))
       ((string-match "```[[:space:]]*\n\\(\\(?:.\\|\n\\)*?\\)```" trimmed)
        (string-trim (match-string 1 trimmed)))
       ((or (string-prefix-p "{" trimmed)
            (string-prefix-p "[" trimmed))
        trimmed)
       (t nil)))))

(defun agent-shell-queue-request--schema-get (schema key)
  "Look up KEY (keyword or symbol) in plist or alist SCHEMA."
  (let* ((name (if (keywordp key)
                   (substring (symbol-name key) 1)
                 (symbol-name key)))
         (kw (intern (concat ":" name)))
         (sym (intern name)))
    (cond
     ((and (listp schema) (keywordp (car schema)))
      (plist-get schema kw))
     ((and (listp schema) (consp (car schema)))
      (or (cdr (assoc name schema))
          (cdr (assq sym schema))
          (cdr (assq kw schema))))
     (t nil))))

(defun agent-shell-queue-request--json-type-match-p (val expected)
  "Return non-nil when decoded JSON VAL satisfies EXPECTED type name."
  (pcase (if (symbolp expected) (symbol-name expected) expected)
    ("object" (and (listp val) (or (null val) (consp (car val)))))
    ("array" (or (vectorp val)
                 (and (listp val) (or (null val) (not (consp (car val)))))))
    ("string" (stringp val))
    ("integer" (integerp val))
    ("number" (numberp val))
    ("boolean" (or (eq val t) (eq val :false)))
    ("null" (null val))
    (_ t)))

(defun agent-shell-queue-request--schema-pairs (props)
  "Normalize object schema PROPS (plist or alist) into (NAME . SCHEMA) pairs."
  (if (not (and (listp props) (keywordp (car props))))
      props
    (let (out
          (rem props))
      (while rem
        (let ((k (pop rem))
              (v (pop rem)))
          (push (cons (substring (symbol-name k) 1) v) out)))
      (nreverse out))))

(defun agent-shell-queue-request--validate-object (val schema path)
  "Validate JSON object alist VAL against object SCHEMA at PATH."
  (let ((required (agent-shell-queue-request--schema-get schema :required))
        (props (agent-shell-queue-request--schema-get schema :properties))
        (errors nil))
    (dolist (req (if (vectorp required) (append required nil) required))
      (let* ((req-name (if (symbolp req) (symbol-name req) req))
             (req-sym (intern req-name)))
        (unless (or (assoc req-name val) (assq req-sym val))
          (push (format "%s: missing required property `%s'" path req-name)
                errors))))
    (dolist (pair (agent-shell-queue-request--schema-pairs props))
      (let* ((pname (if (symbolp (car pair))
                        (symbol-name (car pair))
                      (car pair)))
             (pschema (cdr pair))
             (entry (or (assoc pname val)
                        (assq (intern pname) val))))
        (when entry
          (when-let* ((sub-err
                       (agent-shell-queue-request--validate-schema
                        (cdr entry) pschema
                        (format "%s.%s" path pname))))
            (push sub-err errors)))))
    (when errors
      (string-join (nreverse errors) "; "))))

(defun agent-shell-queue-request--validate-schema (val schema &optional path)
  "Validate decoded JSON VAL against minimal JSON SCHEMA at PATH.
Returns nil when valid, or an error description string."
  (let ((loc (or path "$"))
        (expected (agent-shell-queue-request--schema-get schema :type)))
    (cond
     ((and expected
           (not (agent-shell-queue-request--json-type-match-p val expected)))
      (format "%s: expected %s, got %S" loc expected val))
     ((equal (if (symbolp expected) (symbol-name expected) expected) "object")
      (agent-shell-queue-request--validate-object val schema loc))
     ((equal (if (symbolp expected) (symbol-name expected) expected) "array")
      (when-let* ((item-schema (agent-shell-queue-request--schema-get
                                schema :items)))
        (let ((items (if (vectorp val) (append val nil) val))
              (idx 0)
              (err nil))
          (while (and items (not err))
            (setq err (agent-shell-queue-request--validate-schema
                       (car items) item-schema (format "%s[%d]" loc idx)))
            (setq items (cdr items)
                  idx (1+ idx)))
          err)))
     (t nil))))

(defun agent-shell-queue-request--parse-and-validate (text schema)
  "Extract, parse, and validate JSON in TEXT against SCHEMA.
Returns a plist (:ok t :value PARSED) or (:ok nil :error MSG)."
  (let ((json-str (agent-shell-queue-request--extract-json-text text)))
    (if (not json-str)
        (list :ok nil :error "No JSON payload found in response")
      (condition-case err
          (let* ((parsed (json-parse-string
                          json-str
                          :object-type 'alist
                          :array-type 'list
                          :null-object nil
                          :false-object :false))
                 (schema-err (agent-shell-queue-request--validate-schema
                              parsed schema "$")))
            (if schema-err
                (list :ok nil :error schema-err)
              (list :ok t :value parsed)))
        (json-parse-error
         (list :ok nil
               :error (format "JSON parse error: %s"
                              (error-message-string err))))))))

;;; Ephemeral MCP Exposure Prototype

(defun agent-shell-queue-request--make-ephemeral-token ()
  "Generate a fresh random bearer token string for ephemeral MCP access."
  (secure-hash 'sha256
               (format "%s:%s:%s:%s"
                       (emacs-pid)
                       (float-time)
                       (cl-incf agent-shell-queue-request--counter)
                       (random most-positive-fixnum))))

(defun agent-shell-queue-request--tool-args-to-schema (args)
  "Convert a `gptel-tool' ARGS plist list into a JSON Schema plist."
  (let ((props nil)
        (required nil))
    (dolist (arg args)
      (let* ((raw-name (plist-get arg :name))
             (name (if (symbolp raw-name) (symbol-name raw-name) raw-name))
             (type (or (plist-get arg :type) 'string))
             (type-str (if (symbolp type) (symbol-name type) type))
             (desc (plist-get arg :description))
             (schema (list :type type-str)))
        (when desc
          (setq schema (plist-put schema :description desc)))
        (push (cons name schema) props)
        (unless (plist-get arg :optional)
          (push name required))))
    (list :type "object"
          :properties (nreverse props)
          :required (nreverse required))))

(defun agent-shell-queue-request--tool-to-mcpkit (tool service-sym)
  "Convert a `gptel-tool' struct or plist TOOL for SERVICE-SYM.
Returns a cons (NAME . MCPKIT-TOOL)."
  (let* ((plist-p (and (listp tool) (keywordp (car tool))))
         (name (if plist-p
                   (plist-get tool :name)
                 (and (fboundp 'gptel-tool-name) (gptel-tool-name tool))))
         (desc (or (if plist-p
                       (plist-get tool :description)
                     (and (fboundp 'gptel-tool-description)
                          (gptel-tool-description tool)))
                   ""))
         (args (if plist-p
                   (plist-get tool :args)
                 (and (fboundp 'gptel-tool-args) (gptel-tool-args tool))))
         (fn (if plist-p
                 (plist-get tool :function)
               (and (fboundp 'gptel-tool-function) (gptel-tool-function tool))))
         (async-p (if plist-p
                      (plist-get tool :async)
                    (and (fboundp 'gptel-tool-async) (gptel-tool-async tool)))))
    (unless (and (stringp name) (not (string-empty-p name)) (functionp fn))
      (user-error "Invalid ephemeral tool spec: %S" tool))
    (let* ((arg-names (seq-map (lambda (a)
                                 (let ((n (plist-get a :name)))
                                   (if (symbolp n) (symbol-name n) n)))
                               args))
           (handler
            (if async-p
                (lambda (decoded done)
                  (let ((vals (seq-map (lambda (n)
                                         (cdr (or (assoc n decoded)
                                                  (assq (intern n) decoded)
                                                  (assq (intern (concat ":" n))
                                                        decoded))))
                                       arg-names)))
                    (apply fn done vals)))
              (lambda (decoded done)
                (let ((vals (seq-map (lambda (n)
                                       (cdr (or (assoc n decoded)
                                                (assq (intern n) decoded)
                                                (assq (intern (concat ":" n))
                                                      decoded))))
                                     arg-names)))
                  (funcall done (apply fn vals)))))))
      (cons name
            (make-mcpkit-tool
             :name name
             :description desc
             :input-schema (agent-shell-queue-request--tool-args-to-schema args)
             :handler handler
             :async t
             :service service-sym)))))

(defun agent-shell-queue-request--teardown-ephemeral-mcp (state)
  "Idempotently unregister ephemeral MCP service and role policy in STATE."
  (when (and state (not (plist-get state :torn-down)))
    (plist-put state :torn-down t)
    (let ((svc (plist-get state :service))
          (role (plist-get state :role)))
      (when (and svc (fboundp 'mcpkit-remove-service))
        (ignore-errors (mcpkit-remove-service svc)))
      (when (and role (fboundp 'mcpkit-unregister-role-policy))
        (ignore-errors (mcpkit-unregister-role-policy role)))
      (when (fboundp 'mcpkit--invalidate-snapshots)
        (ignore-errors (mcpkit--invalidate-snapshots))))
    t))

(defun agent-shell-queue-request--setup-ephemeral-mcp (tools)
  "Register TOOLS on a temporary token-gated `mcpkit' service and role.
Returns a state plist with `:service', `:role', `:token', `:tool-names',
and `:torn-down'."
  (unless (agent-shell-queue-request--mcpkit-available-p)
    (user-error "Cannot expose ephemeral MCP tools: mcpkit is unavailable"))
  (let* ((seq-id (cl-incf agent-shell-queue-request--counter))
         (svc-sym (intern (format "ephemeral-req-%d" seq-id)))
         (role-sym svc-sym)
         (token (agent-shell-queue-request--make-ephemeral-token))
         (state (list :service svc-sym
                      :role role-sym
                      :token token
                      :tool-names nil
                      :torn-down nil))
         (tool-names nil))
    (condition-case err
        (let ((svc (mcpkit-define-service
                    svc-sym
                    :description "Ephemeral request-scoped Elisp tools.")))
          (dolist (tool tools)
            (let* ((pair (agent-shell-queue-request--tool-to-mcpkit
                          tool svc-sym))
                   (tname (car pair))
                   (mcp-tool (cdr pair)))
              (map-put! (mcpkit-service-tools svc) tname mcp-tool)
              (push tname tool-names)))
          (setq tool-names (nreverse tool-names))
          (plist-put state :tool-names tool-names)
          (mcpkit-register-role-policy
           role-sym
           :allowed-services (list svc-sym)
           :allowed-tools tool-names
           :token token)
          (when (fboundp 'mcpkit--invalidate-snapshots)
            (mcpkit--invalidate-snapshots))
          state)
      (error
       (agent-shell-queue-request--teardown-ephemeral-mcp state)
       (signal (car err) (cdr err))))))

;;; Spawn and Event Wiring Helpers

(defun agent-shell-queue-request--plist-put-present (plist pairs)
  "Return PLIST extended with non-nil (KEY . VAL) entries from PAIRS."
  (dolist (pair pairs plist)
    (unless (null (cdr pair))
      (setq plist (plist-put plist (car pair) (cdr pair))))))

(defun agent-shell-queue-request--build-spawn-spec
    (runtime-id cwd model display temperature max-tokens system tools preset
                task-profile permission-profile allowed-commands
                denied-command-regexps mcp-enabled mcp-services mcp-gated role
                eph-state)
  "Construct spawn spec plist for RUNTIME-ID.
Forwards CWD, MODEL, DISPLAY, TEMPERATURE, MAX-TOKENS, SYSTEM, TOOLS,
PRESET, TASK-PROFILE, PERMISSION-PROFILE, ALLOWED-COMMANDS,
DENIED-COMMAND-REGEXPS, MCP-ENABLED, MCP-SERVICES, MCP-GATED, ROLE, and
EPH-STATE to `agent-shell-queue-runtime-spawn' as supported."
  (let* ((base (list :runtime runtime-id
                     :dir (or cwd default-directory)
                     :headless t
                     :display (or display :background)))
         (common (list (cons :model-id model)
                       (cons :permission-profile permission-profile)
                       (cons :role (or (plist-get eph-state :role) role))
                       (cons :mcp-token (plist-get eph-state :token))))
         (gptel-opts (when (agent-shell-queue-request--gptel-runtime-p runtime-id)
                       (list (cons :temperature temperature)
                             (cons :max-tokens max-tokens)
                             (cons :system system)
                             (cons :allowed-tools tools)
                             (cons :preset preset)
                             (cons :task-profile task-profile)
                             (cons :allowed-commands allowed-commands)
                             (cons :denied-command-regexps denied-command-regexps)
                             (cons :mcp-enabled mcp-enabled)
                             (cons :mcp-services mcp-services)
                             (cons :mcp-gated mcp-gated)))))
    (agent-shell-queue-request--plist-put-present
     base (append common gptel-opts))))

(defun agent-shell-queue-request--resolve-runtime (runtime buffer)
  "Resolve target `agent-shell-queue-runtime' from RUNTIME or BUFFER."
  (cond
   ((agent-shell-queue-runtime-p runtime) runtime)
   (runtime (agent-shell-queue-get-runtime runtime))
   ((buffer-live-p buffer)
    (or (agent-shell-queue-runtime-for-buffer buffer)
        (agent-shell-queue-runtime-for-spec nil)))
   (t (agent-shell-queue-runtime-for-spec nil))))

(defun agent-shell-queue-request--handle-done
    (ctx raw info finish-fn)
  "Handle successful turn RAW with INFO using request state CTX.
Calls FINISH-FN before invoking user callback on terminal outcomes."
  (let ((schema (plist-get ctx :schema))
        (callback (plist-get ctx :callback))
        (on-error (plist-get ctx :on-error)))
    (if (not schema)
        (progn
          (funcall finish-fn)
          (when (functionp callback)
            (funcall callback raw info)))
      (let ((check (agent-shell-queue-request--parse-and-validate raw schema)))
        (cond
         ((plist-get check :ok)
          (funcall finish-fn)
          (when (functionp callback)
            (funcall callback (plist-get check :value) info)))
         ((> (plist-get ctx :retries-left) 0)
          (plist-put ctx :retries-left (1- (plist-get ctx :retries-left)))
          (let ((repair (format "Previous JSON failed validation (%s). %s"
                                (plist-get check :error)
                                (agent-shell-queue-request--schema-instructions
                                 schema))))
            (plist-put ctx :start-token
                       (agent-shell-queue-runtime-call
                        (plist-get ctx :rt) 'submit (plist-get ctx :buf) repair
                        (list :display (plist-get ctx :display))))))
         (t
          (funcall finish-fn)
          (agent-shell-queue-request--fail
           on-error :schema-mismatch (plist-get check :error) info)))))))

(defun agent-shell-queue-request--dispatch-event (ctx payload finish-fn)
  "Process normalized turn-complete PAYLOAD for request CTX.
FINISH-FN marks the request finished and executes cleanup."
  (unless (plist-get ctx :finished)
    (let* ((rt (plist-get ctx :rt))
           (buf (plist-get ctx :buf))
           (status (or (and (listp payload) (plist-get payload :status)) 'done))
           (raw (agent-shell-queue-request--response-text
                 rt buf (plist-get ctx :start-token) payload))
           (usage (or (and (listp payload) (plist-get payload :usage))
                      (and (buffer-live-p buf)
                           (agent-shell-queue-runtime--slot-usage rt)
                           (agent-shell-queue-runtime-call rt 'usage buf))))
           (info (list :runtime (plist-get ctx :rt-id)
                       :buffer buf
                       :status status
                       :system-mode (plist-get ctx :sys-mode)
                       :usage usage
                       :raw-response raw
                       :ephemeral-mcp
                       (plist-get (plist-get ctx :eph-state) :tool-names)))
           (on-error (plist-get ctx :on-error)))
      (pcase status
        ('aborted
         (funcall finish-fn)
         (when (functionp on-error)
           (funcall on-error
                    (list :code :aborted :message "Request aborted") info)))
        ('error
         (funcall finish-fn)
         (when (functionp on-error)
           (let ((emsg (or (and (listp payload) (plist-get payload :error))
                           "Runtime request error")))
             (funcall on-error
                      (list :code :runtime-error :message (format "%s" emsg))
                      info))))
        (_
         (agent-shell-queue-request--handle-done ctx raw info finish-fn))))))

(defun agent-shell-queue-request--response-text (rt buf start-token payload)
  "Extract response text from PAYLOAD or via RT on BUF from START-TOKEN."
  (cond
   ((and (listp payload) (plist-member payload :response)
         (stringp (plist-get payload :response)))
    (plist-get payload :response))
   ((and (buffer-live-p buf)
         (agent-shell-queue-runtime--slot-extract-response rt))
    (agent-shell-queue-runtime-call rt 'extract-response buf start-token))
   (t "")))

;;; Public Request Facade

;;;###autoload
(cl-defun agent-shell-queue-request
    (prompt &key runtime buffer cwd model schema (schema-retries 0)
            callback on-error tools allow-ephemeral-mcp
            (temperature nil temperature-supplied-p)
            (max-tokens nil max-tokens-supplied-p)
            system display timeout preset task-profile permission-profile
            allowed-commands denied-command-regexps
            mcp-enabled mcp-services mcp-gated role)
  "Submit PROMPT to a session runtime with a `gptel-request'-style callback.
RUNTIME selects a registered `agent-shell-queue-runtime' ID (default
`agent-shell-queue-default-runtime').  BUFFER reuses an existing live
session buffer instead of spawning a fresh headless session.  CWD,
MODEL, DISPLAY, TIMEOUT, PRESET, TASK-PROFILE, PERMISSION-PROFILE,
ALLOWED-COMMANDS, DENIED-COMMAND-REGEXPS, MCP-ENABLED, MCP-SERVICES,
MCP-GATED, and ROLE configure the spawned session.

CALLBACK receives `(RESPONSE INFO)' on success; when SCHEMA is non-nil,
RESPONSE is the validated parsed JSON value (alist/list) and INFO carries
`:raw-response'.  SCHEMA-RETRIES controls how many repair turns are
attempted on schema validation failure.  ON-ERROR receives `(ERR INFO)'
where ERR is a plist `(:code SYM :message STR)' on validation errors,
runtime errors, aborts, timeouts, or schema mismatches.  When ON-ERROR
is nil, validation errors signal `user-error'.

Explicit error modes:
- TEMPERATURE and MAX-TOKENS fail with `:unsupported-parameter' on
  non-`gptel-agent' runtimes.
- TOOLS fails with `:unsupported-tools' on non-`gptel-agent' runtimes
  unless ALLOW-EPHEMERAL-MCP is non-nil, which registers an ephemeral
  token-gated `mcpkit' role and tears it down on turn completion, error,
  abort, timeout, or buffer kill (failing closed with
  `:mcpkit-unavailable' if `mcpkit' is absent).
- SYSTEM is appended on non-`gptel-agent' runtimes rather than
  replacing the built-in harness system prompt.

Returns a handle plist containing `:buffer', `:runtime', `:subscription',
`:start-token', `:ephemeral-mcp', `:abort', and `:cleanup'."
  (let* ((rt (agent-shell-queue-request--resolve-runtime runtime buffer))
         (rt-id (and rt (agent-shell-queue-runtime--slot-id rt))))
    (unless rt
      (cl-return-from agent-shell-queue-request
        (agent-shell-queue-request--fail
         on-error :unknown-runtime
         (format "Unknown session runtime: %S" runtime))))
    (when-let* ((val-err
                 (agent-shell-queue-request--validate-options
                  prompt rt-id temperature max-tokens tools
                  allow-ephemeral-mcp temperature-supplied-p
                  max-tokens-supplied-p)))
      (cl-return-from agent-shell-queue-request
        (agent-shell-queue-request--fail
         on-error (car val-err) (cdr val-err) (list :runtime rt-id))))
    (let* ((assembled (agent-shell-queue-request--assemble-prompt
                       prompt rt-id system schema))
           (eff-prompt (car assembled))
           (eff-display (or display :background))
           (ctx (list :rt rt
                      :rt-id rt-id
                      :buf buffer
                      :display eff-display
                      :sys-mode (cdr assembled)
                      :schema schema
                      :retries-left (or schema-retries 0)
                      :callback callback
                      :on-error on-error
                      :eph-state nil
                      :sub nil
                      :timer nil
                      :kill-fn nil
                      :start-token nil
                      :finished nil))
           (owned-buf nil)
           (cleanup nil)
           (finish-fn nil)
           (terminate-fn nil))
      (setq cleanup
            (lambda ()
              (when-let* ((tmr (plist-get ctx :timer)))
                (cancel-timer tmr)
                (plist-put ctx :timer nil))
              (when-let* ((sub (plist-get ctx :sub))
                          (buf (plist-get ctx :buf))
                          ((buffer-live-p buf))
                          ((agent-shell-queue-runtime--slot-unsubscribe rt)))
                (ignore-errors
                  (agent-shell-queue-runtime-call rt 'unsubscribe buf sub))
                (plist-put ctx :sub nil))
              (when-let* ((kfn (plist-get ctx :kill-fn))
                          (buf (plist-get ctx :buf))
                          ((buffer-live-p buf)))
                (with-current-buffer buf
                  (remove-hook 'kill-buffer-hook kfn t))
                (plist-put ctx :kill-fn nil))
              (when-let* ((eph (plist-get ctx :eph-state)))
                (agent-shell-queue-request--teardown-ephemeral-mcp eph))))
      (setq finish-fn
            (lambda ()
              (plist-put ctx :finished t)
              (funcall cleanup)))
      (setq terminate-fn
            (lambda (code msg status interrupt-p)
              (unless (plist-get ctx :finished)
                (funcall finish-fn)
                (when (and interrupt-p (buffer-live-p (plist-get ctx :buf))
                           (agent-shell-queue-runtime--slot-interrupt rt))
                  (ignore-errors
                    (agent-shell-queue-runtime-call
                     rt 'interrupt (plist-get ctx :buf) t)))
                (when (functionp on-error)
                  (funcall on-error (list :code code :message msg)
                           (list :runtime rt-id
                                 :buffer (plist-get ctx :buf)
                                 :status status
                                 :system-mode (plist-get ctx :sys-mode))))
                t)))
      (condition-case err
          (progn
            (when (and tools allow-ephemeral-mcp
                       (not (agent-shell-queue-request--gptel-runtime-p rt-id)))
              (plist-put ctx :eph-state
                         (agent-shell-queue-request--setup-ephemeral-mcp tools)))
            (unless (buffer-live-p (plist-get ctx :buf))
              (let ((spawn-spec
                     (agent-shell-queue-request--build-spawn-spec
                      rt-id cwd model eff-display temperature max-tokens system
                      tools preset task-profile permission-profile
                      allowed-commands denied-command-regexps
                      mcp-enabled mcp-services mcp-gated role
                      (plist-get ctx :eph-state))))
                (plist-put ctx :buf
                           (agent-shell-queue-runtime-call rt 'spawn spawn-spec))
                (setq owned-buf t)))
            (unless (buffer-live-p (plist-get ctx :buf))
              (error "Failed to spawn session buffer for runtime `%s'" rt-id))
            (let ((buf (plist-get ctx :buf))
                  (kill-fn (lambda ()
                             (funcall terminate-fn :aborted
                                      "Session buffer was killed" 'aborted nil))))
              (plist-put ctx :kill-fn kill-fn)
              (with-current-buffer buf
                (add-hook 'kill-buffer-hook kill-fn nil t))
              (plist-put ctx :sub
                         (agent-shell-queue-runtime-call
                          rt 'subscribe buf 'turn-complete
                          (lambda (payload)
                            (agent-shell-queue-request--dispatch-event
                             ctx payload finish-fn))))
              (when (and (numberp timeout) (> timeout 0))
                (plist-put ctx :timer
                           (run-with-timer
                            timeout nil
                            (lambda ()
                              (funcall terminate-fn :timeout
                                       (format "Request timed out after %ss" timeout)
                                       'timeout t)))))
              (plist-put ctx :start-token
                         (agent-shell-queue-runtime-call
                          rt 'submit buf eff-prompt
                          (list :display eff-display)))
              (list :buffer buf
                    :runtime rt-id
                    :owned-buffer owned-buf
                    :subscription (plist-get ctx :sub)
                    :start-token (plist-get ctx :start-token)
                    :ephemeral-mcp (plist-get ctx :eph-state)
                    :cleanup cleanup
                    :abort (lambda ()
                             (funcall terminate-fn :aborted
                                      "Request aborted" 'aborted t)))))
        (error
         (funcall finish-fn)
         (signal (car err) (cdr err)))))))

(provide 'agent-shell-queue-request)
;;; agent-shell-queue-request.el ends here
