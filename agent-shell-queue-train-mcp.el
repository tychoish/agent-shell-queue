;;; agent-shell-queue-train-mcp.el --- Train MCP tools -*- lexical-binding: t; -*-

;;; Commentary:
;; MCP tool registration and event publication authorization for durable
;; trains on the `asq' service.
;;
;; Load-time pure: call `agent-shell-queue-train-mcp-register' to expose tools.

;;; Code:

(require 'agent-shell-queue-train)
(require 'agent-shell-queue-dispatcher)

(declare-function mcpkit-register-tool "mcpkit" (&rest args))
(declare-function mcpkit-get-service "mcpkit" (name-or-service))
(declare-function agent-shell-queue-fleet-spawn-session
                  "agent-shell-queue-fleet" (&rest args))
(declare-function agent-shell-queue-dispatch-subagent
                  "agent-shell-queue-fleet" (&rest args))
(declare-function agent-shell-queue-fleet-steer-session
                  "agent-shell-queue-fleet" (session-id prompt &rest args))
(declare-function agent-shell-queue-fleet-session-status
                  "agent-shell-queue-fleet" (&optional session-id &rest args))
(defvar mcpkit--request-role)

;;; Caller Capability Gate for Event Publication

(defconst agent-shell-queue-train-agent-allowed-event-types
  '(task-waiting observation)
  "Event types an agent caller may publish via `asq_event_publish'.
Agents cannot spoof human decisions or CI observer events.")

(defun agent-shell-queue-train-publish-event-checked (event caller-role &optional state-dir)
  "Publish EVENT to durable inbox after enforcing CALLER-ROLE capability.
CALLER-ROLE is `agent', `adapter', or `human'."
  (let ((ev-type (agent-shell-queue-train--sym (plist-get event :type)))
        (source (plist-get event :source)))
    (cond
     ((and (eq caller-role 'agent)
           (not (memq ev-type agent-shell-queue-train-agent-allowed-event-types)))
      (agent-shell-queue-train-make-outcome
       'forbidden :reason (format "Agent caller cannot publish event type %S" ev-type)))
     ((and (eq caller-role 'agent)
           (member source '("human" "github" "hitl" "coordinator")))
      (agent-shell-queue-train-make-outcome
       'forbidden :reason (format "Agent caller cannot spoof source %S" source)))
     (t
      (agent-shell-queue-publish-event event state-dir)))))

;;; MCP Tool Registration

;;;###autoload
(defun agent-shell-queue-train-mcp-register ()
  "Register durable train MCP tools on the `asq' mcpkit service."
  (unless (and (fboundp 'mcpkit-register-tool)
               (fboundp 'mcpkit-get-service)
               (mcpkit-get-service 'asq))
    (user-error "Service `asq' is not registered in mcpkit"))
  (eval
   '(progn
      (mcpkit-register-tool 'asq_train_list 'asq
        :description "List durable work trains (plain records, never starts work)."
        :input-schema '(:type "object"
                        :properties (:state (:type "string"
                                             :description "Optional state filter (staged, active, paused, ...)")))
        (agent-shell-queue-train-list (plist-get args :state)))
      (mcpkit-register-tool 'asq_train_status 'asq
        :description "Inspect one durable train by ID without side effects."
        :input-schema '(:type "object"
                        :properties (:id (:type "string"))
                        :required ["id"])
        (or (agent-shell-queue-train-status (plist-get args :id))
            (agent-shell-queue-train-make-outcome 'invalid :reason "train-not-found")))
      (mcpkit-register-tool 'asq_train_control 'asq
        :description "Control a staged/active/paused train (activate, pause, resume, cancel) with revision check."
        :input-schema '(:type "object"
                        :properties (:id (:type "string")
                                     :action (:type "string"
                                              :enum ["activate" "pause" "resume" "cancel"])
                                     :expected_revision (:type "integer")
                                     :interrupt (:type "string" :enum ["after-turn" "interrupt"]))
                        :required ["id" "action"])
        (let ((id (plist-get args :id))
              (rev (plist-get args :expected_revision)))
          (pcase (plist-get args :action)
            ("activate" (agent-shell-queue-train-activate id :expected-revision rev))
            ("pause" (agent-shell-queue-train-pause id :expected-revision rev))
            ("resume" (agent-shell-queue-train-resume id :expected-revision rev))
            ("cancel" (agent-shell-queue-train-cancel
                       id :expected-revision rev
                       :interrupt (intern (or (plist-get args :interrupt) "after-turn"))))
            (other (agent-shell-queue-train-make-outcome
                    'invalid :reason (format "unknown-action:%s" other))))))
      (mcpkit-register-tool 'asq_train_propose_tasks 'asq
        :description "Propose a validated task graph patch for human review (never auto-approves)."
        :input-schema '(:type "object"
                        :properties (:id (:type "string")
                                     :expected_revision (:type "integer")
                                     :patch (:type "object"))
                        :required ["id" "patch"])
        (agent-shell-queue-train-add-tasks
         (plist-get args :id)
         (plist-get args :patch)
         :expected-revision (plist-get args :expected_revision)
         :authorized-p nil))
      (mcpkit-register-tool 'asq_event_publish 'asq
        :description "Publish a typed event to the durable inbox with caller capability checks."
        :input-schema '(:type "object"
                        :properties (:event (:type "object"))
                        :required ["event"])
        (agent-shell-queue-train-publish-event-checked
         (plist-get args :event) 'agent))
      (mcpkit-register-tool 'asq_result_submit 'asq
        :description "Submit a structured partial or final attempt result using the claimed execution token. Recorded does not mean verified."
        :input-schema '(:type "object"
                        :properties (:result (:type "object"))
                        :required ["result"])
        (agent-shell-queue-submit-result (plist-get args :result)))
      (mcpkit-register-tool 'asq_dispatch_status 'asq
        :description "Look up a durable dispatch token (returns not-found, found, or ambiguous)."
        :input-schema '(:type "object"
                        :properties (:token (:type "string"))
                        :required ["token"])
        (agent-shell-queue-find-dispatch (plist-get args :token))))
   t))

;;; Fleet Session and Subagent Dispatch MCP Tools

(defconst agent-shell-queue-fleet-mcp-denied-roles
  '(leaf leaf-readonly leaf-worktree leaf-sandboxed)
  "Caller roles barred from spawning sessions or dispatching subagents.")

(defun agent-shell-queue-fleet-mcp--check-caller (caller-role action)
  "Return forbidden outcome plist if CALLER-ROLE cannot run ACTION, else nil."
  (when (and caller-role
             (memq (agent-shell-queue-train--sym caller-role)
                   agent-shell-queue-fleet-mcp-denied-roles))
    (agent-shell-queue-train-make-outcome
     'forbidden
     :reason (format "Caller role %S cannot invoke %s" caller-role action))))

;;;###autoload
(defun agent-shell-queue-fleet-mcp-register ()
  "Register fleet session spawn, dispatch, steer, and status tools on `asq'."
  (unless (and (fboundp 'mcpkit-register-tool)
               (fboundp 'mcpkit-get-service)
               (mcpkit-get-service 'asq))
    (user-error "Service `asq' is not registered in mcpkit"))
  (eval
   '(progn
      (mcpkit-register-tool 'asq_spawn_session 'asq
        :description "Spawn a fleet session locally or in an isolated sprite daemon."
        :input-schema '(:type "object"
                        :properties (:session_id (:type "string")
                                     :role (:type "string")
                                     :runtime (:type "string")
                                     :directory (:type "string")
                                     :worktree_policy (:type "string")
                                     :model_id (:type "string")
                                     :thought_level (:type "string")
                                     :permission_profile (:type "string")
                                     :parent_session_id (:type "string")
                                     :train_id (:type "string")
                                     :task_id (:type "string")
                                     :sprite_name (:type "string")))
        (or (agent-shell-queue-fleet-mcp--check-caller
             (bound-and-true-p mcpkit--request-role) "asq_spawn_session")
            (progn
              (require 'agent-shell-queue-fleet)
              (agent-shell-queue-fleet-spawn-session
               :session-id (plist-get args :session_id)
               :role (agent-shell-queue-train--sym (or (plist-get args :role) 'leaf))
               :runtime (agent-shell-queue-train--sym (plist-get args :runtime))
               :directory (plist-get args :directory)
               :worktree-policy (agent-shell-queue-train--sym
                                 (plist-get args :worktree_policy))
               :model-id (plist-get args :model_id)
               :thought-level (plist-get args :thought_level)
               :permission-profile (agent-shell-queue-train--sym
                                    (plist-get args :permission_profile))
               :parent-session-id (plist-get args :parent_session_id)
               :train-id (plist-get args :train_id)
               :task-id (plist-get args :task_id)
               :sprite-name (plist-get args :sprite_name)
               :headless t))))
      (mcpkit-register-tool 'asq_dispatch_task 'asq
        :description "Spawn or claim a leaf session and dispatch a bounded task."
        :input-schema '(:type "object"
                        :properties (:train_id (:type "string")
                                     :task_id (:type "string")
                                     :objective (:type "string")
                                     :directory (:type "string")
                                     :worktree_policy (:type "string")
                                     :role (:type "string")
                                     :runtime (:type "string")
                                     :model_tier (:type "string")
                                     :model_id (:type "string")
                                     :permission_profile (:type "string")
                                     :task_source_ref (:type "string")
                                     :denote_links (:type "array"
                                                    :items (:type "string"))
                                     :verify_command (:type "string")
                                     :parent_session_id (:type "string")
                                     :sprite_name (:type "string")
                                     :read_only (:type "boolean")))
        (or (agent-shell-queue-fleet-mcp--check-caller
             (bound-and-true-p mcpkit--request-role) "asq_dispatch_task")
            (progn
              (require 'agent-shell-queue-fleet)
              (agent-shell-queue-dispatch-subagent
               :train-id (plist-get args :train_id)
               :task-id (plist-get args :task_id)
               :objective (plist-get args :objective)
               :directory (plist-get args :directory)
               :worktree-policy (agent-shell-queue-train--sym
                                 (plist-get args :worktree_policy))
               :role (agent-shell-queue-train--sym (or (plist-get args :role) 'leaf))
               :runtime (agent-shell-queue-train--sym (plist-get args :runtime))
               :model-tier (agent-shell-queue-train--sym
                            (plist-get args :model_tier))
               :model-id (plist-get args :model_id)
               :permission-profile (agent-shell-queue-train--sym
                                    (plist-get args :permission_profile))
               :task-source-ref (plist-get args :task_source_ref)
               :denote-links (append (plist-get args :denote_links) nil)
               :verify-command (plist-get args :verify_command)
               :parent-session-id (plist-get args :parent_session_id)
               :sprite-name (plist-get args :sprite_name)
               :read-only (eq (plist-get args :read_only) t)))))
      (mcpkit-register-tool 'asq_steer_session 'asq
        :description "Steer a running fleet session via native steer or queue fallback."
        :input-schema '(:type "object"
                        :properties (:session_id (:type "string")
                                     :prompt (:type "string")
                                     :mode (:type "string"))
                        :required ["session_id" "prompt"])
        (or (agent-shell-queue-fleet-mcp--check-caller
             (bound-and-true-p mcpkit--request-role) "asq_steer_session")
            (progn
              (require 'agent-shell-queue-fleet)
              (agent-shell-queue-fleet-steer-session
               (plist-get args :session_id)
               (plist-get args :prompt)
               :mode (agent-shell-queue-train--sym (plist-get args :mode))))))
      (mcpkit-register-tool 'asq_session_status 'asq
        :description "Inspect one fleet session or list active fleet sessions."
        :input-schema '(:type "object"
                        :properties (:session_id (:type "string")
                                     :role (:type "string")
                                     :train_id (:type "string")
                                     :instance_id (:type "string")))
        (progn
          (require 'agent-shell-queue-fleet)
          (agent-shell-queue-fleet-session-status
           (plist-get args :session_id)
           :role (agent-shell-queue-train--sym (plist-get args :role))
           :train-id (plist-get args :train_id)
           :instance-id (plist-get args :instance_id)))))
   t))

(provide 'agent-shell-queue-train-mcp)
;;; agent-shell-queue-train-mcp.el ends here
