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
        :handler (lambda (args)
                   (agent-shell-queue-train-list (plist-get args :state))))
      (mcpkit-register-tool 'asq_train_status 'asq
        :description "Inspect one durable train by ID without side effects."
        :input-schema '(:type "object"
                        :properties (:id (:type "string"))
                        :required ["id"])
        :handler (lambda (args)
                   (or (agent-shell-queue-train-status (plist-get args :id))
                       (agent-shell-queue-train-make-outcome 'invalid :reason "train-not-found"))))
      (mcpkit-register-tool 'asq_train_control 'asq
        :description "Control a staged/active/paused train (activate, pause, resume, cancel) with revision check."
        :input-schema '(:type "object"
                        :properties (:id (:type "string")
                                     :action (:type "string"
                                              :enum ["activate" "pause" "resume" "cancel"])
                                     :expected_revision (:type "integer")
                                     :interrupt (:type "string" :enum ["after-turn" "interrupt"]))
                        :required ["id" "action"])
        :handler (lambda (args)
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
                               'invalid :reason (format "unknown-action:%s" other)))))))
      (mcpkit-register-tool 'asq_train_propose_tasks 'asq
        :description "Propose a validated task graph patch for human review (never auto-approves)."
        :input-schema '(:type "object"
                        :properties (:id (:type "string")
                                     :expected_revision (:type "integer")
                                     :patch (:type "object"))
                        :required ["id" "patch"])
        :handler (lambda (args)
                   (agent-shell-queue-train-add-tasks
                    (plist-get args :id)
                    (plist-get args :patch)
                    :expected-revision (plist-get args :expected_revision)
                    :authorized-p nil)))
      (mcpkit-register-tool 'asq_event_publish 'asq
        :description "Publish a typed event to the durable inbox with caller capability checks."
        :input-schema '(:type "object"
                        :properties (:event (:type "object"))
                        :required ["event"])
        :handler (lambda (args)
                   (agent-shell-queue-train-publish-event-checked
                    (plist-get args :event) 'agent)))
      (mcpkit-register-tool 'asq_result_submit 'asq
        :description "Submit a structured partial or final attempt result using the claimed execution token. Recorded does not mean verified."
        :input-schema '(:type "object"
                        :properties (:result (:type "object"))
                        :required ["result"])
        :handler (lambda (args)
                   (agent-shell-queue-submit-result (plist-get args :result))))
      (mcpkit-register-tool 'asq_dispatch_status 'asq
        :description "Look up a durable dispatch token (returns not-found, found, or ambiguous)."
        :input-schema '(:type "object"
                        :properties (:token (:type "string"))
                        :required ["token"])
        :handler (lambda (args)
                   (agent-shell-queue-find-dispatch (plist-get args :token)))))
   t))

(provide 'agent-shell-queue-train-mcp)
;;; agent-shell-queue-train-mcp.el ends here
