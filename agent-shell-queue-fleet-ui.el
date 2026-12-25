;;; agent-shell-queue-fleet-ui.el --- Live *agent-fleet* dashboard -*- lexical-binding: t; -*-

;;; Commentary:
;; Live `tabulated-list-mode' + `dashux' Fleet Overview dashboard (`*agent-fleet*')
;; displaying Front Desk, Orchestrator, and Leaf sessions across local and
;; sprite instances, runtimes (`agent-shell', `gptel-agent', etc.), quota
;; warnings, token/context/cost telemetry, leases, and single-key controls.
;;
;; Load-time pure: registers no global hooks or `dashux' backend until
;; `agent-shell-queue-fleet-mode' is entered.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'dashux)
(require 'agent-shell-queue-fleet)

(declare-function agent-shell-quota-provider-status
                  "agent-shell-quota" (provider &rest args))
(declare-function agent-shell-queue-train-inspect
                  "agent-shell-queue-train-ui" (train-id))
(declare-function agent-shell-queue-train-pause
                  "agent-shell-queue-train" (train-id &rest args))
(declare-function agent-shell-queue-train-resume
                  "agent-shell-queue-train" (train-id &rest args))
(declare-function hitl-list-pending-questions "hitl" ())

;;; Customization and State

(defconst agent-shell-queue-fleet-ui-buffer-name "*agent-fleet*"
  "Buffer name for the live Fleet Overview dashboard.")

(defvar agent-shell-queue-fleet-ui-snapshot-function
  #'agent-shell-queue-fleet-snapshot
  "Function returning a fleet snapshot plist for `*agent-fleet*'.")

(defvar agent-shell-queue-fleet-ui--dashux-registered nil
  "Non-nil after the `dashux' backend for `agent-shell-queue-fleet-mode' loads.")

(defvar-local agent-shell-queue-fleet-ui--snapshot nil
  "Last rendered fleet snapshot plist in the current `*agent-fleet*' buffer.")

;;; Formatting Helpers

(defun agent-shell-queue-fleet-ui--format-role (session)
  "Format SESSION role with indentation prefix when parented."
  (let ((role (symbol-name (or (plist-get session :role) 'leaf)))
        (parent (plist-get session :parent-session-id)))
    (if parent (concat "  |- " role) role)))

(defun agent-shell-queue-fleet-ui--format-model (session)
  "Format SESSION provider/model with quota warning badge when applicable."
  (let* ((prov (plist-get session :provider))
         (model (or (plist-get session :model-id) "-"))
         (qstat (when (and prov (fboundp 'agent-shell-quota-provider-status))
                  (agent-shell-quota-provider-status prov)))
         (badge (cond
                 ((plist-get qstat :exhausted-p) " [EXH]")
                 ((plist-get qstat :throttled-p) " [LOW]")
                 (t ""))))
    (concat (if prov (format "%s/%s" prov model) model) badge)))

(defun agent-shell-queue-fleet-ui--format-usage (session)
  "Format normalized token, context percentage, and cost summary for SESSION."
  (let* ((u (plist-get session :usage))
         (tok (or (plist-get u :total-tokens)
                  (+ (or (plist-get u :input-tokens) 0)
                     (or (plist-get u :output-tokens) 0))))
         (ctx (float (or (plist-get u :context-percent) 0.0)))
         (cost (float (or (plist-get u :cost-usd) 0.0))))
    (format "%dt %.0f%% $%.2f" tok ctx cost)))

(defun agent-shell-queue-fleet-ui--format-lease (session leases)
  "Return compact lease indicator for SESSION from active LEASES."
  (let* ((sid (plist-get session :session-id))
         (tid (plist-get session :task-id))
         (att (plist-get session :attempt-id))
         (match (seq-find (lambda (l)
                            (or (and att (equal (plist-get l :attempt-id) att))
                                (and tid (equal (plist-get l :task-id) tid))
                                (and sid (equal (plist-get l :target-id) sid))))
                          leases)))
    (if match "held" "-")))

(defun agent-shell-queue-fleet-ui--order-sessions (sessions)
  "Order SESSIONS so children appear immediately beneath their parent."
  (let ((roots (seq-remove (lambda (s) (plist-get s :parent-session-id))
                           sessions))
        (children (seq-filter (lambda (s) (plist-get s :parent-session-id))
                              sessions))
        (out nil))
    (seq-do
     (lambda (root)
       (push root out)
       (let ((rid (plist-get root :session-id)))
         (seq-do (lambda (ch)
                   (when (equal (plist-get ch :parent-session-id) rid)
                     (push ch out)))
                 children)))
     roots)
    (seq-do (lambda (ch)
              (unless (memq ch out) (push ch out)))
            children)
    (nreverse out)))

(defun agent-shell-queue-fleet-ui--value (session attr)
  "Extract dashux filter attribute ATTR string/symbol from SESSION."
  (pcase attr
    ('role (symbol-name (or (plist-get session :role) 'leaf)))
    ('runtime (symbol-name (or (plist-get session :runtime) 'agent-shell)))
    ('status (symbol-name (or (plist-get session :status) 'active)))
    ('instance (or (plist-get session :target-id)
                   (plist-get session :instance-id)
                   "-"))
    ('train (or (plist-get session :train-id) "-"))
    ('provider (or (plist-get session :provider) "-"))
    ('text (format "%s %s %s %s"
                   (or (plist-get session :session-id) "")
                   (or (plist-get session :task-id) "")
                   (or (plist-get session :model-id) "")
                   (or (plist-get session :directory) "")))))

(defun agent-shell-queue-fleet-ui--entry (session leases)
  "Build `tabulated-list-entries' row from SESSION and LEASES."
  (let ((sid (or (plist-get session :session-id) "-"))
        (train (plist-get session :train-id))
        (task (plist-get session :task-id)))
    (list sid
          (vector
           (agent-shell-queue-fleet-ui--format-role session)
           sid
           (symbol-name (or (plist-get session :runtime) 'agent-shell))
           (or (plist-get session :target-id)
               (plist-get session :instance-id)
               "-")
           (cond
            ((and train task) (format "%s/%s" train task))
            (train train)
            (task task)
            (t "-"))
           (agent-shell-queue-fleet-ui--format-model session)
           (agent-shell-queue-fleet-ui--format-usage session)
           (agent-shell-queue-fleet-ui--format-lease session leases)
           (symbol-name (or (plist-get session :status) 'active))
           (or (plist-get session :directory) "-")))))

;;; Dashux Backend Registration (Lazy)

(defun agent-shell-queue-fleet-ui--items ()
  "Return current fleet session list for `dashux' filtering."
  (plist-get (or agent-shell-queue-fleet-ui--snapshot
                 (funcall agent-shell-queue-fleet-ui-snapshot-function))
             :sessions))

(defun agent-shell-queue-fleet-ui--view-backend ()
  "Construct the `dashux' backend for `*agent-fleet*'."
  (dashux-backend-create
   :id 'agent-shell-queue-fleet
   :mode 'agent-shell-queue-fleet-mode
   :format-buffer-name (lambda (tag)
                         (if tag
                             (format "*agent-fleet: %s*" tag)
                           agent-shell-queue-fleet-ui-buffer-name))
   :items-fn #'agent-shell-queue-fleet-ui--items
   :attributes
   (append
    (seq-map
     (lambda (name)
       (dashux-attribute-create
        :name name :label (symbol-name name) :cardinality 'single
        :values-fn
        (lambda (items)
          (thread-last items
            (seq-map (lambda (s) (agent-shell-queue-fleet-ui--value s name)))
            (seq-filter #'identity)
            seq-uniq
            (seq-map #'list)))
        :match-fn (lambda (s val)
                    (equal val (agent-shell-queue-fleet-ui--value s name)))))
     '(role runtime status instance train provider))
    (list (dashux-attribute-create
           :name 'text :label "text" :cardinality 'multi
           :prompt-fn (lambda (_) (read-regexp "Fleet text regexp: "))
           :match-fn (lambda (s val)
                       (string-match-p
                        val (agent-shell-queue-fleet-ui--value s 'text))))))
   :default-state-fn (lambda () (dashux-state-create :scope '(:type global)))
   :apply-fn (lambda (_state) (agent-shell-queue-fleet-ui-refresh))
   :open-buffer-fn (lambda (_state)
                     (let ((buf (generate-new-buffer
                                 agent-shell-queue-fleet-ui-buffer-name)))
                       (with-current-buffer buf
                         (agent-shell-queue-fleet-mode))
                       buf))))

(defun agent-shell-queue-fleet-ui--ensure-dashux-backend ()
  "Register the `*agent-fleet*' `dashux' backend lazily once."
  (unless agent-shell-queue-fleet-ui--dashux-registered
    (dashux-register-backend (agent-shell-queue-fleet-ui--view-backend))
    (setq agent-shell-queue-fleet-ui--dashux-registered t)))

;;; Keymap and Interactive Commands

(defun agent-shell-queue-fleet-ui--current-session ()
  "Return fleet session plist at point, or signal `user-error'."
  (let* ((sid (tabulated-list-get-id))
         (sessions (plist-get agent-shell-queue-fleet-ui--snapshot :sessions))
         (rec (and sid (seq-find (lambda (s)
                                   (equal (plist-get s :session-id) sid))
                                 sessions))))
    (or rec (user-error "No fleet session at point"))))

(defun agent-shell-queue-fleet-ui-refresh ()
  "Refresh `*agent-fleet*' rows from the configured snapshot function."
  (interactive)
  (let* ((snap (funcall agent-shell-queue-fleet-ui-snapshot-function))
         (sessions (plist-get snap :sessions))
         (leases (plist-get snap :leases))
         (filtered (if (and (bound-and-true-p dashux-mode)
                            (fboundp 'dashux-filter-items))
                       (dashux-filter-items (dashux-backend-for-mode)
                                            dashux--current
                                            sessions)
                     sessions))
         (ordered (agent-shell-queue-fleet-ui--order-sessions filtered)))
    (setq agent-shell-queue-fleet-ui--snapshot snap)
    (setq tabulated-list-entries
          (seq-map (lambda (s)
                     (agent-shell-queue-fleet-ui--entry s leases))
                   ordered))
    (tabulated-list-print t)))

(defun agent-shell-queue-fleet-ui-jump ()
  "Switch to the live buffer for the fleet session at point."
  (interactive)
  (let* ((sess (agent-shell-queue-fleet-ui--current-session))
         (bname (plist-get sess :buffer-name))
         (buf (and bname (get-buffer bname))))
    (if (buffer-live-p buf)
        (pop-to-buffer buf)
      (message "Session %s runs on target %s (no local buffer)"
               (plist-get sess :session-id)
               (or (plist-get sess :target-id) "-")))))

(defun agent-shell-queue-fleet-ui-inspect-train ()
  "Inspect the durable train associated with the session at point."
  (interactive)
  (let* ((sess (agent-shell-queue-fleet-ui--current-session))
         (tid (plist-get sess :train-id)))
    (unless tid
      (user-error "Session %s has no train-id" (plist-get sess :session-id)))
    (if (fboundp 'agent-shell-queue-train-inspect)
        (pop-to-buffer (agent-shell-queue-train-inspect tid))
      (message "Train: %s" tid))))

(defun agent-shell-queue-fleet-ui-pause ()
  "Pause the train associated with the session at point."
  (interactive)
  (let* ((sess (agent-shell-queue-fleet-ui--current-session))
         (tid (plist-get sess :train-id)))
    (unless tid
      (user-error "Session %s has no train-id" (plist-get sess :session-id)))
    (when (fboundp 'agent-shell-queue-train-pause)
      (agent-shell-queue-train-pause tid))
    (agent-shell-queue-fleet-ui-refresh)))

(defun agent-shell-queue-fleet-ui-resume ()
  "Resume the train associated with the session at point."
  (interactive)
  (let* ((sess (agent-shell-queue-fleet-ui--current-session))
         (tid (plist-get sess :train-id)))
    (unless tid
      (user-error "Session %s has no train-id" (plist-get sess :session-id)))
    (when (fboundp 'agent-shell-queue-train-resume)
      (agent-shell-queue-train-resume tid))
    (agent-shell-queue-fleet-ui-refresh)))

(defun agent-shell-queue-fleet-ui-steer (prompt)
  "Steer or interject PROMPT into the fleet session at point."
  (interactive (list (read-string "Steer prompt: ")))
  (let ((sid (plist-get (agent-shell-queue-fleet-ui--current-session)
                        :session-id)))
    (agent-shell-queue-fleet-steer-session sid prompt)
    (agent-shell-queue-fleet-ui-refresh)))

(defun agent-shell-queue-fleet-ui-approve-gate ()
  "Open or report pending HITL approval gate for the session at point."
  (interactive)
  (let ((sess (agent-shell-queue-fleet-ui--current-session)))
    (if (fboundp 'hitl-list-pending-questions)
        (message "Pending HITL gates: %d (session %s)"
                 (length (hitl-list-pending-questions))
                 (plist-get sess :session-id))
      (message "No HITL UI loaded for session %s"
               (plist-get sess :session-id)))))

(defun agent-shell-queue-fleet-ui-kill ()
  "Terminate the fleet session at point."
  (interactive)
  (let ((sid (plist-get (agent-shell-queue-fleet-ui--current-session)
                        :session-id)))
    (agent-shell-queue-fleet-kill-session sid)
    (agent-shell-queue-fleet-ui-refresh)))

;;; Transient Menu (All Keys Unique Across Groups)

;;;###autoload
(transient-define-prefix agent-shell-queue-fleet-ui-menu ()
  "Operator controls for the live Fleet Overview dashboard."
  [["Views"
    ("g" "Refresh" agent-shell-queue-fleet-ui-refresh)
    ("t" "Inspect train" agent-shell-queue-fleet-ui-inspect-train)
    ("j" "Jump to session" agent-shell-queue-fleet-ui-jump)]
   ["Session"
    ("p" "Pause train" agent-shell-queue-fleet-ui-pause)
    ("r" "Resume train" agent-shell-queue-fleet-ui-resume)
    ("i" "Interject/steer" agent-shell-queue-fleet-ui-steer)
    ("k" "Kill session" agent-shell-queue-fleet-ui-kill)]
   ["Approval"
    ("a" "Approve HITL gate" agent-shell-queue-fleet-ui-approve-gate)]])

(defvar agent-shell-queue-fleet-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Leave "/" and "v" free for `dashux-mode'.
    (keymap-set map "RET" #'agent-shell-queue-fleet-ui-jump)
    (keymap-set map "t" #'agent-shell-queue-fleet-ui-inspect-train)
    (keymap-set map "p" #'agent-shell-queue-fleet-ui-pause)
    (keymap-set map "r" #'agent-shell-queue-fleet-ui-resume)
    (keymap-set map "i" #'agent-shell-queue-fleet-ui-steer)
    (keymap-set map "a" #'agent-shell-queue-fleet-ui-approve-gate)
    (keymap-set map "k" #'agent-shell-queue-fleet-ui-kill)
    (keymap-set map "g" #'agent-shell-queue-fleet-ui-refresh)
    (keymap-set map "m" #'agent-shell-queue-fleet-ui-menu)
    (keymap-set map "?" #'agent-shell-queue-fleet-ui-menu)
    map)
  "Keymap for `agent-shell-queue-fleet-mode'.")

(define-derived-mode agent-shell-queue-fleet-mode tabulated-list-mode "Agent-Fleet"
  "Major mode for viewing and steering the multi-instance agent fleet."
  (agent-shell-queue-fleet-ui--ensure-dashux-backend)
  (setq tabulated-list-format
        [("Role" 14 t)
         ("Session" 16 t)
         ("Runtime" 12 t)
         ("Instance" 14 t)
         ("Train/Task" 18 t)
         ("Model" 20 t)
         ("Usage" 18 nil)
         ("Lease" 6 t)
         ("Status" 10 t)
         ("Worktree" 24 t)])
  (setq tabulated-list-padding 1)
  (setq truncate-lines t)
  (tabulated-list-init-header)
  (dashux-mode 1))

;;;###autoload
(defun agent-shell-queue-fleet-overview ()
  "Open or refresh the live `*agent-fleet*' overview buffer."
  (interactive)
  (let ((buf (get-buffer-create agent-shell-queue-fleet-ui-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'agent-shell-queue-fleet-mode)
        (agent-shell-queue-fleet-mode))
      (agent-shell-queue-fleet-ui-refresh))
    (unless noninteractive
      (pop-to-buffer buf))
    buf))

(provide 'agent-shell-queue-fleet-ui)
;;; agent-shell-queue-fleet-ui.el ends here