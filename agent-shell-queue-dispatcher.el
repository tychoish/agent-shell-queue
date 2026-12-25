;;; agent-shell-queue-dispatcher.el --- Adaptive train dispatcher -*- lexical-binding: t; -*-

;;; Commentary:
;; Single adaptive one-shot wakeup timer, bounded non-reentrant dispatch pass,
;; round-robin fair train selection, canonical resource mutation leases,
;; durable dispatch-token lookup, and pluggable effect handlers for durable
;; trains in `agent-shell-queue'.
;;
;; Load-time pure: starts no timers or background work when required.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-queue-train-contract)
(require 'agent-shell-queue-train)

(declare-function agent-shell-queue-enqueue-with-spec "agent-shell-queue-core")
(declare-function agent-shell-queue--dispatch-ready-item "agent-shell-queue-core")
(declare-function agent-shell-queue-item-id "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-outcome "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-response "agent-shell-queue-core" (item))
(defvar sprite-instance-id)

;;; Configuration

(defcustom agent-shell-queue-dispatcher-max-concurrent 4
  "Maximum simultaneous claimed/running mutating attempts globally."
  :type 'integer
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-dispatcher-max-per-pass 8
  "Maximum task claims performed in a single bounded dispatch pass."
  :type 'integer
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-dispatcher-reconcile-interval 60
  "Maximum seconds between reconciliation wakeups while active work exists."
  :type 'integer
  :group 'agent-shell-queue)

;;; Runtime State

(defvar agent-shell-queue-dispatcher--timer nil
  "Single one-shot wakeup timer owned by the coordinator.")

(defvar agent-shell-queue-dispatcher--in-pass nil
  "Non-nil while a dispatch pass is currently executing (prevents reentrancy).")

(defvar agent-shell-queue-dispatcher--wakeup-coalesced nil
  "Non-nil when a wakeup was requested during an active dispatch pass.")

(defvar agent-shell-queue-dispatcher--rr-cursor 0
  "Round-robin offset across eligible active trains.")

(defvar agent-shell-queue-dispatcher-lease-backend nil
  "Optional cross-instance lease backend plist.
Supports keys `:acquire', `:release', `:heartbeat', `:reclaim', and `:list'.")

(defcustom agent-shell-queue-dispatcher-lease-ttl 120
  "Default lease TTL in seconds before stale-lease reclamation applies."
  :type 'integer
  :group 'agent-shell-queue)

(defvar agent-shell-queue-dispatcher--resource-leases (make-hash-table :test #'equal)
  "Map of canonical resource path to lease metadata plist.")

(defvar agent-shell-queue-dispatcher--effect-handlers (make-hash-table :test #'eq)
  "Map of effect kind symbol to handler function (lambda (effect train) ...).")

(defvar agent-shell-queue-dispatcher--item-to-attempt (make-hash-table :test #'equal)
  "Map of ASQ item ID to train attempt metadata for completion bridging.")

;;; Pluggable Effect Handlers

(defun agent-shell-queue-dispatcher-register-effect-handler (kind handler)
  "Register HANDLER function for declared effect KIND symbol."
  (unless (memq kind agent-shell-queue-train-effect-kinds)
    (user-error "Unknown effect kind: %S" kind))
  (setf (map-elt agent-shell-queue-dispatcher--effect-handlers kind) handler))

(defun agent-shell-queue-dispatcher-effect-handler (kind)
  "Return registered effect handler for KIND, or nil."
  (map-elt agent-shell-queue-dispatcher--effect-handlers kind))

;;; Durable Dispatch Token Index

(defun agent-shell-queue-register-dispatch (dispatch-token item-record)
  "Record ITEM-RECORD under DISPATCH-TOKEN for restart reconciliation."
  (let ((existing (map-elt agent-shell-queue-train--dispatch-index dispatch-token)))
    (unless (member item-record existing)
      (setf (map-elt agent-shell-queue-train--dispatch-index dispatch-token)
            (cons item-record existing))))
  item-record)

(defun agent-shell-queue-find-dispatch (dispatch-token)
  "Look up DISPATCH-TOKEN in durable dispatch index.
Returns plist with `:status' set to `not-found', `found' (with `:item'),
or `ambiguous' (with `:items')."
  (let ((matches (map-elt agent-shell-queue-train--dispatch-index dispatch-token)))
    (pcase (length matches)
      (0 (list :status 'not-found :token dispatch-token))
      (1 (list :status 'found :token dispatch-token :item (car matches)))
      (_ (list :status 'ambiguous :token dispatch-token :items matches)))))

;;; Canonical Resource Leases

(defun agent-shell-queue-dispatcher--canonical-resource (resource)
  "Return canonical path string for absolute RESOURCE, or RESOURCE as-is."
  (if (and (stringp resource) (file-name-absolute-p resource))
      (directory-file-name (expand-file-name resource))
    resource))

(defun agent-shell-queue-dispatcher--lease-expired-p (holder now liveness-fn)
  "Return non-nil when in-memory lease HOLDER is expired or dead at NOW."
  (let ((expires (plist-get holder :expires-at))
        (pid (plist-get holder :pid))
        (check (or liveness-fn #'agent-shell-queue-train--pid-alive-p)))
    (or (and (numberp expires) (<= expires now))
        (and (integerp pid) (> pid 0) (not (funcall check pid))))))

(defun agent-shell-queue-dispatcher-acquire-lease
    (resource train-id task-id attempt-id &optional read-only meta)
  "Acquire a resource lease on RESOURCE for ATTEMPT-ID.
When READ-ONLY is non-nil, succeeds without taking an exclusive mutation
lease.  Optional META plist supplies `:instance-id', `:pid', `:target-id',
`:now', `:ttl', and `:liveness-fn'.  Returns non-nil if lease was granted."
  (if read-only
      t
    (let* ((canon (agent-shell-queue-dispatcher--canonical-resource resource))
           (now (or (plist-get meta :now) (float-time)))
           (ttl (or (plist-get meta :ttl) agent-shell-queue-dispatcher-lease-ttl))
           (inst-id (or (plist-get meta :instance-id)
                        (and (boundp 'sprite-instance-id) sprite-instance-id)
                        (system-name)))
           (pid (or (plist-get meta :pid) (emacs-pid)))
           (target-id (plist-get meta :target-id))
           (backend-fn (plist-get agent-shell-queue-dispatcher-lease-backend
                                  :acquire)))
      (if (functionp backend-fn)
          (let ((res (apply backend-fn canon train-id task-id attempt-id
                            :mode 'mutating
                            :instance-id inst-id
                            :pid pid
                            :target-id target-id
                            :now now
                            :ttl ttl
                            (when-let* ((lf (plist-get meta :liveness-fn)))
                              (list :liveness-fn lf)))))
            (when (plist-get res :granted)
              (setf (map-elt agent-shell-queue-dispatcher--resource-leases canon)
                    (list :train-id train-id
                          :task-id task-id
                          :attempt-id attempt-id
                          :mode 'mutating
                          :instance-id inst-id
                          :pid pid
                          :target-id target-id
                          :heartbeat-at now
                          :expires-at (+ now ttl)))
              t))
        (let* ((holder (map-elt agent-shell-queue-dispatcher--resource-leases canon))
               (stale-p (and holder
                             (agent-shell-queue-dispatcher--lease-expired-p
                              holder now (plist-get meta :liveness-fn)))))
          (when (or (null holder)
                    stale-p
                    (equal (plist-get holder :attempt-id) attempt-id))
            (setf (map-elt agent-shell-queue-dispatcher--resource-leases canon)
                  (list :train-id train-id
                        :task-id task-id
                        :attempt-id attempt-id
                        :mode 'mutating
                        :instance-id inst-id
                        :pid pid
                        :target-id target-id
                        :heartbeat-at now
                        :expires-at (+ now ttl)))
            t))))))

(defun agent-shell-queue-dispatcher-release-lease (resource attempt-id)
  "Release mutation lease on RESOURCE if held by ATTEMPT-ID."
  (let* ((canon (agent-shell-queue-dispatcher--canonical-resource resource))
         (backend-fn (plist-get agent-shell-queue-dispatcher-lease-backend
                                :release))
         (holder (map-elt agent-shell-queue-dispatcher--resource-leases canon))
         (mem-released (when (and holder
                                  (equal (plist-get holder :attempt-id) attempt-id))
                         (map-delete agent-shell-queue-dispatcher--resource-leases canon)
                         t))
         (db-released (when (functionp backend-fn)
                        (funcall backend-fn canon attempt-id))))
    (or mem-released db-released)))

(cl-defun agent-shell-queue-dispatcher-reclaim-stale-leases (&key now liveness-fn)
  "Reclaim expired or dead-PID leases from memory and optional backend."
  (let* ((ts (or now (float-time)))
         (reclaimed nil)
         (backend-fn (plist-get agent-shell-queue-dispatcher-lease-backend
                                :reclaim)))
    (map-do (lambda (res holder)
              (when (agent-shell-queue-dispatcher--lease-expired-p
                     holder ts liveness-fn)
                (push (cons res holder) reclaimed)))
            agent-shell-queue-dispatcher--resource-leases)
    (seq-do (lambda (pair)
              (map-delete agent-shell-queue-dispatcher--resource-leases
                          (car pair)))
            reclaimed)
    (if (functionp backend-fn)
        (funcall backend-fn :now ts :liveness-fn liveness-fn)
      (seq-map (lambda (pair)
                 (plist-put (copy-sequence (cdr pair)) :resource (car pair)))
               (nreverse reclaimed)))))

(defun agent-shell-queue-dispatcher-list-leases ()
  "Return active mutation leases from the backend when enabled, else memory."
  (if-let* ((backend-fn (plist-get agent-shell-queue-dispatcher-lease-backend
                                   :list)))
      (funcall backend-fn)
    (let (out)
      (map-do (lambda (res holder)
                (push (plist-put (copy-sequence holder) :resource res) out))
              agent-shell-queue-dispatcher--resource-leases)
      (nreverse out))))

(defun agent-shell-queue-dispatcher--active-lease-count ()
  "Return number of currently held exclusive mutation leases."
  (hash-table-count agent-shell-queue-dispatcher--resource-leases))

;;; Timer Management (Single Adaptive One-Shot Wakeup Owner)

(defun agent-shell-queue-dispatcher-stop ()
  "Cancel the coordinator wakeup timer if active."
  (when (timerp agent-shell-queue-dispatcher--timer)
    (cancel-timer agent-shell-queue-dispatcher--timer))
  (setq agent-shell-queue-dispatcher--timer nil))

(defun agent-shell-queue-dispatcher--next-wakeup-delay (now)
  "Compute next adaptive wakeup delay in seconds from NOW, or nil if idle."
  (let ((active (agent-shell-queue-train-list 'active))
        (nearest nil))
    (when active
      (setq nearest agent-shell-queue-dispatcher-reconcile-interval)
      (dolist (train active)
        (when-let* ((dl (plist-get train :deadline)))
          (let ((rem (max 0.1 (- dl now))))
            (setq nearest (min nearest rem))))
        (dolist (sub (plist-get train :subscriptions))
          (when-let* ((due (plist-get sub :next-reconcile-at)))
            (let ((rem (max 0.1 (- due now))))
              (setq nearest (min nearest rem))))))
      nearest)))

(defun agent-shell-queue-dispatcher-schedule-wakeup (&optional delay)
  "Schedule the single adaptive one-shot wakeup timer after DELAY seconds.
If DELAY is nil, computes the nearest due delay (stopping timer when idle)."
  (agent-shell-queue-dispatcher-stop)
  (let ((d (or delay (agent-shell-queue-dispatcher--next-wakeup-delay (float-time)))))
    (when d
      (setq agent-shell-queue-dispatcher--timer
            (run-with-timer d nil #'agent-shell-queue-dispatcher--timer-fire)))))

(defun agent-shell-queue-dispatcher-request-wakeup ()
  "Request an asynchronous dispatch pass, coalescing reentrant requests."
  (if agent-shell-queue-dispatcher--in-pass
      (setq agent-shell-queue-dispatcher--wakeup-coalesced t)
    (agent-shell-queue-dispatcher-schedule-wakeup 0)))

(defun agent-shell-queue-dispatcher--timer-fire ()
  "Internal timer callback executing one bounded dispatch pass."
  (setq agent-shell-queue-dispatcher--timer nil)
  (agent-shell-queue-dispatcher-run-pass))

;;; Bounded Fair Dispatch Pass

(defun agent-shell-queue-dispatcher--eligible-ready-task (train)
  "Return the first `ready' task in TRAIN, or nil."
  (seq-find (lambda (tk)
              (eq (agent-shell-queue-train--sym (plist-get tk :state)) 'ready))
            (plist-get train :tasks)))

(defun agent-shell-queue-dispatcher--rotate (list offset)
  "Rotate LIST left by OFFSET modulo (length LIST)."
  (if (or (null list) (zerop (length list)))
      nil
    (let ((n (mod offset (length list))))
      (append (nthcdr n list) (seq-take list n)))))

(cl-defun agent-shell-queue-dispatcher-run-pass (&key now max-claims state-dir
                                                      (reschedule t))
  "Execute one bounded, non-reentrant fair dispatch pass at clock NOW.
Returns summary plist (:claimed INT :effects LIST :expired INT :coalesced BOOL)."
  (if agent-shell-queue-dispatcher--in-pass
      (progn
        (setq agent-shell-queue-dispatcher--wakeup-coalesced t)
        (list :claimed 0 :effects nil :expired 0 :coalesced t))
    (let ((agent-shell-queue-dispatcher--in-pass t)
          (ts (or now (float-time)))
          (cap (or max-claims agent-shell-queue-dispatcher-max-per-pass))
          (claimed 0)
          (expired 0)
          (emitted nil))
      (setq agent-shell-queue-dispatcher--wakeup-coalesced nil)
      (unwind-protect
          (let* ((active (agent-shell-queue-train-list 'active))
                 (ordered (agent-shell-queue-dispatcher--rotate
                           active agent-shell-queue-dispatcher--rr-cursor)))
            (dolist (train ordered)
              (let ((tid (plist-get train :id))
                    (dl (plist-get train :deadline)))
                (cond
                 ;; Expire trains past absolute deadline
                 ((and dl (> ts dl))
                  (let* ((ev (list :event-id (format "expire-%s-%d" tid (floor ts))
                                   :type 'resume
                                   :generation (plist-get train :generation)))
                         (step (agent-shell-queue-train-step train ev ts))
                         (new-tr (plist-get step :train)))
                    (setf (map-elt agent-shell-queue-train--store tid) new-tr)
                    (when state-dir (agent-shell-queue-train-save-record new-tr state-dir))
                    (cl-incf expired)))
                 ;; Claim at most one ready task per train per round-robin turn
                 ((and (< claimed cap)
                       (< (agent-shell-queue-dispatcher--active-lease-count)
                          agent-shell-queue-dispatcher-max-concurrent))
                  (when-let* ((task (agent-shell-queue-dispatcher--eligible-ready-task train)))
                    (let* ((task-id (plist-get task :id))
                           (read-only (plist-get task :read-only))
                           (resource (plist-get train :resource))
                           (att-id (agent-shell-queue-train--generate-id "att"))
                           (dtok (format "dt:%s:%s:%s" tid task-id att-id)))
                      (when (agent-shell-queue-dispatcher-acquire-lease
                             resource tid task-id att-id read-only)
                        (let* ((ev (list :event-id (format "claim-%s" dtok)
                                         :type 'claim-task
                                         :generation (plist-get train :generation)
                                         :payload (list :task-id task-id
                                                        :attempt-id att-id
                                                        :dispatch-token dtok
                                                        :repair-p (plist-get task :repair-p))))
                               (step (agent-shell-queue-train-step train ev ts))
                               (new-tr (plist-get step :train)))
                          (if (eq (plist-get step :outcome) 'accepted)
                              (progn
                                (setf (map-elt agent-shell-queue-train--store tid) new-tr)
                                (when state-dir
                                  (agent-shell-queue-train-save-record new-tr state-dir))
                                (agent-shell-queue-register-dispatch
                                 dtok (list :train-id tid :task-id task-id :attempt-id att-id))
                                (dolist (eff (plist-get step :effects))
                                  (push eff emitted)
                                  (when-let* ((fn (agent-shell-queue-dispatcher-effect-handler
                                                   (plist-get eff :kind))))
                                    (funcall fn eff new-tr)))
                                (cl-incf claimed))
                            (agent-shell-queue-dispatcher-release-lease resource att-id))))))))))
            (when active
              (setq agent-shell-queue-dispatcher--rr-cursor
                    (mod (1+ agent-shell-queue-dispatcher--rr-cursor) (length active)))))
        (when reschedule
          (if agent-shell-queue-dispatcher--wakeup-coalesced
              (agent-shell-queue-dispatcher-schedule-wakeup 0)
            (agent-shell-queue-dispatcher-schedule-wakeup))))
      (list :claimed claimed :effects (nreverse emitted) :expired expired
            :coalesced agent-shell-queue-dispatcher--wakeup-coalesced))))

(defun agent-shell-queue-dispatcher--default-dispatch-handler (effect train)
  "Enqueue a task from EFFECT on TRAIN into ASQ via `enqueue-with-spec'."
  (when (fboundp 'agent-shell-queue-enqueue-with-spec)
    (let* ((train-id (plist-get effect :train-id))
           (task-id (plist-get effect :task-id))
           (attempt-id (plist-get effect :attempt-id))
           (exec-token (plist-get effect :execution-token))
           (dtok (plist-get effect :dispatch-token))
           (resource (plist-get effect :resource))
           (task (agent-shell-queue-train--find-task
                  (plist-get train :tasks) task-id))
           (prompt (or (plist-get task :prompt)
                       (plist-get task :objective)
                       (format "Train %s task %s" train-id task-id)))
           (spec (or (plist-get task :shell-spec)
                     (when resource (list :strategy 'new :dir resource))))
           (dir (or (plist-get spec :dir) resource))
           (kind (or (plist-get task :kind) 'prompt))
           (bg (plist-get task :background))
           (item (agent-shell-queue-enqueue-with-spec
                  :args prompt
                  :dir dir
                  :shell-spec spec
                  :kind kind
                  :background bg))
           (item-id (agent-shell-queue-item-id item)))
      (setf (map-elt agent-shell-queue-dispatcher--item-to-attempt item-id)
            (list :train-id train-id
                  :task-id task-id
                  :attempt-id attempt-id
                  :execution-token exec-token
                  :dispatch-token dtok
                  :generation (plist-get train :generation)
                  :resource resource))
      (let* ((existing (map-elt agent-shell-queue-train--dispatch-index dtok))
             (updated (list :train-id train-id :task-id task-id
                            :attempt-id attempt-id :queue-item-id item-id)))
        (setf (map-elt agent-shell-queue-train--dispatch-index dtok)
              (if existing
                  (cons updated (cdr existing))
                (list updated))))
      (when (fboundp 'agent-shell-queue--dispatch-ready-item)
        (agent-shell-queue--dispatch-ready-item item))
      item)))

(defun agent-shell-queue-dispatcher--handle-asq-terminal (item outcome-sym)
  "Propagate ASQ ITEM terminal OUTCOME-SYM back to its owning train."
  (when-let* ((item-id (and item (agent-shell-queue-item-id item)))
              (meta (map-elt agent-shell-queue-dispatcher--item-to-attempt item-id)))
    (map-delete agent-shell-queue-dispatcher--item-to-attempt item-id)
    (let* ((train-id (plist-get meta :train-id))
           (task-id (plist-get meta :task-id))
           (attempt-id (plist-get meta :attempt-id))
           (exec-token (plist-get meta :execution-token))
           (gen (plist-get meta :generation))
           (resource (plist-get meta :resource))
           (train-outcome (cond
                           ((eq outcome-sym :success) 'succeeded)
                           ((eq outcome-sym :aborted) 'cancelled)
                           (t 'failed)))
           (state-dir (when (boundp 'agent-shell-queue-train-state-dir)
                        agent-shell-queue-train-state-dir)))
      (agent-shell-queue-dispatcher-release-lease resource attempt-id)
      (agent-shell-queue-submit-result
       (list :train-id train-id
             :task-id task-id
             :attempt-id attempt-id
             :execution-token exec-token
             :generation gen
             :outcome train-outcome
             :idempotency-key (format "asq-%s-%s" item-id train-outcome)
             :final t
             :summary (or (agent-shell-queue-item-response item)
                          (symbol-name train-outcome)))
       :state-dir state-dir)
      (if (eq train-outcome 'succeeded)
          (agent-shell-queue-train--mutate
           train-id nil 'task-completed (list :task-id task-id) nil state-dir)
        (agent-shell-queue-train--mutate
         train-id nil 'task-failed
         (list :task-id task-id :retryable-p (not (eq train-outcome 'cancelled)))
         nil state-dir))
      (agent-shell-queue-dispatcher-request-wakeup))))

(defun agent-shell-queue-dispatcher--on-asq-item-done (_buf-name item)
  "Handle `agent-shell-queue-item-done-hook' for train-dispatched ITEM."
  (when item
    (let* ((outcome (agent-shell-queue-item-outcome item))
           (sym (cond
                 ((memq outcome '(error rejected failure)) :failure)
                 ((memq outcome '(aborted canceled interrupted)) :aborted)
                 (t :success))))
      (agent-shell-queue-dispatcher--handle-asq-terminal item sym))))

(defun agent-shell-queue-dispatcher--on-asq-item-failed (_buf-name item event)
  "Handle `agent-shell-queue-item-failed-hook' for ITEM with EVENT."
  (when item
    (agent-shell-queue-dispatcher--handle-asq-terminal item event)))

(defun agent-shell-queue-dispatcher-install-asq-bridge ()
  "Register default ASQ dispatch handler and completion hooks."
  (agent-shell-queue-dispatcher-register-effect-handler
   'dispatch #'agent-shell-queue-dispatcher--default-dispatch-handler)
  (add-hook 'agent-shell-queue-item-done-hook
            #'agent-shell-queue-dispatcher--on-asq-item-done)
  (add-hook 'agent-shell-queue-item-failed-hook
            #'agent-shell-queue-dispatcher--on-asq-item-failed))

(agent-shell-queue-dispatcher-install-asq-bridge)

(provide 'agent-shell-queue-dispatcher)
;;; agent-shell-queue-dispatcher.el ends here
