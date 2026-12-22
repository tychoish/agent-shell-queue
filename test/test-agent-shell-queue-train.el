;;; test-agent-shell-queue-train.el --- Tests for durable trains -*- lexical-binding: t; -*-

;;; Commentary:
;; Fake-clock, crash-injection, owner-lock, persistence, and circuit-breaker
;; ERT tests for `agent-shell-queue-train'.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'agent-shell-queue-train)

(defmacro test-asq-train--with-clean-env (&rest body)
  "Run BODY with isolated in-memory train store and temporary state directory."
  `(let ((agent-shell-queue-train--store (make-hash-table :test #'equal))
         (agent-shell-queue-train--inbox-index (make-hash-table :test #'equal))
         (agent-shell-queue-train--inbox-seq 0)
         (agent-shell-queue-train--circuit-breaker-paused nil)
         (tmp-dir (make-temp-file "asq-train-test-" t)))
     (unwind-protect
         (let ((agent-shell-queue-train-state-dir tmp-dir))
           ,@body)
       (ignore-errors (delete-directory tmp-dir t)))))

(ert-deftest test-asq-train-staged-creation-and-activation ()
  (test-asq-train--with-clean-env
   (let* ((limits '(:max-turns 4 :max-retries 2 :max-duration 3600))
          (res (agent-shell-queue-train-create
                :id "tr-1"
                :resource "/repo/a"
                :limits limits
                :tasks '((:id "t1" :depends-on nil)
                         (:id "t2" :depends-on ("t1")))
                :now 1000
                :state-dir agent-shell-queue-train-state-dir))
          (st (agent-shell-queue-train-status "tr-1")))
     ;; Creation is staged and starts nothing
     (should (eq (plist-get res :outcome) 'accepted))
     (should (eq (plist-get st :state) 'staged))
     (should (eq (plist-get (car (plist-get st :tasks)) :state) 'pending))
     ;; Stale revision rejected
     (let ((bad (agent-shell-queue-train-activate "tr-1" :expected-revision 99 :now 1005)))
       (should (eq (plist-get bad :outcome) 'conflict)))
     ;; Explicit activation promotes t1 to ready, keeps t2 pending
     (let* ((act (agent-shell-queue-train-activate "tr-1" :expected-revision 1 :now 1005))
            (st2 (agent-shell-queue-train-status "tr-1"))
            (t1 (car (plist-get st2 :tasks)))
            (t2 (cadr (plist-get st2 :tasks))))
       (should (eq (plist-get act :outcome) 'accepted))
       (should (eq (plist-get st2 :state) 'active))
       (should (eq (plist-get t1 :state) 'ready))
       (should (eq (plist-get t2 :state) 'pending))))))

(ert-deftest test-asq-train-pure-step-dedup-and-conflict ()
  (test-asq-train--with-clean-env
   (agent-shell-queue-train-create
    :id "tr-dedup" :resource "/repo/a"
    :limits '(:max-turns 2 :max-retries 1 :max-duration 3600)
    :tasks '((:id "t1" :depends-on nil))
    :now 1000)
   (agent-shell-queue-train-activate "tr-dedup" :now 1001)
   (let* ((train (agent-shell-queue-train-status "tr-dedup"))
          (ev '(:event-id "ev-claim-1" :type claim-task :generation 1
                :payload (:task-id "t1" :attempt-id "att-1" :execution-token "et-1")))
          (r1 (agent-shell-queue-train-step train ev 1010))
          (t1 (plist-get r1 :train))
          ;; Replaying same event returns duplicate with zero effects
          (r2 (agent-shell-queue-train-step t1 ev 1011))
          ;; Same event-id with different payload returns conflict
          (ev-bad '(:event-id "ev-claim-1" :type claim-task :generation 1
                    :payload (:task-id "t1" :attempt-id "att-OTHER" :execution-token "et-2")))
          (r3 (agent-shell-queue-train-step t1 ev-bad 1012)))
     (should (eq (plist-get r1 :outcome) 'accepted))
     (should (= (length (plist-get r1 :effects)) 1))
     (should (eq (plist-get r2 :outcome) 'duplicate))
     (should (null (plist-get r2 :effects)))
     (should (eq (plist-get r3 :outcome) 'conflict)))))

(ert-deftest test-asq-train-budgets-and-deadline ()
  (test-asq-train--with-clean-env
   (agent-shell-queue-train-create
    :id "tr-lim" :resource "/repo/a"
    :limits '(:max-turns 1 :max-retries 1 :max-duration 100)
    :tasks '((:id "t1" :depends-on nil) (:id "t2" :depends-on nil))
    :now 1000)
   (agent-shell-queue-train-activate "tr-lim" :now 1001)
   (let* ((tr0 (agent-shell-queue-train-status "tr-lim"))
          ;; First claim succeeds (uses 1/1 turns)
          (r1 (agent-shell-queue-train-step
               tr0 '(:event-id "c1" :type claim-task :generation 1 :payload (:task-id "t1")) 1010))
          (tr1 (plist-get r1 :train))
          ;; Second claim hits max-turns -> pauses train
          (r2 (agent-shell-queue-train-step
               tr1 '(:event-id "c2" :type claim-task :generation 1 :payload (:task-id "t2")) 1020))
          (tr2 (plist-get r2 :train))
          ;; Event after absolute deadline expires train
          (r3 (agent-shell-queue-train-step
               tr2 '(:event-id "r1" :type resume :generation 1) 1200)))
     (should (eq (plist-get r1 :outcome) 'accepted))
     (should (eq (plist-get r2 :outcome) 'conflict))
     (should (eq (plist-get tr2 :state) 'paused))
     (should (eq (plist-get (plist-get r3 :train) :state) 'expired)))))

(ert-deftest test-asq-train-conflicting-final-result-blocks ()
  (test-asq-train--with-clean-env
   (agent-shell-queue-train-create
    :id "tr-res" :resource "/repo/a"
    :limits '(:max-turns 3 :max-retries 1 :max-duration 3600)
    :tasks '((:id "t1" :depends-on nil))
    :now 1000)
   (agent-shell-queue-train-activate "tr-res" :now 1001)
   (let* ((tr0 (agent-shell-queue-train-status "tr-res"))
          (tr1 (plist-get (agent-shell-queue-train-step
                           tr0 '(:event-id "c1" :type claim-task :generation 1
                                 :payload (:task-id "t1" :attempt-id "a1" :execution-token "tok1"))
                           1010)
                          :train))
          ;; Wrong token forbidden
          (bad-tok (agent-shell-queue-train-step
                    tr1 '(:event-id "r0" :type task-result :generation 1
                          :payload (:task-id "t1" :attempt-id "a1" :execution-token "WRONG"
                                    :idempotency-key "k1" :final t))
                    1011))
          ;; First final accepted
          (ok-fin (agent-shell-queue-train-step
                   tr1 '(:event-id "r1" :type task-result :generation 1
                         :payload (:task-id "t1" :attempt-id "a1" :execution-token "tok1"
                                   :idempotency-key "k1" :final t :outcome succeeded))
                   1012))
          (tr2 (plist-get ok-fin :train))
          ;; Conflicting second final blocks task
          (conf-fin (agent-shell-queue-train-step
                     tr2 '(:event-id "r2" :type task-result :generation 1
                           :payload (:task-id "t1" :attempt-id "a1" :execution-token "tok1"
                                     :idempotency-key "k2" :final t :outcome failed))
                     1013))
          (tr3 (plist-get conf-fin :train)))
     (should (eq (plist-get bad-tok :outcome) 'forbidden))
     (should (eq (plist-get ok-fin :outcome) 'accepted))
     (should (eq (plist-get conf-fin :outcome) 'conflict))
     (should (eq (plist-get (car (plist-get tr3 :tasks)) :state) 'blocked)))))

(ert-deftest test-asq-train-pid-alive-no-external-kill ()
  "PID liveness checks must not depend on an external `kill' binary."
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _args)
               (error "Unexpected external call-process in pid-alive check"))))
    (should (agent-shell-queue-train--pid-alive-p (emacs-pid)))
    (should (agent-shell-queue-train--pid-alive-p 1))
    (should-not (agent-shell-queue-train--pid-alive-p 99999999))
    (should-not (agent-shell-queue-train--pid-alive-p 0))
    (should-not (agent-shell-queue-train--pid-alive-p -1))))

(ert-deftest test-asq-train-persistence-backup-and-owner-lock ()
  (test-asq-train--with-clean-env
   ;; Acquire lock works for current PID
   (let ((lock (agent-shell-queue-train-acquire-lock agent-shell-queue-train-state-dir)))
     (should (file-directory-p lock))
     ;; Simulate another live PID (init/PID 1 is always alive on Linux)
     (with-temp-file (expand-file-name "owner.json" lock)
       (insert (agent-shell-queue-train-to-json-string
                (list :pid 1 :host (system-name) :acquired-at 1000))))
     (should-error (agent-shell-queue-train-acquire-lock agent-shell-queue-train-state-dir)
                   :type 'user-error)
     ;; Simulate dead PID -> reclaimed cleanly
     (with-temp-file (expand-file-name "owner.json" lock)
       (insert (agent-shell-queue-train-to-json-string
                (list :pid 99999999 :host (system-name) :acquired-at 1000))))
     (should (file-directory-p
              (agent-shell-queue-train-acquire-lock agent-shell-queue-train-state-dir)))
     (agent-shell-queue-train-release-lock agent-shell-queue-train-state-dir))
   ;; Save v1, save v2 (creates backup), corrupt primary -> recovers from backup
   (agent-shell-queue-train-create
    :id "tr-io" :resource "/repo/a"
    :limits '(:max-turns 2 :max-retries 1 :max-duration 3600)
    :tasks '((:id "t1" :depends-on nil))
    :now 1000 :state-dir agent-shell-queue-train-state-dir)
   (agent-shell-queue-train-activate
    "tr-io" :now 1005 :state-dir agent-shell-queue-train-state-dir)
   (let ((path (agent-shell-queue-train--train-file "tr-io" agent-shell-queue-train-state-dir)))
     (with-temp-file path (insert "{corrupt json"))
     (let ((loaded (agent-shell-queue-train-load-record "tr-io" agent-shell-queue-train-state-dir)))
       (should (plist-get loaded :recovered-from-backup))
       (should (equal (plist-get (plist-get loaded :train) :id) "tr-io")))
     ;; Newer unsupported schema is rejected visibly (not silently overwritten)
     (with-temp-file path (insert "{\"schema-version\": 99, \"id\": \"tr-io\"}"))
     (should-error (agent-shell-queue-train-load-record "tr-io" agent-shell-queue-train-state-dir)))))

(ert-deftest test-asq-train-circuit-breaker-preserves-staged ()
  (test-asq-train--with-clean-env
   (let ((lim '(:max-turns 2 :max-retries 1 :max-duration 3600)))
     (agent-shell-queue-train-create :id "tr-active" :resource "/a" :limits lim :now 1000)
     (agent-shell-queue-train-create :id "tr-staged" :resource "/b" :limits lim :now 1000)
     (agent-shell-queue-train-activate "tr-active" :now 1001)
     (let ((paused (agent-shell-queue-train-circuit-breaker-pause nil 1002)))
       (should (equal (plist-get paused :paused) '("tr-active")))
       (should (eq (plist-get (agent-shell-queue-train-status "tr-active") :state) 'paused))
       (should (eq (plist-get (agent-shell-queue-train-status "tr-staged") :state) 'staged)))
     (let ((resumed (agent-shell-queue-train-circuit-breaker-resume 1003)))
       (should (equal (plist-get resumed :resumed) '("tr-active")))
       (should (eq (plist-get (agent-shell-queue-train-status "tr-active") :state) 'active))
       (should (eq (plist-get (agent-shell-queue-train-status "tr-staged") :state) 'staged))))))

(ert-deftest test-asq-train-durable-inbox-dedup-and-conflict ()
  (test-asq-train--with-clean-env
   (let* ((ev '(:schema-version 1 :event-id "in-1" :source "github"
                :type observation :observed-at 1000 :received-at 1001
                :payload (:sha "abc")))
          (r1 (agent-shell-queue-publish-event ev agent-shell-queue-train-state-dir))
          (r2 (agent-shell-queue-publish-event ev agent-shell-queue-train-state-dir))
          (ev2 (plist-put (copy-sequence ev) :payload '(:sha "DIFFERENT")))
          (r3 (agent-shell-queue-publish-event ev2 agent-shell-queue-train-state-dir)))
     (should (eq (plist-get r1 :outcome) 'accepted))
     (should (eq (plist-get r2 :outcome) 'duplicate))
     (should (eq (plist-get r3 :outcome) 'conflict)))))

(ert-deftest test-asq-train-mcp-register-real-handlers ()
  "Verify train MCP tools register real handlers (not stripped :handler)."
  (require 'mcpkit)
  (require 'agent-shell-queue-train-mcp)
  (test-asq-train--with-clean-env
   (let ((mcpkit-registry nil))
     (mcpkit-define-service 'asq)
     (agent-shell-queue-train-mcp-register)
     (let* ((tools (mcpkit-service-tools (mcpkit-get-service 'asq)))
            (list-tool (map-elt tools "asq_train_list"))
            (res nil))
       (should list-tool)
       (should (= (hash-table-count tools) 7))
       (funcall (mcpkit-tool-handler list-tool) nil
                (lambda (err val) (should-not err) (setq res val)))
       (should (null res))))))

(provide 'test-agent-shell-queue-train)
;;; test-agent-shell-queue-train.el ends here
