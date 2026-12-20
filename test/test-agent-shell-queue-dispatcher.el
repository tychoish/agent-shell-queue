;;; test-agent-shell-queue-dispatcher.el --- Tests for adaptive dispatcher and results -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for `agent-shell-queue-dispatcher' and `agent-shell-queue-train-mcp':
;; fair round-robin selection, resource mutation leases, read-only concurrency,
;; reentrant wakeup coalescing, dispatch-token reconciliation, multi-channel
;; evidence capture, and caller-capability event publication.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'agent-shell-queue-core)
(require 'agent-shell-queue-dispatcher)

(defmacro test-asq-disp--with-clean-env (&rest body)
  "Run BODY with isolated dispatcher, train store, and evidence tables."
  `(let ((agent-shell-queue-train--store (make-hash-table :test #'equal))
         (agent-shell-queue-train--inbox-index (make-hash-table :test #'equal))
         (agent-shell-queue-train--inbox-seq 0)
         (agent-shell-queue-train--dispatch-index (make-hash-table :test #'equal))
         (agent-shell-queue-train--attempt-evidence (make-hash-table :test #'equal))
         (agent-shell-queue-dispatcher--resource-leases (make-hash-table :test #'equal))
         (agent-shell-queue-dispatcher--effect-handlers (make-hash-table :test #'eq))
         (agent-shell-queue-dispatcher--item-to-attempt (make-hash-table :test #'equal))
         (agent-shell-queue-dispatcher--rr-cursor 0)
         (agent-shell-queue-dispatcher--in-pass nil)
         (agent-shell-queue-dispatcher--wakeup-coalesced nil)
         (agent-shell-queue-dispatcher--timer nil)
         (tmp-dir (make-temp-file "asq-disp-test-" t)))
     (unwind-protect
         (let ((agent-shell-queue-train-state-dir tmp-dir))
           ,@body)
       (agent-shell-queue-dispatcher-stop)
       (ignore-errors (delete-directory tmp-dir t)))))

(ert-deftest test-asq-dispatcher-fair-claims-and-resource-lease ()
  (test-asq-disp--with-clean-env
   (let ((lim '(:max-turns 4 :max-retries 2 :max-duration 3600))
         (dispatched nil))
     (agent-shell-queue-dispatcher-register-effect-handler
      'dispatch (lambda (eff _tr) (push eff dispatched)))
     ;; Two trains on SAME resource: only one mutating attempt may hold the lease
     (agent-shell-queue-train-create
      :id "tr-a" :resource "/repo/shared" :limits lim
      :tasks '((:id "t1" :depends-on nil)) :now 1000)
     (agent-shell-queue-train-create
      :id "tr-b" :resource "/repo/shared" :limits lim
      :tasks '((:id "t1" :depends-on nil)) :now 1000)
     ;; Third train on SAME resource with read-only task: runs concurrently
     (agent-shell-queue-train-create
      :id "tr-ro" :resource "/repo/shared" :limits lim
      :tasks '((:id "t1" :depends-on nil :read-only t)) :now 1000)
     (agent-shell-queue-train-activate "tr-a" :now 1001)
     (agent-shell-queue-train-activate "tr-b" :now 1001)
     (agent-shell-queue-train-activate "tr-ro" :now 1001)
     (let ((res (agent-shell-queue-dispatcher-run-pass :now 1010 :reschedule nil)))
       ;; 1 mutating + 1 read-only = 2 claimed; second mutating train waits on lease
       (should (= (plist-get res :claimed) 2))
       (should (= (length dispatched) 2))
       ;; Dispatch token lookup finds exact item
       (let* ((tok (plist-get (car dispatched) :dispatch-token))
              (found (agent-shell-queue-find-dispatch tok)))
         (should (eq (plist-get found :status) 'found)))))))

(ert-deftest test-asq-dispatcher-reentrant-coalescing-and-idle-stop ()
  (test-asq-disp--with-clean-env
   ;; With no active trains, next wakeup delay is nil (timer stops)
   (should-not (agent-shell-queue-dispatcher--next-wakeup-delay 1000))
   ;; Reentrant run-pass coalesces instead of recursing
   (let ((agent-shell-queue-dispatcher--in-pass t))
     (let ((res (agent-shell-queue-dispatcher-run-pass :now 1000 :reschedule nil)))
       (should (= (plist-get res :claimed) 0))
       (should (plist-get res :coalesced))
       (should agent-shell-queue-dispatcher--wakeup-coalesced)))))

(ert-deftest test-asq-results-evidence-ranking-and-capability-gate ()
  (test-asq-disp--with-clean-env
   (let ((lim '(:max-turns 4 :max-retries 2 :max-duration 3600)))
     (agent-shell-queue-train-create
      :id "tr-r" :resource "/tmp/work" :limits lim
      :tasks '((:id "t1" :depends-on nil)) :now 1000)
     (agent-shell-queue-train-activate "tr-r" :now 1001)
     (let* ((pass (agent-shell-queue-dispatcher-run-pass :now 1010 :reschedule nil))
            (eff (car (plist-get pass :effects)))
            (att-id (plist-get eff :attempt-id))
            (etok (plist-get eff :execution-token))
            ;; Transcript fallback recorded first (unverified)
            (tr-ev (agent-shell-queue-capture-output
                    att-id 'transcript-extraction "I think I am done" :now 1015))
            ;; Structured result submitted with valid token
            (sub (agent-shell-queue-submit-result
                  (list :train-id "tr-r" :task-id "t1" :attempt-id att-id
                        :execution-token etok :generation 1 :outcome 'succeeded
                        :idempotency-key "ik-1" :final t :summary "All green")
                  :allowed-roots '("/tmp/work") :now 1020))
            ;; Later transcript chunk cannot overwrite stronger structured evidence
            (_ (agent-shell-queue-capture-output
                att-id 'transcript-extraction "trailing noise" :now 1025))
            (best (agent-shell-queue-best-evidence att-id)))
       (should-not (plist-get tr-ev :verified))
       (should (eq (plist-get sub :outcome) 'accepted))
       (should (plist-get sub :recorded))
       (should-not (plist-get sub :verified))
       (should (eq (plist-get best :channel) 'structured-submission))))
   (require 'agent-shell-queue-train-mcp)
   ;; Agent caller cannot spoof human/github event sources or unauthorized event types
   (let ((spoof-src (agent-shell-queue-train-publish-event-checked
                     '(:schema-version 1 :event-id "s1" :source "human"
                       :type observation :observed-at 1000 :received-at 1001)
                     'agent))
         (spoof-type (agent-shell-queue-train-publish-event-checked
                      '(:schema-version 1 :event-id "s2" :source "worker"
                        :type activate :observed-at 1000 :received-at 1001)
                      'agent)))
     (should (eq (plist-get spoof-src :outcome) 'forbidden))
     (should (eq (plist-get spoof-type :outcome) 'forbidden)))))

(ert-deftest test-asq-results-implemented-in-train-core ()
  (dolist (function '(agent-shell-queue-capture-output
                      agent-shell-queue-best-evidence
                      agent-shell-queue-submit-result))
    (should (equal (file-name-base (symbol-file function 'defun))
                   "agent-shell-queue-train"))))

(ert-deftest test-asq-evidence-transcript-byte-limit ()
  (test-asq-disp--with-clean-env
   (let ((agent-shell-queue-capture-transcript-max-bytes 3))
     (dolist (example '(("éé" . "é") ("éabcd" . "éa")
                        ("abcd" . "abc") ("éa" . "éa")))
       (let ((payload (car example)))
       (let ((captured (plist-get (agent-shell-queue-capture-output
                                   "attempt" 'transcript-extraction payload)
                                  :payload)))
         (should (<= (string-bytes captured) 3))
         (should (equal captured (cdr example))))))
     (let ((agent-shell-queue-capture-transcript-max-bytes 0))
       (should (equal (plist-get (agent-shell-queue-capture-output
                                  "attempt" 'transcript-extraction "é")
                                 :payload)
                      ""))))))

(ert-deftest test-asq-results-persist-accepted-and-conflicting-finals ()
  (test-asq-disp--with-clean-env
   (agent-shell-queue-train-create
    :id "tr-persist" :resource "/tmp/work"
    :limits '(:max-turns 4 :max-retries 2 :max-duration 3600)
    :tasks '((:id "t1" :depends-on nil)) :now 1000)
   (agent-shell-queue-train-activate "tr-persist" :now 1001)
   (let* ((pass (agent-shell-queue-dispatcher-run-pass :now 1010 :reschedule nil))
          (effect (car (plist-get pass :effects)))
          (result (list :train-id "tr-persist" :task-id "t1"
                        :attempt-id (plist-get effect :attempt-id)
                        :execution-token (plist-get effect :execution-token)
                        :generation 1 :outcome 'succeeded :idempotency-key "key-1"
                        :final t :summary "done"))
          (accepted (agent-shell-queue-submit-result result :now 1020 :state-dir tmp-dir))
          (duplicate (agent-shell-queue-submit-result result :now 1021 :state-dir tmp-dir))
          (conflicting (plist-put (copy-sequence result) :idempotency-key "key-2"))
          (conflict (agent-shell-queue-submit-result conflicting :now 1022 :state-dir tmp-dir))
          (loaded (plist-get (agent-shell-queue-train-load-record "tr-persist" tmp-dir) :train))
          (task (agent-shell-queue-train--find-task (plist-get loaded :tasks) "t1")))
     (should (eq (plist-get accepted :outcome) 'accepted))
     (should (eq (plist-get duplicate :outcome) 'duplicate))
     (should (eq (plist-get conflict :outcome) 'conflict))
     (should (eq (agent-shell-queue-train--sym (plist-get task :state)) 'blocked)))))

(ert-deftest test-asq-dispatcher-admits-multi-round-via-asq-bridge ()
  "Dispatcher admits Round 1 into ASQ, completes via ASQ hook, then admits Round 2."
  (test-asq-disp--with-clean-env
   (let ((agent-shell-queue--store
          (agent-shell-queue--make-store :items nil :format 'plist :file nil))
         (agent-shell-queue--queue (agent-shell-queue-queue--make))
         (agent-shell-queue--loaded t)
         (agent-shell-queue--subscriptions nil)
         (agent-shell-queue--wait-timers nil)
         (agent-shell-queue--pause-timers nil))
     (cl-letf (((symbol-function 'agent-shell-queue--save) #'ignore)
               ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore)
               ((symbol-function 'agent-shell-queue--alert) #'ignore)
               ((symbol-function 'agent-shell-queue--alert-if-empty) #'ignore)
               ((symbol-function 'agent-shell-queue--append-done-log) #'ignore)
               ((symbol-function 'agent-shell-queue--dispatch-ready-item) #'ignore))
       (agent-shell-queue-dispatcher-install-asq-bridge)
       (let ((now (float-time)))
         (agent-shell-queue-train-create
          :id "tr-bridge" :resource "/tmp/bridge-repo"
          :limits '(:max-turns 6 :max-retries 2 :max-duration 3600)
          :tasks '((:id "r1" :prompt "Round 1" :depends-on nil
                    :shell-spec (:strategy new :dir "/tmp/bridge-repo"))
                   (:id "r2" :prompt "Round 2" :depends-on ("r1")
                    :shell-spec (:strategy reuse :dir "/tmp/bridge-repo")))
          :now now)
         (agent-shell-queue-train-activate "tr-bridge" :now (+ now 1))
         (let ((pass1 (agent-shell-queue-dispatcher-run-pass :now (+ now 2) :reschedule nil)))
           (should (= 1 (plist-get pass1 :claimed)))
           (let* ((tok1 (plist-get (car (plist-get pass1 :effects)) :dispatch-token))
                  (rec1 (plist-get (agent-shell-queue-find-dispatch tok1) :item))
                  (qid1 (plist-get rec1 :queue-item-id))
                  (pair1 (agent-shell-queue--item-by-id qid1)))
             (should pair1)
             (should (equal "Round 1" (agent-shell-queue-item-args (cdr pair1))))
             ;; Completing Round 1 in ASQ advances train so Round 2 is admitted in pass2
             (agent-shell-queue--complete-item (cdr pair1) (car pair1))
             (let ((pass2 (agent-shell-queue-dispatcher-run-pass :now (+ now 3) :reschedule nil)))
               (should (= 1 (plist-get pass2 :claimed)))
               (let* ((tok2 (plist-get (car (plist-get pass2 :effects)) :dispatch-token))
                      (rec2 (plist-get (agent-shell-queue-find-dispatch tok2) :item)))
                 (should (equal "r2" (plist-get rec2 :task-id))))))))))))

(provide 'test-agent-shell-queue-dispatcher)
;;; test-agent-shell-queue-dispatcher.el ends here
