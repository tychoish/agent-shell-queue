;;; test-agent-shell-queue-fleet.el --- Shared fleet store tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'agent-shell-queue-fleet)

(defmacro test-asq-fleet--with-env (&rest body)
  "Run BODY with an isolated temp fleet directory and SQLite DB."
  (declare (indent 0))
  `(progn
     (skip-unless (fboundp 'sqlite-open))
     (let* ((tmp-dir (make-temp-file "asq-fleet-test-" t))
            (agent-shell-queue-fleet-directory nil)
            (agent-shell-queue-train-state-dir nil)
            (agent-shell-queue-db-file nil)
            (agent-shell-queue-db--connection nil)
            (agent-shell-queue-db--saved-save-function nil)
            (agent-shell-queue-db--saved-load-function nil)
            (agent-shell-queue-db--saved-state-file-function nil)
            (agent-shell-queue-save-function nil)
            (agent-shell-queue-load-function nil)
            (agent-shell-queue-state-file-function (lambda () (expand-file-name "q.el" tmp-dir)))
            (agent-shell-queue-dispatcher-lease-backend nil)
            (agent-shell-queue-dispatcher--resource-leases (make-hash-table :test #'equal))
            (agent-shell-queue-fleet--enabled nil)
            (agent-shell-queue-fleet--saved-db-file nil)
            (agent-shell-queue-fleet--saved-lease-backend nil)
            (agent-shell-queue-fleet--saved-fleet-directory nil)
            (agent-shell-queue-fleet--sessions (make-hash-table :test #'equal)))
       (unwind-protect
           (progn ,@body)
         (ignore-errors (agent-shell-queue-fleet-disable))
         (ignore-errors (agent-shell-queue-db--close))
         (ignore-errors (delete-directory tmp-dir t))))))

(ert-deftest test-asq-fleet-instance-neutral-train-directory ()
  (test-asq-fleet--with-env
    (let ((agent-shell-queue-fleet-directory tmp-dir)
          (agent-shell-queue-train-state-dir nil))
      (should (equal (agent-shell-queue-train-state-directory)
                     (expand-file-name "trains" tmp-dir))))
    (let ((agent-shell-queue-fleet-directory nil)
          (agent-shell-queue-train-state-dir nil))
      (should (not (string-prefix-p (expand-file-name "trains" tmp-dir)
                                    (agent-shell-queue-train-state-directory)))))))

(ert-deftest test-asq-fleet-sqlite-lease-contention-and-reclaim ()
  (test-asq-fleet--with-env
    (agent-shell-queue-fleet-enable tmp-dir :role 'coordinator)
    (let* ((res "/repo/shared")
           (alive-pids (list 1111 2222))
           (liveness (lambda (pid) (memq pid alive-pids)))
           (r1 (agent-shell-queue-db-acquire-lease
                :resource res :train-id "t1" :task-id "a" :attempt-id "att-1"
                :instance-id "inst-a" :pid 1111 :target-id "sp-a"
                :now 1000 :ttl 60 :liveness-fn liveness))
           (r2 (agent-shell-queue-db-acquire-lease
                :resource res :train-id "t2" :task-id "b" :attempt-id "att-2"
                :instance-id "inst-b" :pid 2222 :target-id "sp-b"
                :now 1010 :ttl 60 :liveness-fn liveness)))
      (should (plist-get r1 :granted))
      (should-not (plist-get r2 :granted))
      (should (equal (plist-get (plist-get r2 :holder) :instance-id) "inst-a"))
      ;; Same attempt renews cleanly
      (should (plist-get
               (agent-shell-queue-db-acquire-lease
                :resource res :train-id "t1" :task-id "a" :attempt-id "att-1"
                :instance-id "inst-a" :pid 1111 :now 1020 :ttl 60
                :liveness-fn liveness)
               :renewed))
      ;; Dead PID allows immediate reclaim by inst-b
      (setq alive-pids (list 2222))
      (let ((r3 (agent-shell-queue-db-acquire-lease
                 :resource res :train-id "t2" :task-id "b" :attempt-id "att-2"
                 :instance-id "inst-b" :pid 2222 :target-id "sp-b"
                 :now 1025 :ttl 60 :liveness-fn liveness)))
        (should (plist-get r3 :granted))
        (should (plist-get r3 :reclaimed)))
      ;; Expired lease reclaimed via dispatcher sweep
      (let ((reclaimed (agent-shell-queue-dispatcher-reclaim-stale-leases
                        :now 2000 :liveness-fn liveness)))
        (should (= (length reclaimed) 1))
        (should (null (agent-shell-queue-dispatcher-list-leases)))))))

(ert-deftest test-asq-fleet-sessions-extended-schema-and-proxy-sync ()
  (test-asq-fleet--with-env
    (let ((registered nil)
          (unregistered nil))
      (cl-letf (((symbol-function 'mcpkit-proxy-register-route)
                 (lambda (tid port) (push (cons tid port) registered)))
                ((symbol-function 'mcpkit-proxy-unregister-route)
                 (lambda (tid) (push tid unregistered))))
        (agent-shell-queue-fleet-enable tmp-dir :role 'coordinator
                                        :target-id "coord-1" :mcp-port 9100 :now 500)
        (should (equal registered '(("coord-1" . 9100))))
        (agent-shell-queue-db-save-session
         :buffer-name "*fleet-leaf-1*"
         :session-id "sid-1"
         :agent-id 'claude-code
         :cwd "/repo/wt-1"
         :runtime 'gptel-agent
         :runtime-meta '(:preset "gptel-agent" :transcript "/tmp/t.org")
         :instance-id "worker-1"
         :target-id "sp-1"
         :role 'leaf
         :parent-session-id "fd-1"
         :permission-profile 'leaf-worktree
         :model-id "sonnet"
         :provider "claude"
         :train-id "tr-1"
         :status 'running
         :usage '(:input-tokens 42 :output-tokens 10 :cost-usd 0.01))
        (let ((loaded (car (agent-shell-queue-db-load-sessions "*fleet-leaf-1*"))))
          (should (eq (plist-get loaded :runtime) 'gptel-agent))
          (should (eq (plist-get loaded :role) 'leaf))
          (should (eq (plist-get loaded :permission-profile) 'leaf-worktree))
          (should (equal (plist-get (plist-get loaded :runtime-meta) :preset)
                         "gptel-agent"))
          (should (= (plist-get (plist-get loaded :usage) :input-tokens) 42)))
        ;; Register stale worker and verify proxy route sync unregisters it
        (agent-shell-queue-db-register-instance
         :instance-id "dead-w" :role 'worker :pid 999999
         :target-id "sp-dead" :mcp-port 9200 :now 100)
        (let ((sync (agent-shell-queue-fleet-sync-proxy-routes
                     :now 550 :max-age 180
                     :liveness-fn (lambda (pid) (= pid (emacs-pid))))))
          (should (member "coord-1" (plist-get sync :registered)))
          (should (member "sp-dead" (plist-get sync :unregistered))))))))

(provide 'test-agent-shell-queue-fleet)
;;; test-agent-shell-queue-fleet.el ends here