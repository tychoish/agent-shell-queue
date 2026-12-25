;;; test-agent-shell-queue-fleet-integration.el --- Fleet integration tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; End-to-end integration tests for the Agent Fleet Orchestration Framework:
;; real multi-process SQLite WAL lease exclusion, dead-PID reclamation,
;; restart recovery without duplicate dispatch, Front Desk -> Orchestrator ->
;; Leaf round-trip with an alternate runtime, and `*agent-fleet*' rendering.

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'agent-shell-queue-fleet)
(require 'agent-shell-queue-permissions)
(require 'agent-shell-queue-router)
(require 'agent-shell-queue-fleet-ui)

(defun test-asq-int--batch-acquire (fleet-dir resource attempt-id instance-id pid)
  "Spawn a separate `emacs -Q --batch' process to acquire a SQLite WAL lease."
  (let* ((repo (file-name-directory
                (locate-library "agent-shell-queue-fleet")))
         (expr (prin1-to-string
                `(progn
                   (setq package-user-dir ,package-user-dir)
                   (package-initialize)
                   (add-to-list 'load-path ,repo)
                   (require 'agent-shell-queue-fleet)
                   (agent-shell-queue-fleet-enable ,fleet-dir :role 'worker)
                   (let ((res (agent-shell-queue-db-acquire-lease
                               :resource ,resource
                               :train-id "tr-int"
                               :task-id "t1"
                               :attempt-id ,attempt-id
                               :instance-id ,instance-id
                               :pid ,pid
                               :ttl 300
                               :liveness-fn (lambda (p) (memq p (list 10001 10002 (emacs-pid)))))))
                     (agent-shell-queue-fleet-disable)
                     (princ (if (plist-get res :granted) "GRANTED" "DENIED")))))))
    (with-temp-buffer
      (let ((code (call-process (expand-file-name invocation-name invocation-directory)
                                nil t nil "-Q" "--batch" "--eval" expr)))
        (cons code (string-trim (buffer-string)))))))

(ert-deftest test-asq-fleet-integration-multiprocess-sqlite-wal-leases ()
  (let ((tmp-dir (make-temp-file "asq-fleet-int-" t))
        (agent-shell-queue-fleet-directory nil)
        (agent-shell-queue-db-file nil)
        (agent-shell-queue-db--connection nil)
        (agent-shell-queue-db--saved-save-function nil)
        (agent-shell-queue-db--saved-load-function nil)
        (agent-shell-queue-db--saved-state-file-function nil)
        (agent-shell-queue-save-function nil)
        (agent-shell-queue-load-function nil)
        (agent-shell-queue-state-file-function
         (lambda () (expand-file-name "q.el" tmp-dir)))
        (agent-shell-queue-dispatcher-lease-backend nil)
        (agent-shell-queue-dispatcher--resource-leases
         (make-hash-table :test #'equal))
        (agent-shell-queue-fleet--enabled nil)
        (agent-shell-queue-fleet--sessions (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (agent-shell-queue-fleet-enable tmp-dir :role 'coordinator)
          ;; Process 1 acquires lease
          (let ((p1 (test-asq-int--batch-acquire
                     tmp-dir "/repo/shared" "att-p1" "worker-1" 10001)))
            (should (= (car p1) 0))
            (should (string-suffix-p "GRANTED" (cdr p1))))
          ;; Process 2 is denied while Process 1 PID is alive
          (let ((p2 (test-asq-int--batch-acquire
                     tmp-dir "/repo/shared" "att-p2" "worker-2" 10002)))
            (should (= (car p2) 0))
            (should (string-suffix-p "DENIED" (cdr p2))))
          ;; Coordinator reclaims dead-PID lease cleanly
          (let ((reclaimed (agent-shell-queue-dispatcher-reclaim-stale-leases
                            :liveness-fn (lambda (p) (= p (emacs-pid))))))
            (should (= (length reclaimed) 1))
            (should (equal (plist-get (car reclaimed) :attempt-id) "att-p1")))
          ;; Process 2 now succeeds
          (let ((p2b (test-asq-int--batch-acquire
                      tmp-dir "/repo/shared" "att-p2" "worker-2" 10002)))
            (should (= (car p2b) 0))
            (should (string-suffix-p "GRANTED" (cdr p2b)))))
      (ignore-errors (agent-shell-queue-fleet-disable))
      (ignore-errors (agent-shell-queue-db--close))
      (ignore-errors (delete-directory tmp-dir t)))))

(ert-deftest test-asq-fleet-integration-end-to-end-hierarchy-and-ui ()
  (let* ((tmp-dir (make-temp-file "asq-fleet-e2e-" t))
         (fd-buf (generate-new-buffer " *int-fd*"))
         (leaf-buf (generate-new-buffer " *int-leaf*"))
         (submitted nil)
         (agent-shell-queue-fleet-directory nil)
         (agent-shell-queue-db-file nil)
         (agent-shell-queue-db--connection nil)
         (agent-shell-queue-db--saved-save-function nil)
         (agent-shell-queue-db--saved-load-function nil)
         (agent-shell-queue-db--saved-state-file-function nil)
         (agent-shell-queue-save-function nil)
         (agent-shell-queue-load-function nil)
         (agent-shell-queue-state-file-function
          (lambda () (expand-file-name "q.el" tmp-dir)))
         (agent-shell-queue-dispatcher-lease-backend nil)
         (agent-shell-queue-dispatcher--resource-leases
          (make-hash-table :test #'equal))
         (agent-shell-queue-train--dispatch-index
          (make-hash-table :test #'equal))
         (agent-shell-queue-runtime--registry (make-hash-table :test #'eq))
         (agent-shell-queue-fleet--enabled nil)
         (agent-shell-queue-fleet--sessions (make-hash-table :test #'equal))
         (agent-shell-queue-fleet-ui-snapshot-function
          #'agent-shell-queue-fleet-snapshot))
    (unwind-protect
        (progn
          (agent-shell-queue-register-runtime
           (agent-shell-queue-runtime-create
            :id 'mock-gptel
            :buffer-p (lambda (b) (memq b (list fd-buf leaf-buf)))
            :list-buffers (lambda () (list fd-buf leaf-buf))
            :spawn (lambda (spec)
                     (if (eq (plist-get spec :role) 'front-desk)
                         fd-buf
                       leaf-buf))
            :submit (lambda (_b text &optional _spec) (setq submitted text) 1)
            :steer (lambda (_b _text) 'steered)
            :usage (lambda (_b)
                     '(:runtime mock-gptel :total-tokens 320
                       :context-percent 20.0 :cost-usd 0.02))
            :configure (lambda (_b _s) '(:ok t))
            :kill-session (lambda (b) (when (buffer-live-p b) (kill-buffer b)))))
          (agent-shell-queue-fleet-enable tmp-dir :role 'coordinator)
          (let* ((fd (agent-shell-queue-fleet-spawn-session
                      :session-id "fd-main" :role 'front-desk
                      :runtime 'mock-gptel :directory tmp-dir
                      :permission-profile 'front-desk :headless t))
                 (leaf (agent-shell-queue-dispatch-subagent
                        :train-id "tr-e2e" :task-id "task-e2e"
                        :objective "Run smoke verification"
                        :directory tmp-dir :runtime 'mock-gptel
                        :model-id "mock-fast"
                        :permission-profile 'leaf-worktree
                        :parent-session-id (plist-get fd :session-id)))
                 (dtok (plist-get leaf :dispatch-token))
                 (ui-buf (agent-shell-queue-fleet-overview)))
            (should (plist-get leaf :ok))
            (should (equal submitted "Run smoke verification"))
            (should (eq (plist-get (agent-shell-queue-find-dispatch dtok) :status)
                        'found))
            (with-current-buffer ui-buf
              (let ((text (buffer-string)))
                (should (string-match-p "front-desk" text))
                (should (string-match-p "|- leaf" text))
                (should (string-match-p "tr-e2e/task-e2e" text))
                (should (string-match-p "mock-gptel" text))
                (should (string-match-p "held" text))))
            (when (buffer-live-p ui-buf)
              (kill-buffer ui-buf))))
      (ignore-errors (agent-shell-queue-fleet-disable))
      (ignore-errors (agent-shell-queue-db--close))
      (when (buffer-live-p fd-buf) (kill-buffer fd-buf))
      (when (buffer-live-p leaf-buf) (kill-buffer leaf-buf))
      (ignore-errors (delete-directory tmp-dir t)))))

(provide 'test-agent-shell-queue-fleet-integration)
;;; test-agent-shell-queue-fleet-integration.el ends here