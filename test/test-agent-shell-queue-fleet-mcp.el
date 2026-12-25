;;; test-agent-shell-queue-fleet-mcp.el --- Fleet dispatch MCP tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'test-helper)
(require 'agent-shell-queue-mcp)
(require 'agent-shell-queue-train-mcp)
(require 'agent-shell-queue-fleet)

(defun test-asq-fmcp--call (tool args)
  "Invoke ASQ MCP TOOL handler with ARGS and return result plist."
  (let ((tool-obj (map-elt (mcpkit-service-tools agent-shell-queue-mcp-service)
                           (format "%s" tool)))
        (outcome nil))
    (funcall (mcpkit-tool-handler tool-obj) args
             (lambda (err res) (setq outcome (cons err res))))
    (when (car outcome)
      (error "%s" (car outcome)))
    (cdr outcome)))

(defmacro test-asq-fmcp--with-env (&rest body)
  "Run BODY with isolated fleet, dispatch, and runtime registries."
  (declare (indent 0))
  `(let ((agent-shell-queue-fleet--sessions (make-hash-table :test #'equal))
         (agent-shell-queue-train--dispatch-index (make-hash-table :test #'equal))
         (agent-shell-queue-dispatcher--resource-leases (make-hash-table :test #'equal))
         (agent-shell-queue-dispatcher-lease-backend nil)
         (agent-shell-queue-runtime--registry (make-hash-table :test #'eq))
         (agent-shell-queue-db--connection nil)
         (agent-shell-queue-fleet-sprite-spawner nil)
         (agent-shell-queue-fleet-sprite-stopper nil)
         (mcpkit--request-role nil))
     (agent-shell-queue-train-mcp-register)
     (agent-shell-queue-fleet-mcp-register)
     ,@body))

(ert-deftest test-asq-fleet-mcp-roundtrip-with-mock-gptel-runtime ()
  (test-asq-fmcp--with-env
    (let* ((buf (generate-new-buffer " *mock-gptel-leaf*"))
           (submitted nil)
           (steered nil)
           (mock-rt
            (agent-shell-queue-runtime-create
             :id 'mock-gptel
             :buffer-p (lambda (b) (eq b buf))
             :list-buffers (lambda () (list buf))
             :spawn (lambda (_spec) buf)
             :submit (lambda (_b text &optional _spec) (setq submitted text) 1)
             :steer (lambda (_b text) (setq steered text) 'steered)
             :usage (lambda (_b) '(:runtime mock-gptel :input-tokens 12))
             :configure (lambda (_b _s) '(:ok t))
             :kill-session (lambda (b) (when (buffer-live-p b) (kill-buffer b))))))
      (unwind-protect
          (progn
            (agent-shell-queue-register-runtime mock-rt)
            (let* ((res (test-asq-fmcp--call
                         'asq_dispatch_task
                         '(:train_id "tr-1"
                           :task_id "tk-1"
                           :objective "Write tests"
                           :directory "/tmp/fleet-proj"
                           :runtime "mock-gptel"
                           :parent_session_id "fd-1"
                           :permission_profile "leaf-worktree")))
                   (sid (plist-get res :session-id))
                   (dtok (plist-get res :dispatch-token)))
              (should (plist-get res :ok))
              (should (eq (plist-get res :runtime) 'mock-gptel))
              (should (equal submitted "Write tests"))
              (should (eq (plist-get (agent-shell-queue-find-dispatch dtok) :status)
                          'found))
              (let ((st (test-asq-fmcp--call
                         'asq_session_status (list :session_id sid))))
                (should (plist-get st :found))
                (should (equal (plist-get st :parent-session-id) "fd-1"))
                (should (= (plist-get (plist-get st :usage) :input-tokens) 12)))
              (let ((steer (test-asq-fmcp--call
                            'asq_steer_session
                            (list :session_id sid :prompt "Check edge case"))))
                (should (plist-get steer :ok))
                (should (eq (plist-get steer :delivery) 'steered))
                (should (equal steered "Check edge case")))
              (let ((killed (agent-shell-queue-fleet-kill-session sid)))
                (should (plist-get killed :ok))
                (should-not (buffer-live-p buf)))))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-asq-fleet-mcp-refuses-coordinator-and-leaf-caller ()
  (test-asq-fmcp--with-env
    (should-error
     (agent-shell-queue-fleet-spawn-session
      :sprite-name "coordinator" :directory "/tmp" :worktree-policy 'sprite)
     :type 'user-error)
    (should-error
     (agent-shell-queue-fleet-spawn-session
      :sprite-name "main" :directory "/tmp" :worktree-policy 'sprite)
     :type 'user-error)
    (let ((mcpkit--request-role 'leaf))
      (let ((res (test-asq-fmcp--call
                  'asq_spawn_session '(:role "leaf" :directory "/tmp"))))
        (should (eq (plist-get res :outcome) 'forbidden)))
      (let ((res (test-asq-fmcp--call
                  'asq_dispatch_task '(:objective "x" :directory "/tmp"))))
        (should (eq (plist-get res :outcome) 'forbidden)))
      (let ((res (test-asq-fmcp--call
                  'asq_steer_session '(:session_id "s1" :prompt "x"))))
        (should (eq (plist-get res :outcome) 'forbidden))))))

(ert-deftest test-asq-fleet-mcp-sprite-spawn-and-kill ()
  (test-asq-fmcp--with-env
    (let ((spawned nil)
          (stopped nil)
          (routes nil))
      (setq agent-shell-queue-fleet-sprite-spawner
            (lambda (&rest args)
              (setq spawned args)
              '(:target-id "sp-99" :full-name "work.99.sp"
                :worktree "/tmp/repo/.wt/sp-99" :port 44444)))
      (setq agent-shell-queue-fleet-sprite-stopper
            (lambda (tid &rest args)
              (setq stopped (cons tid args))))
      (cl-letf (((symbol-function 'mcpkit-proxy-register-route)
                 (lambda (tid port) (push (cons tid port) routes)))
                ((symbol-function 'mcpkit-proxy-unregister-route)
                 (lambda (tid) (setq routes (assoc-delete-all tid routes)))))
        (let* ((res (test-asq-fmcp--call
                     'asq_spawn_session
                     '(:session_id "s-sp" :directory "/tmp/repo"
                       :worktree_policy "sprite" :sprite_name "worker-a"))))
          (should (equal (plist-get res :target-id) "sp-99"))
          (should (equal (plist-get spawned :name) "worker-a"))
          (should (equal (cdr (assoc "sp-99" routes)) 44444))
          (agent-shell-queue-fleet-kill-session "s-sp" :cleanup-worktree t)
          (should (equal (car stopped) "sp-99"))
          (should-not (assoc "sp-99" routes)))))))

(provide 'test-agent-shell-queue-fleet-mcp)
;;; test-agent-shell-queue-fleet-mcp.el ends here