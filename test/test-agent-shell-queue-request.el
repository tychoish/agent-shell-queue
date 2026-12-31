;;; test-agent-shell-queue-request.el --- Request facade tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'test-helper)
(require 'agent-shell-queue-runtime)
(require 'agent-shell-queue-request)

(defmacro test-asq-req--with-mock-runtime (rt-id &rest body)
  "Run BODY with an isolated registry containing mock runtime RT-ID.
Binds `mock-buf', `mock-submitted', `mock-spawned-spec', `mock-emit',
and `mock-interrupted'."
  (declare (indent 1))
  `(let ((agent-shell-queue-runtime--registry (make-hash-table :test #'eq))
         (agent-shell-queue-default-runtime ,rt-id)
         (mock-buf (generate-new-buffer (format " *mock-%s*" ,rt-id)))
         (mock-submitted nil)
         (mock-spawned-spec nil)
         (mock-sub-cb nil)
         (mock-interrupted nil))
     (let ((mock-emit
            (lambda (payload)
              (when mock-sub-cb
                (funcall mock-sub-cb payload))))
           (mock-rt
            (agent-shell-queue-runtime-create
             :id ,rt-id
             :buffer-p (lambda (b) (eq b mock-buf))
             :list-buffers (lambda () (list mock-buf))
             :spawn (lambda (spec)
                      (setq mock-spawned-spec spec)
                      mock-buf)
             :submit (lambda (_b text &optional _spec)
                       (push text mock-submitted)
                       (length mock-submitted))
             :subscribe (lambda (_b _event cb)
                          (setq mock-sub-cb cb)
                          'sub-1)
             :unsubscribe (lambda (_b _h)
                            (setq mock-sub-cb nil)
                            t)
             :extract-response (lambda (_b _tok) "")
             :interrupt (lambda (_b &optional _force)
                          (setq mock-interrupted t)
                          t)
             :usage (lambda (_b)
                      (list :runtime ,rt-id :input-tokens 10 :output-tokens 5))
             :kill-session (lambda (b)
                             (when (buffer-live-p b) (kill-buffer b))))))
       (ignore mock-emit)
       (agent-shell-queue-register-runtime mock-rt)
       (unwind-protect
           (progn ,@body)
         (when (buffer-live-p mock-buf)
           (kill-buffer mock-buf))))))

(ert-deftest test-asq-req-success-and-usage ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (let (got-resp got-info)
      (let ((handle (agent-shell-queue-request
                     "Summarize changes"
                     :runtime 'mock-acp
                     :cwd "/tmp"
                     :callback (lambda (resp info)
                                 (setq got-resp resp got-info info)))))
        (should (eq (plist-get handle :runtime) 'mock-acp))
        (should (equal (car mock-submitted) "Summarize changes"))
        (funcall mock-emit '(:status done :response "All good"))
        (should (equal got-resp "All good"))
        (should (eq (plist-get got-info :status) 'done))
        (should (= (plist-get (plist-get got-info :usage) :input-tokens) 10))
        (should-not mock-sub-cb)))))

(ert-deftest test-asq-req-rejects-unsupported-params-on-acp ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (should-error
     (agent-shell-queue-request "Hi" :runtime 'mock-acp :temperature 0.2)
     :type 'user-error)
    (should-error
     (agent-shell-queue-request "Hi" :runtime 'mock-acp :max-tokens 128)
     :type 'user-error)
    (let (got-err)
      (agent-shell-queue-request
       "Hi"
       :runtime 'mock-acp
       :temperature 0.2
       :on-error (lambda (err _info) (setq got-err err)))
      (should (eq (plist-get got-err :code) :unsupported-parameter)))))

(ert-deftest test-asq-req-rejects-tools-without-ephemeral-flag ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (let (got-err)
      (agent-shell-queue-request
       "Hi"
       :runtime 'mock-acp
       :tools (list (list :name "ping" :description "Ping"
                          :function (lambda () "pong")))
       :on-error (lambda (err _info) (setq got-err err)))
      (should (eq (plist-get got-err :code) :unsupported-tools)))))

(ert-deftest test-asq-req-allows-native-params-on-gptel-agent ()
  (test-asq-req--with-mock-runtime 'gptel-agent
    (let (got-info)
      (agent-shell-queue-request
       "Commit"
       :runtime 'gptel-agent
       :temperature 0.0
       :max-tokens 512
       :system "Be terse"
       :tools '("Bash")
       :callback (lambda (_r info) (setq got-info info)))
      (should (equal (plist-get mock-spawned-spec :temperature) 0.0))
      (should (equal (plist-get mock-spawned-spec :max-tokens) 512))
      (should (equal (plist-get mock-spawned-spec :system) "Be terse"))
      (should (equal (plist-get mock-spawned-spec :allowed-tools) '("Bash")))
      ;; System prompt is native on gptel-agent, not appended to prompt text.
      (should (equal (car mock-submitted) "Commit"))
      (funcall mock-emit '(:status done :response "ok"))
      (should (eq (plist-get got-info :system-mode) 'native)))))

(ert-deftest test-asq-req-appends-system-on-acp ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (let (got-info)
      (agent-shell-queue-request
       "Check repo"
       :runtime 'mock-acp
       :system "Only read files"
       :callback (lambda (_r info) (setq got-info info)))
      (should (string-match-p "Only read files" (car mock-submitted)))
      (should (string-match-p "Check repo" (car mock-submitted)))
      (funcall mock-emit '(:status done :response "ok"))
      (should (eq (plist-get got-info :system-mode) 'appended)))))

(ert-deftest test-asq-req-schema-validation-and-retry ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (let ((schema '(:type "object"
                    :required ("ok" "count")
                    :properties (:ok (:type "boolean")
                                 :count (:type "integer"))))
          got-val got-err)
      (agent-shell-queue-request
       "Return stats"
       :runtime 'mock-acp
       :schema schema
       :schema-retries 1
       :callback (lambda (val _info) (setq got-val val))
       :on-error (lambda (err _info) (setq got-err err)))
      ;; First response missing required field triggers retry.
      (funcall mock-emit '(:status done :response "```json\n{\"ok\": true}\n```"))
      (should-not got-val)
      (should-not got-err)
      (should (= (length mock-submitted) 2))
      (should (string-match-p "count" (car mock-submitted)))
      ;; Second response succeeds.
      (funcall mock-emit
               '(:status done
                 :response "```json\n{\"ok\": true, \"count\": 3}\n```"))
      (should-not got-err)
      (should (eq (cdr (assq 'ok got-val)) t))
      (should (= (cdr (assq 'count got-val)) 3)))))

(ert-deftest test-asq-req-schema-failure-errors-explicitly ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (let ((schema '(:type "object" :required ("ok")))
          got-err)
      (agent-shell-queue-request
       "Return json"
       :runtime 'mock-acp
       :schema schema
       :on-error (lambda (err _info) (setq got-err err)))
      (funcall mock-emit '(:status done :response "not json at all"))
      (should (eq (plist-get got-err :code) :schema-mismatch)))))

(ert-deftest test-asq-req-error-and-abort-paths ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (let (got-err)
      (agent-shell-queue-request
       "Run"
       :runtime 'mock-acp
       :on-error (lambda (err _info) (setq got-err err)))
      (funcall mock-emit '(:status error :error "boom"))
      (should (eq (plist-get got-err :code) :runtime-error))
      (should (equal (plist-get got-err :message) "boom"))
      (should-not mock-sub-cb)))
  (test-asq-req--with-mock-runtime 'mock-acp
    (let (got-err)
      (let ((handle (agent-shell-queue-request
                     "Run"
                     :runtime 'mock-acp
                     :on-error (lambda (err _info) (setq got-err err)))))
        (funcall (plist-get handle :abort))
        (should mock-interrupted)
        (should (eq (plist-get got-err :code) :aborted))
        (should-not mock-sub-cb)))))

(ert-deftest test-asq-req-ephemeral-mcp-fail-closed-when-unavailable ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (let (got-err)
      (cl-letf (((symbol-function 'agent-shell-queue-request--mcpkit-available-p)
                 (lambda () nil)))
        (agent-shell-queue-request
         "Use tool"
         :runtime 'mock-acp
         :tools (list (list :name "echo" :description "Echo"
                            :function (lambda (x) x)))
         :allow-ephemeral-mcp t
         :on-error (lambda (err _info) (setq got-err err))))
      (should (eq (plist-get got-err :code) :mcpkit-unavailable)))))

(defmacro test-asq-req--with-mcpkit (&rest body)
  "Run BODY with isolated `mcpkit' service and role registries.
Uses real `mcpkit' structs when `mcpkit' is loaded so compiled
`cl-defstruct' accessors stay type-safe."
  (declare (indent 0))
  `(let ((services (make-hash-table :test #'eq))
         (roles (make-hash-table :test #'eq)))
     (if (fboundp 'make-mcpkit-service--raw)
         (cl-letf (((symbol-function 'agent-shell-queue-request--mcpkit-available-p)
                    (lambda () t))
                   ((symbol-function 'mcpkit-define-service)
                    (lambda (name &rest _args)
                      (let ((svc (make-mcpkit-service--raw :name name)))
                        (setf (map-elt services name) (mcpkit-service-tools svc))
                        svc)))
                   ((symbol-function 'mcpkit-remove-service)
                    (lambda (name) (map-delete services name)))
                   ((symbol-function 'mcpkit-register-role-policy)
                    (lambda (role &rest args) (setf (map-elt roles role) args)))
                   ((symbol-function 'mcpkit-unregister-role-policy)
                    (lambda (role) (map-delete roles role)))
                   ((symbol-function 'mcpkit--invalidate-snapshots) #'ignore))
           ,@body)
       (cl-letf (((symbol-function 'agent-shell-queue-request--mcpkit-available-p)
                  (lambda () t))
                 ((symbol-function 'mcpkit-define-service)
                  (lambda (name &rest _args)
                    (let ((tools (make-hash-table :test #'equal)))
                      (setf (map-elt services name) tools)
                      (list :name name :tools tools))))
                 ((symbol-function 'mcpkit-service-tools)
                  (lambda (svc) (plist-get svc :tools)))
                 ((symbol-function 'make-mcpkit-tool)
                  (lambda (&rest args) args))
                 ((symbol-function 'mcpkit-remove-service)
                  (lambda (name) (map-delete services name)))
                 ((symbol-function 'mcpkit-register-role-policy)
                  (lambda (role &rest args) (setf (map-elt roles role) args)))
                 ((symbol-function 'mcpkit-unregister-role-policy)
                  (lambda (role) (map-delete roles role)))
                 ((symbol-function 'mcpkit--invalidate-snapshots) #'ignore))
         ,@body))))

(ert-deftest test-asq-req-ephemeral-mcp-scoping-and-cleanup ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (test-asq-req--with-mcpkit
      (dolist (terminal-status '(done error aborted))
        (let (got-cb got-err)
          (let* ((handle (agent-shell-queue-request
                          "Call custom tool"
                          :runtime 'mock-acp
                          :tools (list (list :name "add_one"
                                             :description "Add one"
                                             :args '((:name "n" :type integer))
                                             :function (lambda (n) (1+ n))))
                          :allow-ephemeral-mcp t
                          :callback (lambda (r _i) (setq got-cb r))
                          :on-error (lambda (e _i) (setq got-err e))))
                 (eph (plist-get handle :ephemeral-mcp))
                 (svc (plist-get eph :service))
                 (role (plist-get eph :role))
                 (token (plist-get eph :token)))
            ;; Tool and token-gated role are visible only during turn.
            (should (map-elt services svc))
            (should (map-elt (map-elt services svc) "add_one"))
            (should (equal (plist-get (map-elt roles role) :token) token))
            (should (equal (plist-get (map-elt roles role) :allowed-tools)
                           '("add_one")))
            (should (eq (plist-get mock-spawned-spec :role) role))
            (should (equal (plist-get mock-spawned-spec :mcp-token) token))
            ;; Verify handler executes cleanly.
            (let* ((mtool (map-elt (map-elt services svc) "add_one"))
                   (handler (if (fboundp 'mcpkit-tool-p)
                                (mcpkit-tool-handler mtool)
                              (plist-get mtool :handler)))
                   result)
              (funcall handler '(("n" . 41)) (lambda (v) (setq result v)))
              (should (= result 42)))
            ;; Emit terminal event and verify full cleanup.
            (funcall mock-emit (list :status terminal-status :response "ok"))
            (should-not (map-elt services svc))
            (should-not (map-elt roles role))
            (if (eq terminal-status 'done)
                (should (equal got-cb "ok"))
              (should got-err))))))))

(ert-deftest test-asq-req-ephemeral-mcp-spawn-failure-cleans-up ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (test-asq-req--with-mcpkit
      (cl-letf (((symbol-function 'agent-shell-queue-runtime-call)
                 (lambda (rt slot &rest args)
                   (if (eq slot 'spawn)
                       (error "Spawn exploded")
                     (apply (funcall
                             (intern
                              (format "agent-shell-queue-runtime--slot-%s" slot))
                             rt)
                            args)))))
        (should-error
         (agent-shell-queue-request
          "Fail spawn"
          :runtime 'mock-acp
          :tools (list (list :name "t1" :description "T1"
                             :function (lambda () t)))
          :allow-ephemeral-mcp t))
        (should (= 0 (hash-table-count services)))
        (should (= 0 (hash-table-count roles)))))))

(ert-deftest test-asq-req-ephemeral-mcp-kill-buffer-cleans-up ()
  (test-asq-req--with-mock-runtime 'mock-acp
    (test-asq-req--with-mcpkit
      (let (got-err)
        (agent-shell-queue-request
         "Wait then kill"
         :runtime 'mock-acp
         :tools (list (list :name "t2" :description "T2"
                            :function (lambda () t)))
         :allow-ephemeral-mcp t
         :on-error (lambda (err _info) (setq got-err err)))
        (should (= 1 (hash-table-count services)))
        (kill-buffer mock-buf)
        (should (= 0 (hash-table-count services)))
        (should (= 0 (hash-table-count roles)))
        (should (eq (plist-get got-err :code) :aborted))))))

(provide 'test-agent-shell-queue-request)
;;; test-agent-shell-queue-request.el ends here
