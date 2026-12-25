;;; test-agent-shell-queue-runtime.el --- Runtime abstraction tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'test-helper)
(require 'agent-shell-queue-runtime)

(defmacro test-asq-rt--with-clean-registry (&rest body)
  "Run BODY with an isolated runtime registry."
  (declare (indent 0))
  `(let ((agent-shell-queue-runtime--registry (make-hash-table :test #'eq))
         (agent-shell-queue-default-runtime 'agent-shell))
     ,@body))

(ert-deftest test-asq-runtime-lazy-default-agent-shell ()
  (test-asq-rt--with-clean-registry
    (let ((rt (agent-shell-queue-get-runtime 'agent-shell)))
      (should (agent-shell-queue-runtime-p rt))
      (should (eq (agent-shell-queue-runtime--slot-id rt) 'agent-shell))
      (should (eq (agent-shell-queue-runtime-steer (current-buffer) "hi")
                  'unsupported)))))

(ert-deftest test-asq-runtime-register-custom-backend ()
  (test-asq-rt--with-clean-registry
    (let* ((buf (generate-new-buffer " *mock-gptel*"))
           (steered nil)
           (configured nil)
           (custom
            (agent-shell-queue-runtime-create
             :id 'mock-gptel
             :buffer-p (lambda (b) (eq b buf))
             :list-buffers (lambda () (list buf))
             :session-info (lambda (b)
                             (list :runtime 'mock-gptel
                                   :buffer-name (buffer-name b)
                                   :model "mock-1"))
             :spawn (lambda (_spec) buf)
             :steer (lambda (_b text) (setq steered text) 'steered)
             :usage (lambda (_b)
                      (list :runtime 'mock-gptel
                            :input-tokens 100
                            :output-tokens 40
                            :context-used 140
                            :context-size 1000
                            :context-percent 14.0
                            :cost-usd 0.01))
             :configure (lambda (_b spec)
                          (setq configured spec)
                          (list :ok t :applied spec))
             :kill-session (lambda (b) (when (buffer-live-p b) (kill-buffer b))))))
      (unwind-protect
          (progn
            (agent-shell-queue-register-runtime custom)
            (should (eq (agent-shell-queue-runtime-for-spec '(:runtime mock-gptel))
                        custom))
            (should (eq (agent-shell-queue-runtime-spawn '(:runtime mock-gptel))
                        buf))
            (should (eq (agent-shell-queue-runtime-for-buffer buf) custom))
            (should (agent-shell-queue-runtime-buffer-p buf))
            (should (memq buf (agent-shell-queue-runtime-list-buffers 'mock-gptel)))
            (should (equal (plist-get (agent-shell-queue-runtime-session-info buf) :model)
                           "mock-1"))
            (should (eq (agent-shell-queue-runtime-steer buf "pivot") 'steered))
            (should (equal steered "pivot"))
            (should (= (plist-get (agent-shell-queue-runtime-usage buf) :context-percent)
                       14.0))
            (should (plist-get
                     (agent-shell-queue-runtime-configure buf '(:model-id "mock-2"))
                     :ok))
            (should (equal (plist-get configured :model-id) "mock-2"))
            (agent-shell-queue-runtime-kill-session buf)
            (should-not (buffer-live-p buf)))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest test-asq-runtime-agent-shell-usage-normalization ()
  (test-asq-rt--with-clean-registry
    (let ((buf (generate-new-buffer " *mock-as*")))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (setq-local agent-shell-queue-runtime-id 'agent-shell)
              (setq-local agent-shell--state
                          '((:usage
                             . ((:input-tokens . 500)
                                (:output-tokens . 100)
                                (:thought-tokens . 50)
                                (:cached-read-tokens . 200)
                                (:total-tokens . 650)
                                (:context-used . 750)
                                (:context-size . 1000)
                                (:cost-amount . 0.12)
                                (:cost-currency . "USD"))))))
            (let ((u (agent-shell-queue-runtime-usage buf)))
              (should (eq (plist-get u :runtime) 'agent-shell))
              (should (= (plist-get u :input-tokens) 500))
              (should (= (plist-get u :output-tokens) 100))
              (should (= (plist-get u :thought-tokens) 50))
              (should (= (plist-get u :cached-read-tokens) 200))
              (should (= (plist-get u :context-percent) 75.0))
              (should (= (plist-get u :cost-usd) 0.12))))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(provide 'test-agent-shell-queue-runtime)
;;; test-agent-shell-queue-runtime.el ends here