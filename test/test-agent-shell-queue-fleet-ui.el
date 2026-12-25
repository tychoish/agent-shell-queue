;;; test-agent-shell-queue-fleet-ui.el --- Fleet dashboard UI tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'agent-shell-queue-fleet-ui)

(ert-deftest test-asq-fleet-ui-renders-mixed-instances-and-runtimes ()
  (let* ((snap
          '(:sessions
            ((:session-id "fd-1" :role front-desk :runtime agent-shell
              :instance-id "gui" :target-id "gui" :model-id "sonnet"
              :provider "claude" :status active :directory "/repo"
              :usage (:total-tokens 1200 :context-percent 30.0 :cost-usd 0.05))
             (:session-id "leaf-1" :parent-session-id "fd-1" :role leaf
              :runtime gptel-agent :instance-id "w1" :target-id "sp-1"
              :train-id "tr-1" :task-id "t1" :attempt-id "att-1"
              :model-id "gpt-5" :provider "codex" :status running
              :directory "/repo/.wt/sp-1"
              :usage (:total-tokens 400 :context-percent 12.0 :cost-usd 0.01)))
            :leases ((:resource "/repo/.wt/sp-1" :attempt-id "att-1"))))
         (agent-shell-queue-fleet-ui-snapshot-function (lambda () snap))
         (buf (agent-shell-queue-fleet-overview)))
    (unwind-protect
        (with-current-buffer buf
          (let ((text (buffer-string)))
            (should (string-match-p "front-desk" text))
            (should (string-match-p "|- leaf" text))
            (should (string-match-p "gptel-agent" text))
            (should (string-match-p "sp-1" text))
            (should (string-match-p "tr-1/t1" text))
            (should (string-match-p "held" text))
            (should (string-match-p "1200t 30% \\$0.05" text))
            ;; Verify dashux filtering hook sees runtime attribute
            (should (equal (agent-shell-queue-fleet-ui--value
                            (cadr (plist-get snap :sessions)) 'runtime)
                           "gptel-agent"))
            ;; Verify "/" and "v" are left free for dashux-mode
            (should-not (lookup-key agent-shell-queue-fleet-mode-map "/"))
            (should-not (lookup-key agent-shell-queue-fleet-mode-map "v"))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest test-asq-fleet-ui-transient-keys-unique ()
  (let* ((keys (transient-test/collect-keys 'agent-shell-queue-fleet-ui-menu))
         (dups (transient-test/duplicate-keys keys))
         (conflicts (transient-test/key-prefix-conflicts keys)))
    (should (> (length keys) 0))
    (should-not dups)
    (should-not conflicts)))

(provide 'test-agent-shell-queue-fleet-ui)
;;; test-agent-shell-queue-fleet-ui.el ends here