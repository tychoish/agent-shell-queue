;;; test-agent-shell-queue-train-ui.el --- Tests for train views & controls -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for `agent-shell-queue-train-ui': focused buffers bound to stable
;; train IDs, buffer-rename survival, dry-run reconciliation preview, status
;; export, and transient key uniqueness audit across all groups.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'agent-shell-queue-train-ui)

(ert-deftest test-asq-train-ui-focused-buffer-survives-rename ()
  (let ((agent-shell-queue-train--store (make-hash-table :test #'equal)))
    (agent-shell-queue-train-create
     :id "tr-ui-1" :resource "/repo/ui"
     :limits '(:max-turns 4 :max-retries 2 :max-duration 3600)
     :tasks '((:id "t1" :depends-on nil :objective "Run check")))
    (let ((buf (agent-shell-queue-train-inspect "tr-ui-1")))
      (unwind-protect
          (with-current-buffer buf
            (rename-buffer "*renamed-train-buf*" t)
            ;; Activate still targets stable train ID even after buffer rename
            (agent-shell-queue-train-ui-activate)
            (should (eq (plist-get (agent-shell-queue-train-status "tr-ui-1") :state) 'active))
            ;; Dry-run preview reports would-claim without mutating state
            (let ((prev (agent-shell-queue-train-reconcile-preview 1010)))
              (should (plist-get prev :dry-run))
              (should (= (length (plist-get prev :would-claim)) 1)))
            ;; Export status returns plain data
            (let ((exp (agent-shell-queue-train-export-status "tr-ui-1")))
              (should (equal (plist-get exp :id) "tr-ui-1"))
              (should (eq (plist-get exp :state) 'active))))
        (when (buffer-live-p buf) (kill-buffer buf))
        (when-let* ((b2 (get-buffer "*asq-train: tr-ui-1*")))
          (kill-buffer b2))))))

(ert-deftest test-asq-train-ui-transient-keys-unique ()
  (let* ((keys (transient-test/collect-keys 'agent-shell-queue-train-menu))
         (dups (transient-test/duplicate-keys keys))
         (conflicts (transient-test/key-prefix-conflicts keys)))
    (should (> (length keys) 0))
    (should-not dups)
    (should-not conflicts)))

(provide 'test-agent-shell-queue-train-ui)
;;; test-agent-shell-queue-train-ui.el ends here
