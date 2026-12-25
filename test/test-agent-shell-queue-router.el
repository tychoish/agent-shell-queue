;;; test-agent-shell-queue-router.el --- Model router tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'agent-shell-quota)
(require 'agent-shell-queue-router)

(ert-deftest test-asq-quota-programmatic-status-api ()
  (let ((agent-shell-quota--cache (make-hash-table :test #'equal))
        (agent-shell-quota-critical-threshold 85)
        (agent-shell-quota-exhausted-threshold 98))
    (setf (map-elt agent-shell-quota--cache "claude")
          (make-agent-shell-quota-entry
           :provider "claude" :status 'ok :fetched-at 1000.0
           :windows (list (make-agent-shell-quota-window
                           :label "Session" :used-percent 99.0 :resets-at 2000.0))))
    (setf (map-elt agent-shell-quota--cache "codex")
          (make-agent-shell-quota-entry
           :provider "codex" :status 'ok :fetched-at 1000.0
           :windows (list (make-agent-shell-quota-window
                           :label "Session" :used-percent 88.0 :resets-at 1800.0))))
    (let ((cs (agent-shell-quota-provider-status "claude" :now 1010.0 :max-age 60.0)))
      (should (plist-get cs :exhausted-p))
      (should (= (plist-get cs :remaining-percent) 1.0))
      (should-not (agent-shell-quota-provider-available-p "claude")))
    (should-not (agent-shell-quota-provider-available-p "codex"))
    (should (agent-shell-quota-provider-available-p "codex" :allow-throttled t))
    (should (agent-shell-quota-provider-available-p "unknown"))))

(ert-deftest test-asq-router-tier-fallback-and-blocked ()
  (let ((agent-shell-queue-runtime--registry (make-hash-table :test #'eq)))
    ;; Primary claude exhausted; falls back to codex within deep tier
    (let ((sel (agent-shell-queue-router-select
                :tier 'deep
                :quota-fn (lambda (prov &rest _)
                            (not (equal prov "claude"))))))
      (should (plist-get sel :ok))
      (should (equal (plist-get sel :provider) "codex"))
      (should (eq (plist-get sel :selected-tier) 'deep))
      (should-not (plist-get sel :fallback-p)))
    ;; Cross-tier fallback when deep-only provider exhausted
    (let ((agent-shell-queue-router-tiers
           '((deep (:runtime agent-shell :provider "claude" :model-id "opus"
                    :thought-level "high"))
             (balanced (:runtime agent-shell :provider "codex" :model-id "gpt-5"
                        :thought-level "medium")))))
      (let ((sel (agent-shell-queue-router-select
                  :tier 'deep
                  :quota-fn (lambda (prov &rest _) (equal prov "codex")))))
        (should (plist-get sel :ok))
        (should (eq (plist-get sel :selected-tier) 'balanced))
        (should (plist-get sel :fallback-p))))
    ;; All exhausted returns blocked
    (let ((sel (agent-shell-queue-router-select
                :tier 'deep
                :quota-fn (lambda (&rest _) nil))))
      (should-not (plist-get sel :ok))
      (should (eq (plist-get sel :status) 'blocked))
      (should (equal (plist-get sel :reason) "quota-exhausted"))
      (should (plist-get sel :checked)))))

(ert-deftest test-asq-router-apply-config-and-reused-session ()
  (let* ((orig '((:identifier . claude-code)))
         (sel '(:model-id "sonnet" :thought-level "high"))
         (derived (agent-shell-queue-router-apply-to-config orig sel))
         (configured nil)
         (buf (generate-new-buffer " *router-rt*"))
         (agent-shell-queue-runtime--registry (make-hash-table :test #'eq)))
    (unwind-protect
        (progn
          (should-not (map-elt orig :default-model-id))
          (should (equal (funcall (map-elt derived :default-model-id)) "sonnet"))
          (should (equal (cdr (assoc "thought_level"
                                     (funcall (map-elt derived :default-config-options))))
                         "high"))
          (agent-shell-queue-register-runtime
           (agent-shell-queue-runtime-create
            :id 'mock-rt
            :buffer-p (lambda (b) (eq b buf))
            :configure (lambda (_b spec)
                         (setq configured spec)
                         (list :ok t :applied spec))))
          (should (plist-get (agent-shell-queue-router-apply-to-session buf sel)
                             :ok))
          (should (equal (plist-get configured :model-id) "sonnet"))
          (should (equal (plist-get configured :thought-level) "high")))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(provide 'test-agent-shell-queue-router)
;;; test-agent-shell-queue-router.el ends here