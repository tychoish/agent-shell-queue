;;; agent-shell-queue-router.el --- Quota-aware model tier router -*- lexical-binding: t; -*-

;;; Commentary:
;; Maps semantic model tiers (`fast', `balanced', `deep', `local-verify')
;; and explicit overrides to concrete runtime, provider, model ID, and
;; reasoning effort candidates using live cached `agent-shell-quota' signals.
;; Applies selections at spawn time or to active sessions through the
;; backend-agnostic `agent-shell-queue-runtime-configure' API.
;;
;; Load-time pure: starts no timers, subprocesses, or network calls.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-queue-runtime)

(declare-function agent-shell-quota-provider-status
                  "agent-shell-quota" (provider &rest args))
(declare-function agent-shell-quota-provider-available-p
                  "agent-shell-quota" (provider &rest args))

;;; Customization

(defcustom agent-shell-queue-router-tiers
  '((fast
     (:runtime agent-shell :provider "antigravity" :agent-id antigravity
      :model-id "flash" :thought-level "low")
     (:runtime agent-shell :provider "codex" :agent-id codex
      :model-id "gpt-5-mini" :thought-level "low")
     (:runtime agent-shell :provider "claude" :agent-id claude-code
      :model-id "haiku" :thought-level "low"))
    (balanced
     (:runtime agent-shell :provider "claude" :agent-id claude-code
      :model-id "sonnet" :thought-level "medium")
     (:runtime agent-shell :provider "codex" :agent-id codex
      :model-id "gpt-5" :thought-level "medium")
     (:runtime agent-shell :provider "antigravity" :agent-id antigravity
      :model-id "pro" :thought-level "medium"))
    (deep
     (:runtime agent-shell :provider "claude" :agent-id claude-code
      :model-id "opus" :thought-level "high")
     (:runtime agent-shell :provider "codex" :agent-id codex
      :model-id "gpt-5" :thought-level "high")
     (:runtime agent-shell :provider "antigravity" :agent-id antigravity
      :model-id "pro" :thought-level "high"))
    (local-verify
     (:runtime agent-shell :provider "antigravity" :agent-id antigravity
      :model-id "flash-lite" :thought-level "low")
     (:runtime gptel-agent :provider "codex" :backend "codex"
      :model-id "gpt-5-mini" :preset gptel-agent)))
  "Alist mapping semantic tier symbols to ordered candidate plists."
  :type '(alist :key-type symbol :value-type (repeat plist))
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-router-tier-fallbacks
  '((deep . (balanced))
    (balanced . (fast))
    (fast . (balanced)))
  "Alist mapping tier symbols to ordered fallback tier symbols."
  :type '(alist :key-type symbol :value-type (repeat symbol))
  :group 'agent-shell-queue)

;;; Selection Helpers

(defun agent-shell-queue-router--sym (val)
  "Normalize symbol or string VAL to a symbol, or nil."
  (cond
   ((symbolp val) val)
   ((and (stringp val) (not (string-empty-p val))) (intern val))))

(defun agent-shell-queue-router--candidate-eligible-p
    (candidate allow-throttled quota-fn health-fn)
  "Return non-nil when CANDIDATE passes quota and health checks.
Returns cons (ELIGIBLE-P . REASON)."
  (let* ((prov (plist-get candidate :provider))
         (rt-id (or (plist-get candidate :runtime)
                    agent-shell-queue-default-runtime
                    'agent-shell))
         (healthy (if (functionp health-fn)
                      (funcall health-fn candidate)
                    t))
         (quota-ok (cond
                    ((null prov) t)
                    ((functionp quota-fn)
                     (funcall quota-fn prov :allow-throttled allow-throttled))
                    ((fboundp 'agent-shell-quota-provider-available-p)
                     (agent-shell-quota-provider-available-p
                      prov :allow-throttled allow-throttled))
                    (t t))))
    (cond
     ((not healthy) (cons nil "provider-unhealthy"))
     ((not quota-ok) (cons nil "quota-exhausted"))
     ((and (eq rt-id 'gptel-agent)
           (null (agent-shell-queue-get-runtime 'gptel-agent)))
      (cons nil "runtime-unavailable"))
     (t (cons t "ok")))))

(defun agent-shell-queue-router--candidates-for-tier (tier)
  "Return ordered list of (ORIGIN-TIER . CANDIDATE) pairs including fallbacks."
  (let ((tiers (cons tier (cdr (assq tier agent-shell-queue-router-tier-fallbacks)))))
    (seq-mapcat (lambda (t-sym)
                  (seq-map (lambda (cand) (cons t-sym cand))
                           (cdr (assq t-sym agent-shell-queue-router-tiers))))
                tiers)))

(defun agent-shell-queue-router--selection-plist
    (orig-tier eff-tier cand fallback-p)
  "Build normalized selection result plist from CAND."
  (list :ok t
        :status 'selected
        :tier orig-tier
        :selected-tier eff-tier
        :fallback-p fallback-p
        :runtime (or (plist-get cand :runtime)
                     agent-shell-queue-default-runtime
                     'agent-shell)
        :provider (plist-get cand :provider)
        :agent-id (plist-get cand :agent-id)
        :model-id (plist-get cand :model-id)
        :thought-level (plist-get cand :thought-level)
        :backend (plist-get cand :backend)
        :preset (plist-get cand :preset)))

;;; Public API

(cl-defun agent-shell-queue-router-select
    (&key (tier 'balanced) provider model-id thought-level runtime
          allow-throttled force quota-fn health-fn)
  "Select an eligible model/runtime candidate for TIER honoring live quota.
Explicit PROVIDER, MODEL-ID, THOUGHT-LEVEL, or RUNTIME override defaults.
Returns (:ok t :runtime ... :provider ... :model-id ... :thought-level ...)
or (:ok nil :status blocked :reason ... :tier ... :checked LIST)."
  (let* ((tier-sym (or (agent-shell-queue-router--sym tier) 'balanced))
         (rt-override (agent-shell-queue-router--sym runtime))
         (explicit-p (or provider model-id))
         (candidates (if explicit-p
                         (list (cons tier-sym
                                     (list :runtime (or rt-override
                                                        agent-shell-queue-default-runtime)
                                           :provider (if (symbolp provider)
                                                         (symbol-name provider)
                                                       provider)
                                           :model-id model-id
                                           :thought-level thought-level)))
                       (agent-shell-queue-router--candidates-for-tier tier-sym)))
         (checked nil)
         (chosen nil))
    (seq-find
     (lambda (pair)
       (let* ((eff-tier (car pair))
              (raw-cand (cdr pair))
              (cand (if rt-override
                        (plist-put (copy-sequence raw-cand) :runtime rt-override)
                      raw-cand))
              (cand (if thought-level
                        (plist-put (copy-sequence cand)
                                   :thought-level thought-level)
                      cand))
              (check (if force
                         (cons t "forced")
                       (agent-shell-queue-router--candidate-eligible-p
                        cand allow-throttled quota-fn health-fn))))
         (push (list :tier eff-tier
                     :provider (plist-get cand :provider)
                     :model-id (plist-get cand :model-id)
                     :ok (car check)
                     :reason (cdr check))
               checked)
         (when (car check)
           (setq chosen
                 (agent-shell-queue-router--selection-plist
                  tier-sym eff-tier cand
                  (not (eq eff-tier tier-sym))))
           t)))
     candidates)
    (or chosen
        (list :ok nil
              :status 'blocked
              :reason "quota-exhausted"
              :tier tier-sym
              :checked (nreverse checked)))))

(defun agent-shell-queue-router-apply-to-config (config selection)
  "Return derived agent CONFIG alist with model and effort from SELECTION."
  (let* ((derived (copy-alist config))
         (model-id (plist-get selection :model-id))
         (thought-level (plist-get selection :thought-level)))
    (when model-id
      (setf (map-elt derived :default-model-id) (lambda () model-id)))
    (when thought-level
      (let ((orig-opts (map-elt derived :default-config-options)))
        (setf (map-elt derived :default-config-options)
              (lambda ()
                (let ((base (when (functionp orig-opts) (funcall orig-opts))))
                  (cons (cons "thought_level" thought-level)
                        (assoc-delete-all "thought_level" (copy-alist base))))))))
    derived))

(cl-defun agent-shell-queue-router-apply-to-session
    (buf selection &key on-success on-failure)
  "Apply router SELECTION to live session BUF via the runtime API."
  (agent-shell-queue-runtime-configure
   buf (list :model-id (plist-get selection :model-id)
             :thought-level (plist-get selection :thought-level)
             :on-success on-success
             :on-failure on-failure)))

(provide 'agent-shell-queue-router)
;;; agent-shell-queue-router.el ends here