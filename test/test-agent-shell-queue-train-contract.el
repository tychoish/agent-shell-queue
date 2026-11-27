;;; test-agent-shell-queue-train-contract.el --- Tests for train contracts -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT tests for `agent-shell-queue-train-contract' schemas, authorization,
;; limits, artifacts, DAG cycles, JSON round-tripping, and legacy compatibility.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'agent-shell-queue-train-contract)

(ert-deftest test-asq-train-contract-schema-version ()
  (should (plist-get (agent-shell-queue-train-validate-schema-version 1) :ok))
  (should-not (plist-get (agent-shell-queue-train-validate-schema-version 0) :ok))
  (should-not (plist-get (agent-shell-queue-train-validate-schema-version 99) :ok))
  (should-not (plist-get (agent-shell-queue-train-validate-schema-version "1") :ok)))

(ert-deftest test-asq-train-contract-limits ()
  (let ((valid '(:max-turns 6 :max-retries 4 :max-duration 7200
                 :max-repairs 3 :max-observations 240)))
    (should (plist-get (agent-shell-queue-train-validate-limits valid) :ok)))
  ;; Missing required key
  (should-not (plist-get (agent-shell-queue-train-validate-limits
                          '(:max-turns 6 :max-retries 4))
                         :ok))
  ;; Zero or negative rejected
  (should-not (plist-get (agent-shell-queue-train-validate-limits
                          '(:max-turns 0 :max-retries 4 :max-duration 60))
                         :ok))
  ;; Unknown key rejected
  (should-not (plist-get (agent-shell-queue-train-validate-limits
                          '(:max-turns 6 :max-retries 4 :max-duration 60 :unlimited t))
                         :ok)))

(ert-deftest test-asq-train-contract-authorization-deny-by-default ()
  ;; nil auth denies everything
  (should-not (agent-shell-queue-train-authorized-p nil 'dispatch "/repo/a" 1000))
  (let ((grant '(:grant-id "g-1"
                 :allowed-effects (dispatch observe)
                 :allowed-resources ("/repo/a")
                 :expires-at 2000)))
    (should (plist-get (agent-shell-queue-train-validate-authorization grant) :ok))
    (should (agent-shell-queue-train-authorized-p grant 'dispatch "/repo/a" 1500))
    ;; Unlisted effect denied
    (should-not (agent-shell-queue-train-authorized-p
                 grant 'apply-authorized-operation "/repo/a" 1500))
    ;; Unlisted resource denied
    (should-not (agent-shell-queue-train-authorized-p grant 'dispatch "/repo/b" 1500))
    ;; Expired denied
    (should-not (agent-shell-queue-train-authorized-p grant 'dispatch "/repo/a" 2500))
    ;; Narrowing succeeds when subset
    (let ((narrow '(:grant-id "g-2"
                    :allowed-effects (observe)
                    :allowed-resources ("/repo/a")
                    :expires-at 1800)))
      (should (equal narrow (agent-shell-queue-train-narrow-authorization grant narrow))))
    ;; Expanding effect fails
    (should-error
     (agent-shell-queue-train-narrow-authorization
      grant '(:grant-id "g-bad" :allowed-effects (publish-artifact)
              :allowed-resources ("/repo/a") :expires-at 1800))
     :type 'user-error)
    ;; Expanding expiry fails
    (should-error
     (agent-shell-queue-train-narrow-authorization
      grant '(:grant-id "g-bad2" :allowed-effects (observe)
              :allowed-resources ("/repo/a") :expires-at 3000))
     :type 'user-error)))

(ert-deftest test-asq-train-contract-evidence-ranking ()
  (should (agent-shell-queue-train-evidence-stronger-p
           'structured-submission 'provider-protocol))
  (should (agent-shell-queue-train-evidence-stronger-p
           'provider-protocol 'validated-artifact))
  (should (agent-shell-queue-train-evidence-stronger-p
           'validated-artifact 'transcript-extraction))
  (should-not (agent-shell-queue-train-evidence-stronger-p
               'transcript-extraction 'structured-submission)))

(ert-deftest test-asq-train-contract-event-and-result ()
  (let ((ev '(:schema-version 1 :event-id "ev-1" :source "github"
              :type ci-status :train-id "tr-1" :generation 1
              :observed-at 1000 :received-at 1001 :payload (:ok t))))
    (should (plist-get (agent-shell-queue-train-validate-event ev) :ok)))
  (should-not (plist-get (agent-shell-queue-train-validate-event
                          '(:schema-version 1 :source "github"))
                         :ok))
  (let ((res '(:train-id "tr-1" :task-id "t-1" :attempt-id "a-1"
               :execution-token "tok-1" :generation 0 :outcome succeeded
               :idempotency-key "idem-1"
               :artifacts ((:schema-version 1 :type patch-set :digest "sha256:abc"
                            :locator "/tmp/work/out.patch")))))
    (should (plist-get (agent-shell-queue-train-validate-result res '("/tmp/work")) :ok))
    ;; Outside allowed root rejected
    (should-not (plist-get (agent-shell-queue-train-validate-result res '("/tmp/other")) :ok))))

(ert-deftest test-asq-train-contract-artifact-traversal ()
  (let ((bad '(:schema-version 1 :type final-result :digest "sha256:1"
               :locator "/tmp/work/../etc/passwd")))
    (should-not (plist-get (agent-shell-queue-train-validate-artifact bad '("/tmp/work")) :ok))))

(ert-deftest test-asq-train-contract-dag-and-graph-patch ()
  (let ((base '(("t1" . nil) ("t2" . ("t1")))))
    (should-not (agent-shell-queue-train-dag-cycle-p base))
    ;; Valid patch
    (let ((ok-patch '(:base-revision 1
                      :added-tasks ((:id "t3" :depends-on ("t2")))
                      :dependencies nil)))
      (should (plist-get (agent-shell-queue-train-validate-graph-patch ok-patch base) :ok)))
    ;; Cyclic patch
    (let ((cyc-patch '(:base-revision 1
                       :added-tasks ((:id "t3" :depends-on ("t2")))
                       :dependencies (("t1" . "t3")))))
      (should-not (plist-get (agent-shell-queue-train-validate-graph-patch cyc-patch base) :ok)))
    ;; Duplicate ID rejected
    (let ((dup-patch '(:base-revision 1
                       :added-tasks ((:id "t1" :depends-on nil)))))
      (should-not (plist-get (agent-shell-queue-train-validate-graph-patch dup-patch base) :ok)))))

(ert-deftest test-asq-train-contract-json-roundtrip ()
  (let* ((record '(:schema-version 1
                   :id "train-42"
                   :revision 3
                   :state staged
                   :limits (:max-turns 6 :max-retries 4 :max-duration 3600)
                   :tasks ((:id "t1" :state pending))))
         (json-str (agent-shell-queue-train-to-json-string record))
         (parsed (agent-shell-queue-train-from-json-string json-str)))
    (should (equal (plist-get parsed :id) "train-42"))
    (should (= (plist-get parsed :revision) 3))
    (should (equal (plist-get parsed :state) "staged"))
    (should (= (plist-get (plist-get parsed :limits) :max-turns) 6))))

(provide 'test-agent-shell-queue-train-contract)
;;; test-agent-shell-queue-train-contract.el ends here
