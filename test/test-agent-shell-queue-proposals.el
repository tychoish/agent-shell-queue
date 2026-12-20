;;; test-agent-shell-queue-proposals.el --- Proposal tests -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'agent-shell-queue)
(require 'agent-shell-queue-org)
(require 'agent-shell-queue-db)

(defmacro asq-proposal-test-with-store (&rest body)
  "Run BODY with an isolated persistent store and fake shell."
  (declare (indent 0))
  `(let* ((directory (make-temp-file "asq-proposal-" t))
          (agent-shell-queue--store
           (agent-shell-queue--make-store :items nil :format 'plist))
          (agent-shell-queue--queue (agent-shell-queue-queue--make))
          (agent-shell-queue--loaded t)
          (agent-shell-queue-serialization-format 'plist)
          (agent-shell-queue-state-file-function
           (lambda () (expand-file-name "queue.el" directory)))
          (agent-shell-queue-save-function nil)
          (agent-shell-queue-load-function nil)
          (agent-shell-queue-safe-save nil)
          (shell (generate-new-buffer " *asq-proposal-shell*")))
     (with-current-buffer shell
       (setq major-mode 'agent-shell-mode default-directory directory))
     (cl-letf (((symbol-function 'agent-shell-queue--ensure-subscription) #'ignore)
               ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore))
       (unwind-protect (progn ,@body)
         (when (buffer-live-p shell) (kill-buffer shell))
         (delete-directory directory t)))))

(ert-deftest asq-proposal/persistence-and-idempotence ()
  (asq-proposal-test-with-store
    (let* ((item (agent-shell-queue-propose
                  "Review work" (buffer-name shell) "request-one"
                  '(:provider "stax" :entry_ids ["entry-one"])))
           (identity (agent-shell-queue-item-id item)))
      (should (eq 'blocked.review (agent-shell-queue-item-status item)))
      (dolist (format '(plist json org))
        (let* ((serialized (agent-shell-queue--serialize-items
                            format (agent-shell-queue-store-items agent-shell-queue--store)))
               (restored (cadar (agent-shell-queue--deserialize-items format serialized))))
          (should (equal (agent-shell-queue-item-proposal item)
                         (agent-shell-queue-item-proposal restored)))
          (should (eq 'blocked.review (agent-shell-queue-item-status restored)))))
      (agent-shell-queue-edit identity "Human revision")
      (should (eq item (agent-shell-queue-propose
                       "Review work" (buffer-name shell) "request-one"
                       '(:provider "stax" :entry_ids ["entry-one"]))))
      (should (equal "Human revision" (agent-shell-queue-item-args item)))
      (should-error (agent-shell-queue-propose
                     "Other work" (buffer-name shell) "request-one") :type 'user-error)
      (agent-shell-queue-remove identity)
      (agent-shell-queue-edit identity "Edited tombstone")
      (agent-shell-queue-set-background-task identity t)
      (should (eq 'done (agent-shell-queue-item-status item)))
      (setf (agent-shell-queue-store-items agent-shell-queue--store) nil)
      (agent-shell-queue--load)
      (let ((restored (agent-shell-queue-propose
                       "Review work" (buffer-name shell) "request-one"
                       '(:provider "stax" :entry_ids ["entry-one"]))))
        (should (equal identity (agent-shell-queue-item-id restored)))
        (should (eq 'rejected (agent-shell-queue-item-outcome restored)))))))

(ert-deftest asq-proposal/dispatch-guards ()
  (asq-proposal-test-with-store
    (let* ((item (agent-shell-queue-propose "Task" (buffer-name shell) "guard"))
           (identity (agent-shell-queue-item-id item)))
      (dolist (command '(agent-shell-queue-send-item agent-shell-queue--send-now
                         agent-shell-queue-defer agent-shell-queue-unblock
                         agent-shell-queue-reenqueue agent-shell-queue-release-proposal))
        (should-error (funcall command identity) :type 'user-error))
      (should-error (agent-shell-queue--assert-proposal-copyable item) :type 'user-error)
      (setf (agent-shell-queue-item-status item) 'interjecting)
      (should-error (agent-shell-queue-send-item identity) :type 'user-error)
      (setf (agent-shell-queue-item-status item) 'aborted)
      (agent-shell-queue--insert-resume-task (buffer-name shell) item)
      (should (= 1 (length (cdar (agent-shell-queue-store-items agent-shell-queue--store))))))))

(ert-deftest asq-proposal/release-and-invalidation ()
  (asq-proposal-test-with-store
    (let* ((item (agent-shell-queue-propose "Task" (buffer-name shell) "release"))
           (identity (agent-shell-queue-item-id item)))
      (cl-letf (((symbol-function 'called-interactively-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (agent-shell-queue-release-proposal identity)
        (should (eq 'active (agent-shell-queue-item-status item)))
        (agent-shell-queue--assert-proposal-released item)
        (agent-shell-queue-edit identity "Revised")
        (should (eq 'blocked.review (agent-shell-queue-item-status item)))
        (agent-shell-queue-release-proposal identity)
        (with-current-buffer shell (setq default-directory "/tmp/"))
        (should-error (agent-shell-queue--assert-proposal-released item) :type 'user-error)
        (should (eq 'blocked.review (agent-shell-queue-item-status item)))))))

(ert-deftest asq-proposal/raw-edit-cannot-strip-review ()
  (asq-proposal-test-with-store
    (let* ((item (agent-shell-queue-propose "Task" (buffer-name shell) "raw"))
           (identity (agent-shell-queue-item-id item))
           (snapshot (make-hash-table :test #'equal))
           (raw (make-hash-table :test #'equal)))
      (puthash identity item snapshot)
      (puthash "id" identity raw)
      (puthash "args" "Task" raw)
      (puthash "status" "active" raw)
      (should (cdr (agent-shell-queue--parse-yaml-item raw snapshot))))))

(ert-deftest asq-proposal/cancellation-during-review ()
  (asq-proposal-test-with-store
    (let* ((item (agent-shell-queue-propose "Task" (buffer-name shell) "race"))
           (identity (agent-shell-queue-item-id item)))
      (cl-letf (((symbol-function 'called-interactively-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (agent-shell-queue-remove identity) t)))
        (should-error (agent-shell-queue-release-proposal identity) :type 'user-error)
        (should (eq 'done (agent-shell-queue-item-status item)))
        (should (eq 'rejected (agent-shell-queue-item-outcome item)))))))

(ert-deftest asq-proposal/recreated-shell-requires-review ()
  (asq-proposal-test-with-store
    (let* ((name (buffer-name shell))
           (item (agent-shell-queue-propose "Task" name "replacement")))
      (cl-letf (((symbol-function 'called-interactively-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (agent-shell-queue-release-proposal (agent-shell-queue-item-id item)))
      (kill-buffer shell)
      (setq shell (generate-new-buffer name))
      (with-current-buffer shell
        (setq major-mode 'agent-shell-mode default-directory directory))
      (should-error (agent-shell-queue--assert-proposal-released item) :type 'user-error)
      (should (eq 'blocked.review (agent-shell-queue-item-status item))))))

(ert-deftest asq-proposal/review-change-and-interrupted-dispatch ()
  (asq-proposal-test-with-store
    (let* ((item (agent-shell-queue-propose "Task" (buffer-name shell) "recovery"))
           (identity (agent-shell-queue-item-id item)))
      (cl-letf (((symbol-function 'called-interactively-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (agent-shell-queue-edit identity "Changed") t)))
        (should-error (agent-shell-queue-release-proposal identity) :type 'user-error)
        (should (eq 'blocked.review (agent-shell-queue-item-status item))))
      (cl-letf (((symbol-function 'called-interactively-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (agent-shell-queue-release-proposal identity))
      (setf (agent-shell-queue-item-status item) 'running)
      (agent-shell-queue--normalize-running-item item)
      (should (eq 'blocked.review (agent-shell-queue-item-status item)))
      (should-not (plist-get (agent-shell-queue-proposal-data item) :approved_hash)))))

(ert-deftest asq-proposal/interactive-send-reviews-first ()
  (asq-proposal-test-with-store
    (let* ((item (agent-shell-queue-propose "Task" (buffer-name shell) "ui"))
           (identity (agent-shell-queue-item-id item))
           reviewed)
      (with-temp-buffer
        (setq major-mode 'agent-shell-queue-mode)
        (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () identity))
                  ((symbol-function 'call-interactively)
                   (lambda (command &rest _)
                     (should (eq command 'agent-shell-queue-release-proposal))
                     (setq reviewed t)))
                  ((symbol-function 'agent-shell-queue--send-now)
                   (lambda (received) (should reviewed) (should (equal identity received))))
                  ((symbol-function 'agent-shell-queue-buffer-refresh) #'ignore))
          (agent-shell-queue-buffer-send))))))

(ert-deftest asq-proposal/archive-does-not-replay ()
  (asq-proposal-test-with-store
    (let* ((archive (expand-file-name "archive.jsonl" directory))
           (agent-shell-queue-archive-enabled t)
           (agent-shell-queue-archive-file-function (lambda () archive))
           (item (agent-shell-queue-propose "Task" (buffer-name shell) "archive")))
      (agent-shell-queue--write-archive (buffer-name shell) item)
      (should-error (agent-shell-queue-load-archive archive) :type 'user-error)
      (should (= 1 (length (cdar (agent-shell-queue-store-items agent-shell-queue--store)))))
      (should (eq 'blocked.review (agent-shell-queue-item-status item))))))

(ert-deftest asq-proposal/sqlite-roundtrip ()
  (skip-unless (sqlite-available-p))
  (asq-proposal-test-with-store
    (let* ((agent-shell-queue-db-file (expand-file-name "queue.db" directory))
           (agent-shell-queue-db--connection nil)
           (item (agent-shell-queue-propose "Task" (buffer-name shell) "sqlite")))
      (unwind-protect
          (progn
            (let ((agent-shell-queue--items
                   (agent-shell-queue-store-items agent-shell-queue--store)))
              (agent-shell-queue-db--save))
            (setf (agent-shell-queue-store-items agent-shell-queue--store) nil)
            (agent-shell-queue-db--load)
            (let ((restored (cadar (agent-shell-queue-store-items agent-shell-queue--store))))
              (should (equal (agent-shell-queue-item-proposal item)
                             (agent-shell-queue-item-proposal restored)))
              (should (equal directory (agent-shell-queue-item-directory restored)))))
        (agent-shell-queue-db--close)))))

(ert-deftest asq-proposal/dependency-events-never-promote-held-proposal ()
  "Dependency completion never promotes a blocked.review proposal; rejection notifies dependents."
  (asq-proposal-test-with-store
    (let* ((upstream (agent-shell-queue-enqueue-with-spec :args "build" :buffer (buffer-name shell)))
           (prop (agent-shell-queue-propose "Deploy" (buffer-name shell) "held-dep"))
           (downstream (agent-shell-queue-enqueue-with-spec
                        :args "after-reject" :buffer (buffer-name shell)
                        :dependencies `((:id ,(agent-shell-queue-item-id prop) :on :failure)))))
      ;; Force dependencies onto proposal to test guard
      (setf (agent-shell-queue-item-dependencies prop)
            `((:id ,(agent-shell-queue-item-id upstream) :on :success)))
      (agent-shell-queue--complete-item upstream (buffer-name shell))
      ;; Proposal must remain blocked.review
      (should (eq 'blocked.review (agent-shell-queue-item-status prop)))
      ;; Rejecting proposal notifies downstream :failure dependent
      (agent-shell-queue-remove (agent-shell-queue-item-id prop))
      (should (eq 'active (agent-shell-queue-item-status downstream))))))

(ert-deftest asq-proposal/dependencies-and-shell-spec-fingerprint ()
  "Proposals support dependencies and new-shell shell-spec with hash verification."
  (asq-proposal-test-with-store
    (let* ((upstream (agent-shell-queue-enqueue-with-spec :args "up" :buffer (buffer-name shell)))
           (up-id (agent-shell-queue-item-id upstream))
           (prop (agent-shell-queue-propose
                  "Run in fresh shell" nil "spec-prop-1"
                  '(:provider "stax" :entry_ids ["e1"]) t
                  `((:id ,up-id :on :success))
                  `(:strategy new :dir ,directory :providers ("anthropic") :display :background)))
           (prop-id (agent-shell-queue-item-id prop))
           confirmed-prompt)
      (should (eq 'blocked.review (agent-shell-queue-item-status prop)))
      (should (agent-shell-queue--dir-bucket-p
               (car (agent-shell-queue--item-by-id prop-id))))
      (cl-letf (((symbol-function 'called-interactively-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (setq confirmed-prompt prompt) t)))
        (agent-shell-queue-release-proposal prop-id)
        (should (string-search "Dependencies:" confirmed-prompt))
        (should (string-search "Shell spec:" confirmed-prompt))
        ;; Releases into blocked.dep since upstream hasn't completed yet
        (should (eq 'blocked.dep (agent-shell-queue-item-status prop)))
        ;; Tampering with shell-spec invalidates approved_hash on assert
        (setf (agent-shell-queue-item-shell-spec prop)
              `(:strategy new :dir ,directory :providers ("openai")))
        (should-error (agent-shell-queue--assert-proposal-released prop) :type 'user-error)
        (should (eq 'blocked.review (agent-shell-queue-item-status prop)))))))

(provide 'test-agent-shell-queue-proposals)
;;; test-agent-shell-queue-proposals.el ends here
