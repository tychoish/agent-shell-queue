;;; test-agent-shell-queue-plan-close.el --- Tests for zero-LLM plan closeout -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell-queue-plan-close)

(defun test-plan-close--find-button (label)
  "Return button position matching LABEL in current buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward label nil t)
      (button-at (match-beginning 0)))))

(ert-deftest test-plan-close/readiness-and-idempotent-buttons ()
  (with-temp-buffer
    (agent-shell-queue-set-active-plan "20261225T999999")
    (should (equal agent-shell-queue-active-plan-id "20261225T999999"))
    (cl-letf (((symbol-function 'denote-workflow-notes-plan-close-status)
               (lambda (_id)
                 (list :ready nil :file "/tmp/p.org" :open-count 2 :question-count 0))))
      (should-not (agent-shell-queue-plan-close-check-buffer (current-buffer)))
      (should (string-empty-p (buffer-string))))
    (cl-letf (((symbol-function 'denote-workflow-notes-plan-close-status)
               (lambda (_id)
                 (list :ready t :file "/tmp/p.org" :open-count 0 :question-count 1))))
      (should (agent-shell-queue-plan-close-check-buffer (current-buffer)))
      (should (agent-shell-queue-plan-close-check-buffer (current-buffer)))
      (should (test-plan-close--find-button "[Close Plan]"))
      (should (test-plan-close--find-button "[Sweep & Close]"))
      (should (test-plan-close--find-button "[Open Plan]"))
      ;; Idempotent: only one [Close Plan] button rendered
      (goto-char (point-min))
      (let ((count 0))
        (while (search-forward "[Close Plan]" nil t)
          (setq count (1+ count)))
        (should (= count 1))))))

(ert-deftest test-plan-close/button-calls-close-directly ()
  (with-temp-buffer
    (agent-shell-queue-set-active-plan "20261225T999999")
    (let (calls)
      (cl-letf (((symbol-function 'denote-workflow-notes-plan-close-status)
                 (lambda (_id)
                   (list :ready t :file "/tmp/p.org" :open-count 0 :question-count 0)))
                ((symbol-function 'denote-workflow-notes-close)
                 (lambda (note &rest args)
                   (push (cons note args) calls)
                   (list :status "ok"
                         :path "/tmp/p__x.org"
                         :effects [(:effect "execution_status" :status "applied")
                                   (:effect "mark_executed" :status "applied")])))
                ((symbol-function 'agent-shell-queue-plan-close--refresh-visited)
                 (lambda (_old _new) nil)))
        (agent-shell-queue-plan-close-check-buffer (current-buffer))
        (button-activate (test-plan-close--find-button "[Close Plan]"))
        (should (= (length calls) 1))
        (should (equal (caar calls) "/tmp/p.org"))
        (should (eq (plist-get (cdar calls) :confirmed) t))
        (should (eq (plist-get (cdar calls) :resolve-questions) nil))
        (should (eq (plist-get (cdar calls) :close-agenda) t))
        (should (eq (plist-get (cdar calls) :mark-executed) t))
        (should (string-match-p "closed" (buffer-string)))))))

(ert-deftest test-plan-close/sweep-and-error-handling ()
  (with-temp-buffer
    (agent-shell-queue-set-active-plan "20261225T999999")
    (let (calls)
      (cl-letf (((symbol-function 'denote-workflow-notes-plan-close-status)
                 (lambda (_id)
                   (list :ready t :file "/tmp/p.org" :open-count 0 :question-count 1)))
                ((symbol-function 'denote-workflow-notes-close)
                 (lambda (_note &rest args)
                   (push args calls)
                   (if (plist-get args :resolve-questions)
                       (list :status "partial"
                             :path "/tmp/p.org"
                             :effects [(:effect "execution_status" :status "applied")
                                       (:effect "close_agenda" :status "failed" :error "boom")])
                     (error "Answer unresolved questions before closeout"))))
                ((symbol-function 'agent-shell-queue-plan-close--refresh-visited)
                 (lambda (_old _new) nil)))
        (agent-shell-queue-plan-close-check-buffer (current-buffer))
        (button-activate (test-plan-close--find-button "[Close Plan]"))
        (should (string-match-p "blocked" (buffer-string)))
        (should (string-match-p "Answer unresolved questions" (buffer-string)))
        (button-activate (test-plan-close--find-button "[Sweep & Close]"))
        (should (eq (plist-get (car calls) :resolve-questions) t))
        (should (string-match-p "partial" (buffer-string)))
        (should (string-match-p "close_agenda=failed" (buffer-string)))))))

(provide 'test-agent-shell-queue-plan-close)
;;; test-agent-shell-queue-plan-close.el ends here
