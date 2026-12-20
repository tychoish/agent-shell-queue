;;; test-agent-shell-queue-mcp.el --- Tests for agent-shell-queue-mcp -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'agent-shell-queue-core)
(require 'agent-shell-queue-mcp)

(defun asq-mcp-test--call (tool args)
  "Invoke asq TOOL's handler with ARGS and return its result."
  (let ((tool-obj (map-elt (mcpkit-service-tools agent-shell-queue-mcp-service) (format "%s" tool)))
        (outcome nil))
    (funcall (mcpkit-tool-handler tool-obj) args
             (lambda (err res) (setq outcome (cons err res))))
    (when (car outcome) (error "%s" (car outcome)))
    (cdr outcome)))

(defmacro asq-mcp-test--with-stubs (item &rest body)
  "Run BODY with the queue accessors stubbed around a single ITEM in \"buf\"."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
             ((symbol-function 'agent-shell-queue-get-item-by-id)
              (lambda (id) (and (equal id "known") (cons "buf" ,item)))))
     ,@body))

(ert-deftest asq-mcp-tools-registered-test ()
  (dolist (tool '(asq_list_items asq_get_item asq_enqueue asq_propose asq_reenqueue asq_interject
                  asq_cancel asq_defer asq_finish asq_edit asq_unblock asq_move
                  asq_set_background asq_pause asq_resume))
    (should (map-elt (mcpkit-service-tools agent-shell-queue-mcp-service) (format "%s" tool)))))

(ert-deftest asq-mcp-provider-registers-queue-test ()
  "Contribute the queue without registering optional train tools."
  (cl-letf (((symbol-function 'agent-shell-queue-train-mcp-register)
             (lambda () (ert-fail "Train tools must remain opt-in"))))
    (should (equal (agent-shell-queue-mcp-provider) '(asq)))))

(ert-deftest asq-mcp-propose-delegates-without-release-test ()
  (let ((item (agent-shell-queue-item--make :id "proposal" :status 'blocked.review))
        received)
    (cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
              ((symbol-function 'agent-shell-queue-propose)
               (lambda (&rest arguments) (setq received arguments) item))
              ((symbol-function 'agent-shell-queue-release-proposal)
               (lambda (&rest _) (ert-fail "MCP must not release proposals"))))
      (let ((result (asq-mcp-test--call
                     'asq_propose '(:prompt "Task" :buffer "shell" :request_id "key"
                                   :source (:provider "stax" :entry_ids ["entry"])
                                   :background :json-false))))
        (should (equal "blocked.review" (plist-get result :status)))
        (should (equal received '("Task" "shell" "key"
                                 (:provider "stax" :entry_ids ["entry"]) nil)))))
    (should-not (map-elt (mcpkit-service-tools agent-shell-queue-mcp-service)
                        "asq_release"))))

(ert-deftest asq-mcp-list-delegates-selection-test ()
  (let (selection)
    (cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
              ((symbol-function 'agent-shell-queue-list-items)
               (lambda (buffer status) (setq selection (list buffer status)) nil)))
      (should (equal (plist-get (asq-mcp-test--call
                                 'asq_list_items '(:buffer "buf" :status "running"))
                                :count)
                     0))
      (should (equal selection '("buf" running))))))

(ert-deftest asq-mcp-unknown-id-errors-test ()
  (asq-mcp-test--with-stubs nil
    (dolist (tool '(asq_edit asq_unblock asq_move asq_set_background))
      (let ((res (asq-mcp-test--call tool '(:id "nope" :prompt "p" :direction "up" :background t))))
        (should (equal (plist-get res :status) "error"))))))

(ert-deftest asq-mcp-enqueue-delegates-options-test ()
  (with-temp-buffer
    (let ((item (agent-shell-queue-item--make :id "new"))
          called)
      (cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
                ((symbol-function 'agent-shell-queue-add)
                 (lambda (&rest args) (setq called args) item)))
        (asq-mcp-test--call 'asq_enqueue
                            (list :buffer (buffer-name) :prompt "work"
                                  :background :json-false :from_id "old"))
        (should (equal called (list "work" (current-buffer) nil nil nil "old")))
        (asq-mcp-test--call 'asq_enqueue
                            (list :buffer (buffer-name) :prompt "work" :background t))
        (should (equal called (list "work" (current-buffer) t nil nil nil)))))))

(ert-deftest asq-add-preserves-follow-up-lineage-test ()
  (with-temp-buffer
    (let ((old-item (agent-shell-queue-item--make :id "old"))
          (new-item (agent-shell-queue-item--make :id "new" :background t))
          saved)
      (cl-letf (((symbol-function 'agent-shell-queue--ensure-loaded) #'ignore)
                ((symbol-function 'agent-shell-queue--save)
                 (lambda ()
                   (setq saved (list (agent-shell-queue-item-reenqueued-from new-item)
                                     (agent-shell-queue-item-reenqueued-as old-item)))))
                ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore)
                ((symbol-function 'agent-shell-queue--ensure-subscription) #'ignore)
                ((symbol-function 'agent-shell-queue--add-item-to-bucket) #'ignore)
                ((symbol-function 'agent-shell-queue--make-item)
                 (lambda (_prompt background &rest _)
                   (should background)
                   new-item))
                ((symbol-function 'agent-shell-queue--item-by-id)
                 (lambda (_id) (cons (buffer-name) old-item))))
        (should (eq (agent-shell-queue-add "work" (current-buffer) t nil nil "old")
                    new-item))
        (should (equal (agent-shell-queue-item-reenqueued-from new-item) "old"))
        (should (equal (agent-shell-queue-item-reenqueued-as old-item) '("new")))
        (should (equal saved '("old" ("new"))))))))

(ert-deftest asq-mcp-cancel-delegates-policy-test ()
  (let (called)
    (cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
              ((symbol-function 'agent-shell-queue-cancel)
               (lambda (id force)
                 (setq called (list id force))
                 '(:action "aborted" :buffer "buf"))))
      (should (equal (asq-mcp-test--call 'asq_cancel '(:id "known"))
                     '(:status "ok" :id "known" :action "aborted" :buffer "buf")))
      (should (equal called '("known" t))))))

(ert-deftest asq-mcp-finish-does-not-change-rejected-item-test ()
  (dolist (status '(running done))
    (let ((item (agent-shell-queue-item--make :id "known" :status status
                                              :response "original")))
      (asq-mcp-test--with-stubs item
        (cl-letf (((symbol-function 'agent-shell-queue--item-by-id)
                   (lambda (_id) (cons "no-such-buffer" item))))
          (should (equal (plist-get (asq-mcp-test--call
                                     'asq_finish '(:id "known" :response "new"))
                                    :status)
                         "error"))
          (should (equal (agent-shell-queue-item-response item) "original")))))))

(ert-deftest asq-mcp-finish-saves-response-test ()
  (let ((item (agent-shell-queue-item--make :id "known" :status 'active))
        saved-response)
    (asq-mcp-test--with-stubs item
      (cl-letf (((symbol-function 'agent-shell-queue--item-by-id)
                 (lambda (_id) (cons "no-such-buffer" item)))
                ((symbol-function 'agent-shell-queue--mark-item-done)
                 (lambda (_buffer task _outcome)
                   (setf (agent-shell-queue-item-status task) 'done)))
                ((symbol-function 'agent-shell-queue--save)
                 (lambda () (setq saved-response (agent-shell-queue-item-response item))))
                ((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore))
        (should (equal (plist-get (asq-mcp-test--call
                                   'asq_finish '(:id "known" :response "answer"))
                                  :status)
                       "ok"))
        (should (eq (agent-shell-queue-item-status item) 'done))
        (should (equal saved-response "answer"))))))

(ert-deftest asq-mcp-interjection-cleans-up-failed-send-test ()
  (let ((item (agent-shell-queue-item--make :id "known" :status 'running))
        aborted)
    (cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
              ((symbol-function 'agent-shell-queue-interjection-begin)
               (lambda (id force)
                 (should (equal id "known"))
                 (should force)
                 (cons "buf" item)))
              ((symbol-function 'agent-shell-queue-interjection-submit)
               (lambda (&rest _) (error "send failed")))
              ((symbol-function 'agent-shell-queue-interjection-abort)
               (lambda (id) (setq aborted id))))
      (should (equal (plist-get (asq-mcp-test--call
                                 'asq_interject '(:id "known" :prompt "work"))
                                :status)
                     "error"))
      (should (equal aborted "known")))))

(ert-deftest asq-abort-transitions-running-item-test ()
  (let ((item (agent-shell-queue-item--make :id "known" :status 'running))
        resumed paused)
    (cl-letf (((symbol-function 'agent-shell-queue--ensure-loaded) #'ignore)
              ((symbol-function 'agent-shell-queue--item-by-id)
               (lambda (_id) (cons "no-such-buffer" item)))
              ((symbol-function 'agent-shell-queue--insert-resume-task)
               (lambda (buffer task) (setq resumed (cons buffer task))))
              ((symbol-function 'agent-shell-queue--pause-and-save)
               (lambda (buffer) (setq paused buffer))))
      (agent-shell-queue-abort "known")
      (should (eq (agent-shell-queue-item-status item) 'aborted))
      (should (eq (agent-shell-queue-item-outcome item) 'canceled))
      (should (equal resumed (cons "no-such-buffer" item)))
      (should (equal paused "no-such-buffer"))
      (should-error (agent-shell-queue-abort "known") :type 'user-error))))

(ert-deftest asq-abort-confirmation-test ()
  (with-temp-buffer
    (let ((item (agent-shell-queue-item--make :id "known" :status 'running))
          (buf-name (buffer-name)) interrupted)
      (cl-letf (((symbol-function 'agent-shell-queue--ensure-loaded) #'ignore)
                ((symbol-function 'agent-shell-queue--item-by-id)
                 (lambda (_id) (cons buf-name item)))
                ((symbol-function 'agent-shell-interrupt-confirmed-p) (lambda () nil))
                ((symbol-function 'agent-shell-interrupt)
                 (lambda (&optional force) (setq interrupted force)))
                ((symbol-function 'agent-shell-queue--insert-resume-task) #'ignore)
                ((symbol-function 'agent-shell-queue--pause-and-save) #'ignore))
        (should-error (agent-shell-queue-abort "known") :type 'user-error)
        (should (eq (agent-shell-queue-item-status item) 'running))
        (should-not interrupted)
        (agent-shell-queue-abort "known" t)
        (should interrupted)
        (should (eq (agent-shell-queue-item-status item) 'aborted))))))

(ert-deftest asq-mcp-move-dispatch-test ()
  (let (moved)
    (asq-mcp-test--with-stubs nil
      (cl-letf (((symbol-function 'agent-shell-queue-move-up) (lambda (id) (push (list 'up id) moved)))
                ((symbol-function 'agent-shell-queue-move-down) (lambda (id) (push (list 'down id) moved))))
        (asq-mcp-test--call 'asq_move '(:id "known" :direction "down"))
        (should (equal moved '((down "known"))))
        (should (equal (plist-get (asq-mcp-test--call 'asq_move '(:id "known" :direction "sideways"))
                                  :status)
                       "error"))))))

(ert-deftest asq-mcp-pause-resume-scope-test ()
  (let (calls)
    (cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
              ((symbol-function 'agent-shell-queue-pause) (lambda () (push 'pause calls)))
              ((symbol-function 'agent-shell-queue-resume) (lambda () (push 'resume calls)))
              ((symbol-function 'agent-shell-queue-session-pause) (lambda (_) (push 'spause calls)))
              ((symbol-function 'agent-shell-queue-session-resume) (lambda (_) (push 'sresume calls))))
      (should (equal (plist-get (asq-mcp-test--call 'asq_pause nil) :scope) "global"))
      (should (equal (plist-get (asq-mcp-test--call 'asq_resume nil) :scope) "global"))
      (with-temp-buffer
        (rename-buffer "asq-mcp-test-buf" t)
        (let ((name (buffer-name)))
          (should (equal (plist-get (asq-mcp-test--call 'asq_pause `(:buffer ,name)) :scope) "session"))
          (should (equal (plist-get (asq-mcp-test--call 'asq_resume `(:buffer ,name)) :scope) "session"))))
      (should (equal (plist-get (asq-mcp-test--call 'asq_pause '(:buffer "no-such-buffer")) :status)
                     "error"))
      (should (equal (nreverse calls) '(pause resume spause sresume))))))

(ert-deftest asq-mcp-propose-supports-deps-and-shell-spec-test ()
  (let ((item (agent-shell-queue-item--make :id "p-spec" :status 'blocked.review))
        received)
    (cl-letf (((symbol-function 'agent-shell-queue-mcp--ensure-queue) #'ignore)
              ((symbol-function 'agent-shell-queue-propose)
               (lambda (&rest arguments) (setq received arguments) item))
              ((symbol-function 'agent-shell-queue-get-item-by-id)
               (lambda (_id) (cons "dir:/tmp/repo/" item))))
      (let ((res (asq-mcp-test--call
                  'asq_propose
                  '(:prompt "Build" :request_id "req-spec"
                    :dependencies ((:id "q-up" :on ":success"))
                    :shell_spec (:strategy "new" :dir "/tmp/repo")))))
        (should (equal "blocked.review" (plist-get res :status)))
        (should (equal "dir:/tmp/repo/" (plist-get res :buffer)))
        (should (equal (nth 5 received) '((:id "q-up" :on ":success"))))
        (should (equal (nth 6 received) '(:strategy "new" :dir "/tmp/repo")))))))

(provide 'test-agent-shell-queue-mcp)
;;; test-agent-shell-queue-mcp.el ends here
