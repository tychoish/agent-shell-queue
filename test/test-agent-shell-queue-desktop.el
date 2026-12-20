;;; test-agent-shell-queue-desktop.el --- ERT tests for agent-shell-queue-desktop -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests desktop session metadata extraction, desktop save/restore handlers,
;; plan/task/queue-item linkage restoration, and SQLite sessions table CRUD.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'desktop)
(require 'seq)
(require 'agent-shell-queue)
(require 'agent-shell-queue-db)
(require 'agent-shell-queue-desktop)

;;; Helpers

(defmacro agent-shell-queue-desktop-test/with-env (&rest body)
  "Run BODY with isolated queue, desktop, and temporary directory state."
  (declare (indent 0))
  `(let* ((tmp-dir (file-name-as-directory (make-temp-file "asq-desktop-dir-" t)))
          (db-path (make-temp-file "asq-desktop-db-" nil ".db"))
          (state-file (make-temp-file "asq-desktop-state-" nil ".el"))
          (agent-shell-queue-db-file db-path)
          (agent-shell-queue-db--connection nil)
          (agent-shell-queue-db--saved-save-function nil)
          (agent-shell-queue-db--saved-load-function nil)
          (agent-shell-queue-db--saved-state-file-function nil)
          (agent-shell-queue--items nil)
          (agent-shell-queue--store
           (agent-shell-queue--make-store :items nil :format 'plist :file state-file))
          (agent-shell-queue--loaded t)
          (agent-shell-queue--subscriptions nil)
          (agent-shell-queue--stale-item-ids nil)
          (agent-shell-queue-save-function nil)
          (agent-shell-queue-load-function nil)
          (agent-shell-queue-state-file-function (lambda () state-file))
          (agent-shell-mode-hook nil)
          (agent-shell-queue-desktop-resume-hook nil)
          (desktop-buffer-mode-handlers
           (copy-sequence desktop-buffer-mode-handlers))
          (created-buffers nil))
     (cl-letf (((symbol-function 'agent-shell-queue--refresh-buffer) #'ignore)
               ((symbol-function 'alert) #'ignore))
       (unwind-protect
           (progn ,@body)
         (seq-do (lambda (buf)
                   (when (buffer-live-p buf)
                     (kill-buffer buf)))
                 created-buffers)
         (agent-shell-queue-db--close)
         (when (file-exists-p db-path)
           (delete-file db-path))
         (when (file-exists-p state-file)
           (delete-file state-file))
         (when (file-directory-p tmp-dir)
           (delete-directory tmp-dir t))))))

(defun agent-shell-queue-desktop-test/make-shell-buffer
    (name &optional cwd state plan-id task-id queue-item-id)
  "Create a buffer mimicking `agent-shell-mode' with NAME, CWD, and STATE."
  (let ((buf (generate-new-buffer name)))
    (with-current-buffer buf
      (setq major-mode 'agent-shell-mode)
      (when cwd
        (setq default-directory (file-name-as-directory cwd)))
      (setq-local agent-shell--state
                  (or state
                      (list (cons :agent-config '((:identifier . claude-code)))
                            (cons :session '((:id . "sess-123")))
                            (cons :supports-session-load t)
                            (cons :supports-session-resume nil)
                            (cons :request-count 1)
                            (cons :resume-session-id nil)
                            (cons :base-buffer-name name)
                            (cons :event-subscriptions nil))))
      (setq agent-shell-queue-desktop--plan-id plan-id)
      (setq agent-shell-queue-desktop--task-id task-id)
      (setq agent-shell-queue-desktop--queue-item-id queue-item-id))
    buf))

;;; Metadata extraction & desktop-save-buffer

(ert-deftest agent-shell-queue-desktop/extract-metadata-basic ()
  "Metadata extraction returns all expected plist keys for a restorable shell."
  (agent-shell-queue-desktop-test/with-env
    (let ((buf (agent-shell-queue-desktop-test/make-shell-buffer
                "*Claude Code @ proj*" tmp-dir nil "plan-1" "task-2" "q-3")))
      (push buf created-buffers)
      (let* ((agent-shell-buffer-name-format 'fixed)
             (meta (agent-shell-queue-desktop-extract-metadata buf)))
        (should (eq 'claude-code (plist-get meta :identifier)))
        (should (equal "sess-123" (plist-get meta :session-id)))
        (should (equal (file-name-as-directory tmp-dir) (plist-get meta :cwd)))
        (should (equal "*Claude Code @ proj*" (plist-get meta :buffer-name)))
        (should (eq t (plist-get meta :fixed-name)))
        (should (equal "plan-1" (plist-get meta :plan-id)))
        (should (equal "task-2" (plist-get meta :task-id)))
        (should (equal "q-3" (plist-get meta :queue-item-id)))))))

(ert-deftest agent-shell-queue-desktop/extract-metadata-resume-session-id-fallback ()
  "Metadata extraction uses :resume-session-id when :session :id is nil."
  (agent-shell-queue-desktop-test/with-env
    (let ((buf (agent-shell-queue-desktop-test/make-shell-buffer
                "*Resuming*" tmp-dir
                (list (cons :agent-config '((:identifier . opencode)))
                      (cons :session nil)
                      (cons :supports-session-resume t)
                      (cons :request-count 0)
                      (cons :resume-session-id "resume-xyz")))))
      (push buf created-buffers)
      (let ((meta (agent-shell-queue-desktop-extract-metadata buf)))
        (should (eq 'opencode (plist-get meta :identifier)))
        (should (equal "resume-xyz" (plist-get meta :session-id)))))))

(ert-deftest agent-shell-queue-desktop/extract-metadata-uses-base-buffer-name-for-fn-format ()
  "Generated buffer names record :base-buffer-name when format is a function."
  (agent-shell-queue-desktop-test/with-env
    (let ((buf (agent-shell-queue-desktop-test/make-shell-buffer
                "*Claude Code @ proj: Some Title*" tmp-dir
                (list (cons :agent-config '((:identifier . claude-code)))
                      (cons :session '((:id . "sess-99")))
                      (cons :supports-session-load t)
                      (cons :request-count 2)
                      (cons :base-buffer-name "*Claude Code @ proj*")))))
      (push buf created-buffers)
      (let* ((agent-shell-buffer-name-format (lambda (_a _p) "ignored"))
             (meta (agent-shell-queue-desktop-extract-metadata buf)))
        (should (equal "*Claude Code @ proj*" (plist-get meta :buffer-name)))
        (should-not (plist-get meta :fixed-name))))))

(ert-deftest agent-shell-queue-desktop/extract-metadata-nil-when-unrestorable ()
  "Metadata extraction returns nil when mode, ids, or restore support are missing."
  (agent-shell-queue-desktop-test/with-env
    (with-temp-buffer
      (should-not (agent-shell-queue-desktop-extract-metadata (current-buffer))))
    (let ((no-id (agent-shell-queue-desktop-test/make-shell-buffer
                  "*no-id*" tmp-dir
                  (list (cons :agent-config nil)
                        (cons :session '((:id . "s1")))
                        (cons :supports-session-load t)
                        (cons :request-count 1))))
          (no-session (agent-shell-queue-desktop-test/make-shell-buffer
                       "*no-session*" tmp-dir
                       (list (cons :agent-config '((:identifier . claude-code)))
                             (cons :session nil)
                             (cons :supports-session-load t)
                             (cons :request-count 1))))
          (no-caps (agent-shell-queue-desktop-test/make-shell-buffer
                    "*no-caps*" tmp-dir
                    (list (cons :agent-config '((:identifier . claude-code)))
                          (cons :session '((:id . "s1")))
                          (cons :supports-session-load nil)
                          (cons :supports-session-resume nil)
                          (cons :request-count 1))))
          (unprompted (agent-shell-queue-desktop-test/make-shell-buffer
                       "*unprompted*" tmp-dir
                       (list (cons :agent-config '((:identifier . claude-code)))
                             (cons :session '((:id . "s1")))
                             (cons :supports-session-load t)
                             (cons :request-count 0)
                             (cons :resume-session-id nil)))))
      (setq created-buffers (append (list no-id no-session no-caps unprompted) created-buffers))
      (should-not (agent-shell-queue-desktop-extract-metadata no-id))
      (should-not (agent-shell-queue-desktop-extract-metadata no-session))
      (should-not (agent-shell-queue-desktop-extract-metadata no-caps))
      (should-not (agent-shell-queue-desktop-extract-metadata unprompted)))))

(ert-deftest agent-shell-queue-desktop/save-buffer-returns-pure-readable-plist ()
  "desktop-save-buffer callback returns a pure Lisp plist readable via `read'."
  (agent-shell-queue-desktop-test/with-env
    (let ((buf (agent-shell-queue-desktop-test/make-shell-buffer
                "*Readable*" tmp-dir nil "plan-r" "task-r" "item-r")))
      (push buf created-buffers)
      (with-current-buffer buf
        (let* ((saved (agent-shell-queue-desktop-save-buffer tmp-dir))
               (printed (let ((print-length nil)
                              (print-level nil))
                          (prin1-to-string saved)))
               (reparsed (car (read-from-string printed))))
          (should (listp saved))
          (should (equal saved reparsed))
          (should (equal "sess-123" (plist-get reparsed :session-id))))))))

;;; Restore handler

(ert-deftest agent-shell-queue-desktop/restore-buffer-round-trip ()
  "desktop-restore-buffer invokes `agent-shell--start' and restores buffer metadata."
  (agent-shell-queue-desktop-test/with-env
    (let ((captured-args nil)
          (fake-config (list (cons :identifier 'claude-code)
                             (cons :buffer-name "Claude Code"))))
      (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
                 (lambda () (list fake-config)))
                ((symbol-function 'agent-shell--start)
                 (lambda (&rest args)
                   (setq captured-args args)
                   (let ((b (agent-shell-queue-desktop-test/make-shell-buffer
                             (or (plist-get args :buffer-name) "*Restored*")
                             (plist-get args :cwd))))
                     (push b created-buffers)
                     b))))
        (let* ((misc (list :identifier 'claude-code
                           :session-id "sess-abc"
                           :cwd tmp-dir
                           :buffer-name "*Claude Code @ proj*"
                           :fixed-name t
                           :plan-id nil
                           :task-id nil
                           :queue-item-id nil))
               (restored (agent-shell-queue-desktop-restore-buffer
                          nil "*Claude Code @ proj*" misc)))
          (should (buffer-live-p restored))
          (should (equal fake-config (plist-get captured-args :config)))
          (should (equal "sess-abc" (plist-get captured-args :session-id)))
          (should (equal tmp-dir (plist-get captured-args :cwd)))
          (should (equal "*Claude Code @ proj*" (plist-get captured-args :buffer-name)))
          (should (eq t (plist-get captured-args :fixed-buffer-name)))
          (should (eq t (plist-get captured-args :new-session)))
          (should (eq t (plist-get captured-args :no-focus)))
          (should (assoc "*Claude Code @ proj*" agent-shell-queue--subscriptions))
          (with-current-buffer restored
            (should (eq #'agent-shell-queue-desktop-save-buffer desktop-save-buffer))
            (should-not agent-shell-queue-desktop--resumable)))))))

(ert-deftest agent-shell-queue-desktop/restore-buffer-missing-cwd ()
  "Missing working directory logs a warning and returns nil without starting."
  (agent-shell-queue-desktop-test/with-env
    (let ((started nil)
          (missing-dir (expand-file-name "does-not-exist-subdir/" tmp-dir)))
      (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
                 (lambda () (list (list (cons :identifier 'claude-code)))))
                ((symbol-function 'agent-shell--start)
                 (lambda (&rest _args) (setq started t) nil))
                ((symbol-function 'display-warning) #'ignore))
        (should-not (agent-shell-queue-desktop-restore-buffer
                     nil "*Missing CWD*"
                     (list :identifier 'claude-code
                           :session-id "sess-1"
                           :cwd missing-dir
                           :buffer-name "*Missing CWD*")))
        (should-not started)))))

(ert-deftest agent-shell-queue-desktop/restore-buffer-missing-config ()
  "Missing agent config logs a warning and returns nil without starting."
  (agent-shell-queue-desktop-test/with-env
    (let ((started nil))
      (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
                 (lambda () (list (list (cons :identifier 'other-agent)))))
                ((symbol-function 'agent-shell--start)
                 (lambda (&rest _args) (setq started t) nil))
                ((symbol-function 'display-warning) #'ignore))
        (should-not (agent-shell-queue-desktop-restore-buffer
                     nil "*Missing Config*"
                     (list :identifier 'claude-code
                           :session-id "sess-1"
                           :cwd tmp-dir
                           :buffer-name "*Missing Config*")))
        (should-not started)))))

(ert-deftest agent-shell-queue-desktop/restore-buffer-plan-linkage-and-resumable ()
  "Restoring a buffer with in-flight queue items normalizes status and fires resume hook."
  (agent-shell-queue-desktop-test/with-env
    (let* ((running-item (agent-shell-queue-item--make
                          :id "q-run"
                          :args "continue plan"
                          :status 'running
                          :kind 'prompt
                          :dispatched 1234.0))
           (active-item (agent-shell-queue-item--make
                         :id "q-next"
                         :args "next step"
                         :status 'active
                         :kind 'prompt))
           (hook-calls nil))
      (setf (agent-shell-queue-store-items agent-shell-queue--store)
            (list (list "*Plan Shell*" running-item active-item)))
      (add-hook 'agent-shell-queue-desktop-resume-hook
                (lambda (buf meta)
                  (push (list buf meta) hook-calls)))
      (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
                 (lambda () (list (list (cons :identifier 'claude-code)))))
                ((symbol-function 'agent-shell--start)
                 (lambda (&rest args)
                   (let ((b (agent-shell-queue-desktop-test/make-shell-buffer
                             (plist-get args :buffer-name)
                             (plist-get args :cwd))))
                     (push b created-buffers)
                     b))))
        (let ((restored (agent-shell-queue-desktop-restore-buffer
                         nil "*Plan Shell*"
                         (list :identifier 'claude-code
                               :session-id "sess-plan"
                               :cwd tmp-dir
                               :buffer-name "*Plan Shell*"
                               :plan-id "plan-42"
                               :task-id "task-7"
                               :queue-item-id "q-run"))))
          (should (buffer-live-p restored))
          (with-current-buffer restored
            (should (equal "plan-42" agent-shell-queue-desktop--plan-id))
            (should (equal "task-7" agent-shell-queue-desktop--task-id))
            (should (equal "q-run" agent-shell-queue-desktop--queue-item-id))
            (should (eq t agent-shell-queue-desktop--resumable)))
          (should (eq 'active (agent-shell-queue-item-status running-item)))
          (should-not (agent-shell-queue-item-dispatched running-item))
          (should (= 1 (length hook-calls)))
          (should (eq restored (caar hook-calls))))))))

(ert-deftest agent-shell-queue-desktop/restore-queue-linkage-done-item-not-resumable ()
  "A completed queue item without other in-flight items does not mark resumable."
  (agent-shell-queue-desktop-test/with-env
    (let* ((done-item (agent-shell-queue-item--make
                       :id "q-done"
                       :args "finished"
                       :status 'done
                       :kind 'prompt))
           (buf (agent-shell-queue-desktop-test/make-shell-buffer "*Done Shell*" tmp-dir)))
      (push buf created-buffers)
      (setf (agent-shell-queue-store-items agent-shell-queue--store)
            (list (list "*Done Shell*" done-item)))
      (agent-shell-queue-desktop--restore-queue-linkage
       buf "*Done Shell*" "plan-1" "task-1" "q-done" nil)
      (with-current-buffer buf
        (should-not agent-shell-queue-desktop--resumable))
      (should (assoc "*Done Shell*" agent-shell-queue--subscriptions)))))

;;; Enable / disable

(ert-deftest agent-shell-queue-desktop/enable-and-disable ()
  "enable and disable manage hooks, desktop handlers, and buffer-local save fn."
  (agent-shell-queue-desktop-test/with-env
    (let ((buf (agent-shell-queue-desktop-test/make-shell-buffer "*Live Shell*" tmp-dir)))
      (push buf created-buffers)
      (setq desktop-buffer-mode-handlers
            (seq-remove (lambda (entry) (eq (car entry) 'agent-shell-mode))
                        desktop-buffer-mode-handlers))
      (agent-shell-queue-desktop-enable)
      (should (memq #'agent-shell-queue-desktop--setup-buffer agent-shell-mode-hook))
      (should (eq #'agent-shell-queue-desktop-restore-buffer
                  (alist-get 'agent-shell-mode desktop-buffer-mode-handlers)))
      (with-current-buffer buf
        (should (eq #'agent-shell-queue-desktop-save-buffer desktop-save-buffer)))
      (agent-shell-queue-desktop-disable)
      (should-not (memq #'agent-shell-queue-desktop--setup-buffer agent-shell-mode-hook))
      (should-not (alist-get 'agent-shell-mode desktop-buffer-mode-handlers))
      (with-current-buffer buf
        (should-not desktop-save-buffer)))))

;;; SQLite sessions table & integration

(ert-deftest agent-shell-queue-desktop/db-sessions-roundtrip ()
  "SQLite sessions table supports init, save, load, upsert, and delete."
  (skip-unless (fboundp 'sqlite-open))
  (agent-shell-queue-desktop-test/with-env
    (let ((conn (agent-shell-queue-db--ensure-connection)))
      (agent-shell-queue-db--init-schema conn)
      (should (sqlite-select conn
                             "SELECT name FROM sqlite_master WHERE type='table' AND name='sessions'")))
    (agent-shell-queue-db-save-session
     (list :buffer-name "*Shell A*"
           :session-id "sess-a"
           :identifier 'claude-code
           :cwd tmp-dir
           :plan-id "plan-a"
           :task-id "task-a"
           :queue-item-id "item-a"
           :updated-at 100.0))
    (agent-shell-queue-db-save-session
     :buffer-name "*Shell B*"
     :session-id "sess-b"
     :agent-id 'opencode
     :cwd tmp-dir
     :updated-at 200.0)
    (let ((all (agent-shell-queue-db-load-sessions))
          (only-a (agent-shell-queue-db-load-sessions "*Shell A*")))
      (should (= 2 (length all)))
      (should (equal "*Shell B*" (plist-get (nth 0 all) :buffer-name)))
      (should (= 1 (length only-a)))
      (should (equal "sess-a" (plist-get (car only-a) :session-id)))
      (should (eq 'claude-code (plist-get (car only-a) :agent-id)))
      (should (equal "plan-a" (plist-get (car only-a) :plan-id)))
      (should (equal "task-a" (plist-get (car only-a) :task-id)))
      (should (equal "item-a" (plist-get (car only-a) :queue-item-id))))
    (agent-shell-queue-db-save-session
     (list :buffer-name "*Shell A*"
           :session-id "sess-a2"
           :identifier 'claude-code
           :cwd tmp-dir
           :plan-id "plan-a2"))
    (let ((updated (car (agent-shell-queue-db-load-sessions "*Shell A*"))))
      (should (equal "sess-a2" (plist-get updated :session-id)))
      (should (equal "plan-a2" (plist-get updated :plan-id))))
    (agent-shell-queue-db-delete-session "*Shell A*")
    (should-not (agent-shell-queue-db-load-sessions "*Shell A*"))
    (should (= 1 (length (agent-shell-queue-db-load-sessions))))))

(ert-deftest agent-shell-queue-desktop/save-and-restore-with-db-active ()
  "Saving and restoring with SQLite active persists and recovers linkage from DB."
  (skip-unless (fboundp 'sqlite-open))
  (agent-shell-queue-desktop-test/with-env
    (agent-shell-queue-db-enable db-path)
    (let ((buf (agent-shell-queue-desktop-test/make-shell-buffer
                "*DB Shell*" tmp-dir nil "plan-db" "task-db" "q-db")))
      (push buf created-buffers)
      (with-current-buffer buf
        (should (agent-shell-queue-desktop-save-buffer tmp-dir))))
    (let ((rows (agent-shell-queue-db-load-sessions "*DB Shell*")))
      (should (= 1 (length rows)))
      (should (equal "sess-123" (plist-get (car rows) :session-id)))
      (should (equal "plan-db" (plist-get (car rows) :plan-id))))
    (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
               (lambda () (list (list (cons :identifier 'claude-code)))))
              ((symbol-function 'agent-shell--start)
               (lambda (&rest args)
                 (let ((b (agent-shell-queue-desktop-test/make-shell-buffer
                           "*DB Shell Restored*" (plist-get args :cwd))))
                   (push b created-buffers)
                   b))))
      (let ((restored (agent-shell-queue-desktop-restore-buffer nil "*DB Shell*" nil)))
        (should (buffer-live-p restored))
        (with-current-buffer restored
          (should (equal "plan-db" agent-shell-queue-desktop--plan-id))
          (should (equal "task-db" agent-shell-queue-desktop--task-id))
          (should (equal "q-db" agent-shell-queue-desktop--queue-item-id))
          (should (eq t agent-shell-queue-desktop--resumable)))))))

(ert-deftest agent-shell-queue-desktop/full-desktop-save-read-roundtrip ()
  "Full `desktop-save' and `desktop-read' cycle restores an `agent-shell' buffer."
  (agent-shell-queue-desktop-test/with-env
    (agent-shell-queue-desktop-enable)
    (let* ((desktop-dirname tmp-dir)
           (desktop-path (list tmp-dir))
           (desktop-save t)
           (desktop-load-locked-desktop t)
           (desktop-restore-eager t)
           (desktop-restore-frames nil)
           (orig (agent-shell-queue-desktop-test/make-shell-buffer
                  "*Desktop Roundtrip*" tmp-dir nil "plan-dt" "task-dt" "q-dt")))
      (push orig created-buffers)
      (with-current-buffer orig
        (agent-shell-queue-desktop--setup-buffer))
      (desktop-save tmp-dir)
      (desktop-release-lock tmp-dir)
      (kill-buffer orig)
      (should-not (get-buffer "*Desktop Roundtrip*"))
      (cl-letf (((symbol-function 'agent-shell--resolved-agent-configs)
                 (lambda () (list (list (cons :identifier 'claude-code)))))
                ((symbol-function 'agent-shell--start)
                 (lambda (&rest args)
                   (let ((b (agent-shell-queue-desktop-test/make-shell-buffer
                             (or (plist-get args :buffer-name) "*Desktop Roundtrip*")
                             (plist-get args :cwd))))
                     (push b created-buffers)
                     b))))
        (setq desktop-dirname nil)
        (let ((noninteractive nil))
          (desktop-read tmp-dir))
        (desktop-release-lock tmp-dir)
        (let ((restored (get-buffer "*Desktop Roundtrip*")))
          (should (buffer-live-p restored))
          (with-current-buffer restored
            (should (equal "plan-dt" agent-shell-queue-desktop--plan-id))
            (should (equal "task-dt" agent-shell-queue-desktop--task-id))
            (should (equal "q-dt" agent-shell-queue-desktop--queue-item-id))))))))

(provide 'test-agent-shell-queue-desktop)
;;; test-agent-shell-queue-desktop.el ends here
