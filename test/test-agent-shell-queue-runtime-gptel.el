;;; test-agent-shell-queue-runtime-gptel.el --- Tests for gptel-agent runtime -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'cl-lib)
(require 'ert)
(require 'test-helper)
(require 'agent-shell-queue-runtime)
(require 'agent-shell-queue-runtime-gptel)
(require 'agent-shell-queue-router)
(require 'agent-shell-queue-fleet)
(require 'agent-shell-queue-fleet-ui)

(when (locate-library "gptel")
  (require 'gptel))
(when (locate-library "gptel-openai")
  (require 'gptel-openai))

(defmacro test-asq-gptel--with-env (&rest body)
  "Run BODY with isolated runtime registry and fleet state."
  (declare (indent 0))
  `(let ((agent-shell-queue-runtime--registry (make-hash-table :test #'eq))
         (agent-shell-queue-default-runtime 'agent-shell)
         (agent-shell-queue-fleet--sessions (make-hash-table :test #'equal))
         (agent-shell-queue-dispatcher--resource-leases
          (make-hash-table :test #'equal))
         (agent-shell-queue-runtime-gptel--presets-loaded nil)
         (gptel--request-alist nil)
         (display-buffer-alist nil))
     ,@body))

(defun test-asq-gptel--make-tool (name &optional fn)
  "Construct a mock `gptel-tool' named NAME with optional FN."
  (gptel--make-tool-internal
   :name name
   :description (format "mock %s" name)
   :function (or fn (lambda (&rest _) "ok"))
   :args nil
   :async nil
   :category "gptel-agent"))

(defun test-asq-gptel--make-mock-backend ()
  "Create a minimal `gptel' backend plist/struct with model cost metadata."
  (gptel-make-openai "MockOpenAI"
    :key "test-key"
    :models '((gpt-5-mini
               :context-window 200
               :input-cost 1.0
               :output-cost 4.0))))

;;; Headless spawn and preset cache

(ert-deftest test-asq-gptel/headless-spawn-and-preset-cache ()
  "Headless spawn sets locals, suppresses header-line, and caches presets."
  (skip-unless (featurep 'gptel))
  (test-asq-gptel--with-env
    (let* ((dir (make-temp-file "asq-gptel-" t))
           (update-calls 0)
           (backend (test-asq-gptel--make-mock-backend))
           (displayed nil)
           (buf1 nil)
           (buf2 nil))
      (cl-letf (((symbol-function 'gptel-agent-update)
                 (lambda () (cl-incf update-calls)))
                ((symbol-function 'gptel-get-preset)
                 (lambda (name)
                   (when (eq name 'test-preset)
                     '(:system "preset-sys" :confirm-tool-calls t))))
                ((symbol-function 'pop-to-buffer)
                 (lambda (&rest _) (setq displayed t)))
                ((symbol-function 'display-buffer)
                 (lambda (&rest _) (setq displayed t))))
        (unwind-protect
            (progn
              (agent-shell-queue-runtime-gptel-register)
              (setq buf1
                    (agent-shell-queue-runtime-spawn
                     (list :runtime 'gptel-agent
                           :dir dir
                           :item-id "sess-1"
                           :headless t
                           :preset 'test-preset
                           :backend backend
                           :model-id "gpt-5-mini")))
              (setq buf2
                    (agent-shell-queue-runtime-spawn
                     (list :runtime 'gptel-agent
                           :dir dir
                           :item-id "sess-2"
                           :headless t
                           :preset 'test-preset
                           :backend backend
                           :model-id "gpt-5-mini")))
              (should-not displayed)
              (should (buffer-live-p buf1))
              (should (buffer-live-p buf2))
              (should (= update-calls 1))
              (agent-shell-queue-runtime-gptel-invalidate-presets)
              (agent-shell-queue-runtime-gptel-ensure-presets)
              (should (= update-calls 2))
              (with-current-buffer buf1
                (should (eq agent-shell-queue-runtime-id 'gptel-agent))
                (should (null gptel-confirm-tool-calls))
                (should (null header-line-format))
                (should (equal gptel-system-prompt "preset-sys"))
                (should (equal default-directory (file-name-as-directory dir))))
              (should (eq (agent-shell-queue-runtime-for-buffer buf1)
                          (agent-shell-queue-get-runtime 'gptel-agent))))
          (when (buffer-live-p buf1) (kill-buffer buf1))
          (when (buffer-live-p buf2) (kill-buffer buf2))
          (delete-directory dir t))))))

;;; FSM turns, steering, response span extraction, fork, clear/compact

(ert-deftest test-asq-gptel/extract-response-excludes-ignore-and-tools ()
  "extract-response returns only text spans with gptel property `response'."
  (with-temp-buffer
    (insert (propertize "prompt text" 'gptel nil))
    (let ((start (point)))
      (insert (propertize "ignored reasoning" 'gptel 'ignore))
      (insert (propertize "tool payload" 'gptel '(tool . "tc_1")))
      (insert (propertize "Final answer." 'gptel 'response))
      (insert (propertize " user follow-up" 'gptel nil))
      (should (equal (agent-shell-queue-runtime-gptel--extract-response
                      (current-buffer) start)
                     "Final answer.")))))

(ert-deftest test-asq-gptel/fsm-turn-bridge-and-steering ()
  "Submit uses `gptel-send--transitions' (TPRE/TSTR), steers, and emits done."
  (skip-unless (featurep 'gptel))
  (test-asq-gptel--with-env
    (let* ((backend (test-asq-gptel--make-mock-backend))
           (dir (make-temp-file "asq-fsm-" t))
           (buf (agent-shell-queue-runtime-gptel--spawn
                 (list :dir dir :item-id "fsm-1" :headless t
                       :backend backend :model-id "gpt-5-mini")))
           (events nil)
           (captured-fsm nil))
      (cl-letf (((symbol-function 'gptel-curl-get-response)
                 (lambda (info &optional _cb)
                   (setq captured-fsm (plist-get info :fsm))
                   nil))
                ((symbol-function 'gptel-agent-update) #'ignore))
        (unwind-protect
            (progn
              (agent-shell-queue-runtime-gptel--subscribe
               buf 'turn-complete (lambda (ev) (push ev events)))
              (let ((start (agent-shell-queue-runtime-gptel--submit
                            buf "Hello agent" '(:stream nil))))
                (should (integerp start))
                (with-current-buffer buf
                  (should gptel--fsm-last)
                  (let ((tbl (gptel-fsm-table gptel--fsm-last)))
                    ;; Verify TPRE and TSTR exist in FSM transition table.
                    (should (assq 'TPRE tbl))
                    (should (assq 'TSTR tbl)))
                  ;; Native mid-tool-loop steering sets :steering-message.
                  (should (eq (agent-shell-queue-runtime-gptel--steer
                               buf "focus on tests")
                              'steered))
                  (should (equal (plist-get (gptel-fsm-info gptel--fsm-last)
                                            :steering-message)
                                 "focus on tests"))
                  ;; Simulate response span and DONE transition.
                  (goto-char (point-max))
                  (let* ((info (gptel-fsm-info gptel--fsm-last))
                         (pos (set-marker (make-marker) (point)))
                         (end nil))
                    (insert (propertize "Done!" 'gptel 'response))
                    (setq end (set-marker (make-marker) (point)))
                    (plist-put info :position pos)
                    (plist-put info :tracking-marker end)
                    (gptel--fsm-transition gptel--fsm-last 'DONE))))
              (should (= (length events) 1))
              (let ((ev (car events)))
                (should (eq (plist-get ev :status) 'done))
                (should (equal (plist-get ev :response) "Done!"))))
          (ignore captured-fsm)
          (when (buffer-live-p buf) (kill-buffer buf))
          (delete-directory dir t))))))

(ert-deftest test-asq-gptel/fork-and-clear-compact ()
  "Fork clones text properties and locals; clear resets; compact delegates."
  (skip-unless (featurep 'gptel))
  (test-asq-gptel--with-env
    (let* ((dir (make-temp-file "asq-fork-" t))
           (backend (test-asq-gptel--make-mock-backend))
           (compact-called nil)
           (src nil)
           (dst nil))
      (cl-letf (((symbol-function 'gptel-agent-update) #'ignore)
                ((symbol-function 'gptel-agent-compact)
                 (lambda (extra _post confirm)
                   (setq compact-called (list extra confirm)))))
        (unwind-protect
            (progn
              (setq src (agent-shell-queue-runtime-gptel--spawn
                         (list :dir dir :item-id "src" :headless t
                               :backend backend :model-id "gpt-5-mini"
                               :permission-profile 'leaf-readonly)))
              (with-current-buffer src
                (let ((inhibit-read-only t))
                  (erase-buffer))
                (insert (propertize "earlier reply" 'gptel 'response))
                (setq-local gptel--token-usage '((:input 10 :output 5)
                                                 (:input 10 :output 5))))
              (setq dst (agent-shell-queue-runtime-gptel--fork
                         src '(:item-id "dst")))
              (should (buffer-live-p dst))
              (with-current-buffer dst
                (should (equal agent-shell-queue-runtime-gptel--session-id "dst"))
                (should (eq agent-shell-queue-runtime-id 'gptel-agent))
                (should (equal (get-text-property 1 'gptel) 'response))
                (should (equal (buffer-string) "earlier reply"))
                (should (local-variable-p
                         'agent-shell-queue-runtime-gptel--policy)))
              (agent-shell-queue-runtime-gptel--clear-context
               dst '(:mode :compact :extra "keep summary"))
              (should (equal compact-called '("keep summary" nil)))
              (agent-shell-queue-runtime-gptel--clear-context dst '(:mode :clear))
              (with-current-buffer dst
                (should (equal (buffer-string) ""))
                (should (null gptel--token-usage))))
          (when (buffer-live-p src) (kill-buffer src))
          (when (buffer-live-p dst) (kill-buffer dst))
          (delete-directory dir t))))))

;;; Pre-tool policy enforcement and commit-changes task profile

(ert-deftest test-asq-gptel/permission-profiles-enforce-hard-blocks ()
  "front-desk, orchestrator, leaf-readonly, and leaf-worktree block violations."
  (skip-unless (featurep 'gptel))
  (let ((worktree (make-temp-file "asq-wt-" t))
        (tools (list (test-asq-gptel--make-tool "Read")
                     (test-asq-gptel--make-tool "Glob")
                     (test-asq-gptel--make-tool "Edit")
                     (test-asq-gptel--make-tool "Write")
                     (test-asq-gptel--make-tool "Bash"))))
    (unwind-protect
        (dolist (profile '(front-desk orchestrator leaf-readonly))
          (with-temp-buffer
            (setq-local gptel-tools tools)
            (agent-shell-queue-runtime-gptel--apply-policy
             (current-buffer) profile (list :worktree worktree :headless t))
            (should (equal (sort (mapcar #'gptel-tool-name gptel-tools) #'string<)
                           '("Glob" "Read")))
            (let ((res-edit (agent-shell-queue-runtime-gptel--pre-tool-check
                             (list :name "Edit"
                                   :args (list :path (expand-file-name "a" worktree)))))
                  (res-bash (agent-shell-queue-runtime-gptel--pre-tool-check
                             '(:name "Bash" :args (:command "ls"))))
                  (res-read (agent-shell-queue-runtime-gptel--pre-tool-check
                             (list :name "Read"
                                   :args (list :file_path
                                               (expand-file-name "a" worktree))))))
              (should (plist-get res-edit :block))
              (should (plist-get res-bash :block))
              (should (plist-member res-read :confirm))
              (should-not (plist-get res-read :confirm)))))
      (delete-directory worktree t))
    ;; Worktree profile allows inside-tree edits, blocks outside-tree and destructive bash.
    (let ((worktree (make-temp-file "asq-wt2-" t)))
      (unwind-protect
          (with-temp-buffer
            (setq-local gptel-tools tools)
            (agent-shell-queue-runtime-gptel--apply-policy
             (current-buffer) 'leaf-worktree
             (list :worktree worktree :headless t :stop-on-deny nil))
            (should (plist-get
                     (agent-shell-queue-runtime-gptel--pre-tool-check
                      '(:name "Edit" :args (:path "/etc/passwd")))
                     :block))
            (should (plist-get
                     (agent-shell-queue-runtime-gptel--pre-tool-check
                      '(:name "Bash" :args (:command "git push --force")))
                     :block))
            (should-not (plist-get
                         (agent-shell-queue-runtime-gptel--pre-tool-check
                          (list :name "Edit"
                                :args (list :path (expand-file-name "ok.el" worktree))))
                         :block)))
        (delete-directory worktree t)))))

(ert-deftest test-asq-gptel/commit-changes-task-profile ()
  "commit-changes embeds git context, limits to Bash, and scopes commands."
  (skip-unless (featurep 'gptel))
  (let ((repo (make-temp-file "asq-git-" t))
        (tools (list (test-asq-gptel--make-tool "Read")
                     (test-asq-gptel--make-tool "Edit")
                     (test-asq-gptel--make-tool "Write")
                     (test-asq-gptel--make-tool "Bash"))))
    (unwind-protect
        (progn
          (let ((default-directory (file-name-as-directory repo)))
            (call-process "git" nil nil nil "init")
            (call-process "git" nil nil nil "config" "user.email" "t@example.com")
            (call-process "git" nil nil nil "config" "user.name" "Test")
            (write-region "hello\n" nil (expand-file-name "a.txt" repo))
            (call-process "git" nil nil nil "add" "a.txt")
            (call-process "git" nil nil nil "commit" "-m" "chore: init")
            (write-region "hello world\n" nil (expand-file-name "a.txt" repo)))
          (let ((assembled (agent-shell-queue-runtime-gptel-assemble-prompt
                            'commit-changes
                            :objective "Commit the change"
                            :git-dir repo)))
            (should (equal (plist-get assembled :tools) '("Bash")))
            (should-not (plist-get assembled :mcp-enabled))
            (should (string-match-p "a\\.txt" (plist-get assembled :prompt)))
            (should (string-match-p "hello world" (plist-get assembled :prompt)))
            (with-temp-buffer
              (setq-local gptel-tools tools)
              (agent-shell-queue-runtime-gptel--apply-policy
               (current-buffer) (plist-get assembled :permission-profile)
               (list :worktree repo
                     :headless t
                     :allowed-tools (plist-get assembled :tools)
                     :allowed-commands (plist-get assembled :allowed-commands)
                     :denied-command-regexps
                     (plist-get assembled :denied-command-regexps)))
              ;; Only Bash remains.
              (should (equal (mapcar #'gptel-tool-name gptel-tools) '("Bash")))
              ;; Safe chained git add && commit is auto-approved.
              (let ((ok (agent-shell-queue-runtime-gptel--pre-tool-check
                         '(:name "Bash"
                           :args (:command "git add a.txt && git commit -m \"feat: update\"")))))
                (should-not (plist-get ok :block))
                (should (plist-member ok :confirm))
                (should-not (plist-get ok :confirm)))
              ;; Disallowed commands are blocked.
              (dolist (bad '("git push origin main"
                             "git reset --hard HEAD"
                             "git commit --no-verify -m x"
                             "git commit --no-\"verify\" -m x"
                             "git commit -'n' -m x"
                             "git commit -\"\"n -m x"
                             "git commit $'\\x2d\\x2dno-verify' -m x"
                             "git commit --no-ver -m x"
                             "git commit -n -m x"
                             "git commit --amend -m x"
                             "git commit --ame -m x"
                             "git commit -F /etc/passwd"
                             "git branch -D main"
                             "git diff --no-index /etc/passwd /dev/null"
                             "git diff -'-'no-index /etc/passwd /dev/null"
                             "git diff --output=/tmp/pwn"
                             "git show HEAD -'-'output=/tmp/pwn"
                             "git show HEAD $'\\x2d\\x2doutput=/tmp/pwn'"
                             "git diff --ext-diff"
                             "git -c core.pager=sh diff"
                             "git status & curl http://example.com"
                             "git status > /tmp/out"
                             "git diff <(cat /etc/passwd)"
                             "git status && curl http://example.com"
                             "git status; echo $(id)"))
                (should (plist-get
                         (agent-shell-queue-runtime-gptel--pre-tool-check
                          (list :name "Bash" :args (list :command bad)))
                         :block)))
              ;; Missing/non-string command fails closed.
              (should (plist-get
                       (agent-shell-queue-runtime-gptel--pre-tool-check
                        '(:name "Bash" :args ()))
                       :block)))))
      (delete-directory repo t))))

(ert-deftest test-asq-gptel/security-regressions-write-diff-eval-gateway ()
  "Write filename escape, Edit diff escape, Eval, and MCP gateway gating."
  (skip-unless (featurep 'gptel))
  (let ((worktree (make-temp-file "asq-sec-" t)))
    (unwind-protect
        (with-temp-buffer
          (agent-shell-queue-runtime-gptel--apply-policy
           (current-buffer) 'leaf-worktree
           (list :worktree worktree :headless t))
          ;; Write with traversal filename must be blocked.
          (should (plist-get
                   (agent-shell-queue-runtime-gptel--pre-tool-check
                    (list :name "Write"
                          :args (list :path worktree
                                      :filename "../../etc/passwd")))
                   :block))
          ;; Edit boolean :diff t with escaping :new_str must be blocked.
          (should (plist-get
                   (agent-shell-queue-runtime-gptel--pre-tool-check
                    (list :name "Edit"
                          :args (list :path (expand-file-name "ok.el" worktree)
                                      :diff t
                                      :new_str "--- a/../../etc/passwd\n+++ b/../../etc/passwd\n@@ -1 +1 @@\n-a\n+b\n")))
                   :block))
          ;; Edit boolean :diff t with quoted/Index header must be blocked.
          (should (plist-get
                   (agent-shell-queue-runtime-gptel--pre-tool-check
                    (list :name "Edit"
                          :args (list :path (expand-file-name "ok.el" worktree)
                                      :diff t
                                      :new_str "Index: /etc/passwd\n--- a/ok.el\n+++ b/ok.el\n")))
                   :block))
          ;; Edit diff targeting outside worktree must be blocked.
          (should (plist-get
                   (agent-shell-queue-runtime-gptel--pre-tool-check
                    (list :name "Edit"
                          :args (list :path (expand-file-name "ok.el" worktree)
                                      :diff "--- a/../../etc/passwd\n+++ b/../../etc/passwd\n@@ -1 +1 @@\n-a\n+b\n")))
                   :block))
          ;; Edit diff targeting inside worktree is allowed.
          (should-not (plist-get
                       (agent-shell-queue-runtime-gptel--pre-tool-check
                        (list :name "Edit"
                              :args (list :path (expand-file-name "ok.el" worktree)
                                          :diff "--- a/ok.el\n+++ b/ok.el\n@@ -1 +1 @@\n-a\n+b\n")))
                       :block))
          ;; Eval is blocked by default in headless mode.
          (should (plist-get
                   (agent-shell-queue-runtime-gptel--pre-tool-check
                    '(:name "Eval" :args (:expression "(+ 1 2)")))
                   :block))
          ;; MCP gateway tools pass pre-tool check (even under allowed-tools).
          (agent-shell-queue-runtime-gptel--apply-policy
           (current-buffer) 'leaf-readonly
           (list :worktree worktree :headless t :allowed-tools '("Read")))
          (should-not (plist-get
                       (agent-shell-queue-runtime-gptel--pre-tool-check
                        '(:name "search_tools" :args (:query "foo")))
                       :block))
          (should-not (plist-get
                       (agent-shell-queue-runtime-gptel--pre-tool-check
                        '(:name "invoke_tool" :args (:name "alpha__a")))
                       :block)))
      (delete-directory worktree t))))

;;; Async cleanup, headless tool guards, usage, and persistence

(ert-deftest test-asq-gptel/multi-request-abort-and-bash-cleanup ()
  "Interrupt cancels all matching requests and kills tracked async Bash procs."
  (skip-unless (featurep 'gptel))
  (test-asq-gptel--with-env
    (let* ((buf (generate-new-buffer " *asq-abort*"))
           (aborted nil)
           (late-cb nil)
           (fsm1 (gptel-make-fsm :info (list :buffer buf)))
           (fsm2 (gptel-make-fsm :info (list :buffer buf)))
           (gptel--request-alist
            (list (cons 'p1 (cons fsm1 (lambda () (push 'p1 aborted))))
                  (cons 'p2 (cons fsm2 (lambda () (push 'p2 aborted)))))))
      (unwind-protect
          (let* ((bash-fn (agent-shell-queue-runtime-gptel--make-bash-fn buf))
                 (proc (funcall bash-fn (lambda (_r) (setq late-cb t)) "sleep 30")))
            (should (process-live-p proc))
            (agent-shell-queue-runtime-gptel--interrupt buf t)
            (should (equal (sort aborted (lambda (a b) (string< (symbol-name a)
                                                                (symbol-name b))))
                           '(p1 p2)))
            (should (null gptel--request-alist))
            (sleep-for 0.05)
            (should-not (process-live-p proc))
            (should-not late-cb))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest test-asq-gptel/headless-todowrite-and-agent-routing ()
  "Headless TodoWrite skips overlays; Agent routes to fleet dispatch."
  (skip-unless (featurep 'gptel))
  (test-asq-gptel--with-env
    (let ((buf (generate-new-buffer " *asq-guards*"))
          (dispatched nil)
          (agent-out nil))
      (cl-letf (((symbol-function 'agent-shell-queue-dispatch-subagent)
                 (lambda (&rest args)
                   (setq dispatched args)
                   '(:ok t :session-id "sub-1" :target-id "main"
                     :dispatch-token "dt:1"))))
        (unwind-protect
            (progn
              (with-current-buffer buf
                (setq-local agent-shell-queue-runtime-gptel--session-id "parent-1")
                (setq-local default-directory "/tmp/")
                (setq-local header-line-format nil))
              (let ((todo-fn (agent-shell-queue-runtime-gptel--make-todowrite-fn buf))
                    (agent-fn (agent-shell-queue-runtime-gptel--make-agent-fn buf)))
                (should (funcall todo-fn [(:content "step 1" :status "in_progress")]))
                (with-current-buffer buf
                  (should (equal (length agent-shell-queue-runtime-gptel--todos) 1))
                  (should (null header-line-format))
                  (should (null (overlays-in (point-min) (point-max)))))
                (funcall agent-fn (lambda (r) (setq agent-out r))
                         "researcher" "find refs" "search foo")
                (should (string-match-p "sub-1" agent-out))
                (should (equal (plist-get dispatched :parent-session-id) "parent-1"))
                (should (eq (plist-get dispatched :runtime) 'gptel-agent))))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest test-asq-gptel/usage-normalization-and-transcript-roundtrip ()
  "Usage normalizes tokens/costs; transcript saves and restores cleanly."
  (skip-unless (featurep 'gptel))
  (test-asq-gptel--with-env
    (let* ((dir (make-temp-file "asq-persist-" t))
           (tpath (expand-file-name "sess.org" dir))
           (backend (test-asq-gptel--make-mock-backend))
           (buf nil)
           (restored nil))
      (cl-letf (((symbol-function 'gptel-agent-update) #'ignore))
        (unwind-protect
            (progn
              (setq buf (agent-shell-queue-runtime-gptel--spawn
                         (list :dir dir :item-id "u-1" :headless t
                               :backend backend :model-id "gpt-5-mini")))
              (with-current-buffer buf
                (setq-local gptel--token-usage
                            '((:input 1000 :output 500 :cached 200 :cache 0)
                              (:input 100000 :output 25000 :cached 50000 :cache 0)))
                (insert (propertize "persisted reply" 'gptel 'response)))
              (let ((u (agent-shell-queue-runtime-gptel--usage buf)))
                (should (eq (plist-get u :runtime) 'gptel-agent))
                (should (= (plist-get u :input-tokens) 100000))
                (should (= (plist-get u :output-tokens) 25000))
                (should (= (plist-get u :cached-read-tokens) 50000))
                (should (= (plist-get u :context-size) 200000))
                (should (= (plist-get u :context-percent) 75.0))
                ;; 100k/1M * $1 + 25k/1M * $4 = $0.10 + $0.10 = $0.20
                (should (< (abs (- (plist-get u :cost-usd) 0.20)) 1e-6)))
              (let ((meta (agent-shell-queue-runtime-gptel-save-transcript
                           buf tpath)))
                (should (equal (plist-get meta :transcript-path) tpath))
                (should (equal (plist-get meta :model) "gpt-5-mini"))
                (should (file-readable-p tpath))
                (kill-buffer buf)
                (setq buf nil)
                (setq restored
                      (agent-shell-queue-runtime-gptel-restore-transcript meta))
                (should (buffer-live-p restored))
                (with-current-buffer restored
                  (should (eq agent-shell-queue-runtime-id 'gptel-agent))
                  (should (string-match-p "persisted reply" (buffer-string))))))
          (when (buffer-live-p buf) (kill-buffer buf))
          (when (buffer-live-p restored) (kill-buffer restored))
          (delete-directory dir t))))))

;;; Mixed-fleet integration

(ert-deftest test-asq-gptel/mixed-fleet-router-and-dashboard ()
  "Registered gptel-agent works alongside agent-shell in router and dashboard."
  (skip-unless (featurep 'gptel))
  (test-asq-gptel--with-env
    (let* ((dir (make-temp-file "asq-mixed-" t))
           (backend (test-asq-gptel--make-mock-backend))
           (gbuf nil)
           (fbuf nil))
      (cl-letf (((symbol-function 'gptel-agent-update) #'ignore))
        (unwind-protect
            (progn
              (agent-shell-queue-runtime-gptel-register)
              (should (agent-shell-queue-get-runtime 'gptel-agent))
              ;; Router selects gptel-agent when explicitly requested.
              (let ((sel (agent-shell-queue-router-select
                          :tier 'local-verify :runtime 'gptel-agent)))
                (should (plist-get sel :ok))
                (should (eq (plist-get sel :runtime) 'gptel-agent)))
              (setq gbuf (agent-shell-queue-runtime-spawn
                          (list :runtime 'gptel-agent
                                :dir dir
                                :item-id "g-1"
                                :headless t
                                :backend backend
                                :model-id "gpt-5-mini")))
              (let ((snap (list :sessions
                                (list (list :session-id "as-1"
                                            :role 'front-desk
                                            :runtime 'agent-shell
                                            :target-id "main"
                                            :model-id "sonnet"
                                            :status 'active
                                            :directory dir)
                                      (list :session-id "g-1"
                                            :role 'leaf
                                            :runtime 'gptel-agent
                                            :parent-session-id "as-1"
                                            :target-id "main"
                                            :model-id "gpt-5-mini"
                                            :buffer-name (buffer-name gbuf)
                                            :status 'active
                                            :directory dir))
                                :leases nil)))
                (let ((agent-shell-queue-fleet-ui-snapshot-function
                       (lambda () snap)))
                  (setq fbuf (agent-shell-queue-fleet-overview))
                  (with-current-buffer fbuf
                    (let ((txt (buffer-string)))
                      (should (string-match-p "agent-shell" txt))
                      (should (string-match-p "gptel-agent" txt))
                      (should (string-match-p "as-1" txt))
                      (should (string-match-p "g-1" txt)))))))
          (when (buffer-live-p gbuf) (kill-buffer gbuf))
          (when (buffer-live-p fbuf) (kill-buffer fbuf))
          (delete-directory dir t))))))

(provide 'test-agent-shell-queue-runtime-gptel)
;;; test-agent-shell-queue-runtime-gptel.el ends here
