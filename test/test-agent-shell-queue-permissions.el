;;; test-agent-shell-queue-permissions.el --- Permission profile tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path (expand-file-name ".." dir)))

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'agent-shell-queue-permissions)

(cl-defun test-asq-perm--make-acp (kind &key locations diffs raw-input)
  "Build simulated ACP permission request alist and response capture cons."
  (let* ((chosen (list nil))
         (tool-call (delq nil
                          (list (cons :kind kind)
                                (cons :title (format "tool:%s" kind))
                                (when locations (cons :locations locations))
                                (when diffs (cons :diffs diffs))
                                (when raw-input (cons :raw-input raw-input)))))
         (options '(((:kind . "allow_once") (:option-id . "opt-allow"))
                    ((:kind . "reject_once") (:option-id . "opt-reject-once"))
                    ((:kind . "reject_always") (:option-id . "opt-reject-always"))))
         (perm (list (cons :tool-call tool-call)
                     (cons :options options)
                     (cons :respond (lambda (id) (setcar chosen id) t)))))
    (cons perm chosen)))

(ert-deftest test-asq-permissions-readonly-profiles ()
  (seq-do
   (lambda (profile)
     (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                             profile '(:kind "read"))
                            :decision)
                 'allow))
     (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                             profile '(:kind "search"))
                            :decision)
                 'allow))
     (seq-do
      (lambda (denied)
        (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                                profile (list :kind denied))
                               :decision)
                    'deny)))
      '("edit" "delete" "move" "execute")))
   '(front-desk orchestrator leaf-readonly))
  (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                          'orchestrator '(:kind "fetch"))
                         :decision)
              'deny)))

(ert-deftest test-asq-permissions-worktree-and-destructive-commands ()
  (let ((wt "/tmp/repo/.wt/sp-1"))
    (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                            'leaf-worktree
                            '(:kind "edit" :paths ("/tmp/repo/.wt/sp-1/a.el"))
                            :worktree wt)
                           :decision)
                'allow))
    (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                            'leaf-worktree
                            '(:kind "edit" :paths ("/tmp/repo/other.el"))
                            :worktree wt)
                           :decision)
                'deny))
    (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                            'leaf-worktree
                            '(:kind "edit" :paths ("/tmp/repo/.wt/sp-1/../escape.el"))
                            :worktree wt)
                           :decision)
                'deny))
    (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                            'leaf-worktree
                            '(:kind "edit" :paths nil)
                            :worktree wt)
                           :decision)
                'deny))
    (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                            'leaf-worktree
                            '(:kind "execute" :command "git push --force origin main")
                            :worktree wt)
                           :decision)
                'deny))
    (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                            'leaf-worktree
                            '(:kind "execute" :command "git status")
                            :worktree wt)
                           :decision)
                'allow))))

(ert-deftest test-asq-permissions-symlink-escape-denied ()
  "Symlinks inside a worktree pointing outside must be denied."
  (let* ((outside (make-temp-file "asq-outside-" t))
         (wt (make-temp-file "asq-wt-" t))
         (link (expand-file-name "escape" wt)))
    (unwind-protect
        (progn
          (make-symbolic-link outside link)
          (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                                  'leaf-worktree
                                  (list :kind "edit"
                                        :paths (list (expand-file-name "pwn.el" link)))
                                  :worktree wt)
                                 :decision)
                      'deny))
          (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                                  'leaf-worktree
                                  (list :kind "edit"
                                        :paths (list (expand-file-name "ok.el" wt)))
                                  :worktree wt)
                                 :decision)
                      'allow)))
      (delete-directory wt t)
      (delete-directory outside t))))

(ert-deftest test-asq-permissions-sandboxed-fail-closed ()
  (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                          'leaf-sandboxed '(:kind "edit") :sandbox-active nil)
                         :decision)
              'deny))
  (should (equal (plist-get (agent-shell-queue-permissions-evaluate
                             'leaf-sandboxed '(:kind "edit") :sandbox-active nil)
                            :reason)
                 "sandbox-not-active"))
  (should (eq (plist-get (agent-shell-queue-permissions-evaluate
                          'leaf-sandboxed '(:kind "edit") :sandbox-active t)
                         :decision)
              'allow)))

(ert-deftest test-asq-permissions-acp-responder-prefers-reject-once ()
  (let ((buf (generate-new-buffer " *perm-acp*"))
        (agent-shell-queue-permissions--by-buffer (make-hash-table :test #'eq)))
    (unwind-protect
        (with-current-buffer buf
          (agent-shell-queue-permissions-apply-buffer
           buf 'front-desk :worktree "/tmp/wt" :headless t)
          (let* ((pair (test-asq-perm--make-acp "edit"))
                 (handled (agent-shell-queue-permissions-acp-responder (car pair))))
            (should handled)
            (should (equal (cadr pair) "opt-reject-once")))
          (let* ((pair (test-asq-perm--make-acp "read"))
                 (handled (agent-shell-queue-permissions-acp-responder (car pair))))
            (should handled)
            (should (equal (cadr pair) "opt-allow")))
          ;; Worktree diff outside tree denied via :diffs (plural)
          (agent-shell-queue-permissions-apply-buffer
           buf 'leaf-worktree :worktree "/tmp/wt" :headless t)
          (let* ((pair (test-asq-perm--make-acp
                        "edit"
                        :diffs '(((:file . "/etc/passwd") (:old . "") (:new . "x")))))
                 (handled (agent-shell-queue-permissions-acp-responder (car pair))))
            (should handled)
            (should (equal (cadr pair) "opt-reject-once"))
            (should-error
             (funcall agent-shell-path-resolver-function "/etc/passwd"))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest test-asq-permissions-wrap-config-and-preflight ()
  (let* ((orig `((:identifier . claude-code)
                 (:client-maker . ,(lambda (_buf) (list :command "claude" :command-params nil)))))
         (wrapped (agent-shell-queue-permissions-wrap-agent-config
                   orig 'front-desk
                   :mcp-url "http://127.0.0.1:8765/mcp?role=front-desk")))
    (should-not (map-elt orig :default-session-mode-id))
    (should (equal (funcall (map-elt wrapped :default-session-mode-id)) "plan"))
    (should (map-elt wrapped :mcp-servers))
    (let ((client (funcall (map-elt wrapped :client-maker) (current-buffer))))
      (should (member "--allowedTools" (plist-get client :command-params))))
    (should (plist-get (agent-shell-queue-permissions-preflight orig 'front-desk) :ok))
    (should-not (plist-get (agent-shell-queue-permissions-preflight
                            '((:identifier . unknown-agent)) 'front-desk)
                           :ok))))

(provide 'test-agent-shell-queue-permissions)
;;; test-agent-shell-queue-permissions.el ends here