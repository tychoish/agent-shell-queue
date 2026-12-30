;;; agent-shell-queue-runtime-gptel.el --- gptel-agent runtime backend -*- lexical-binding: t; -*-

;;; Commentary:
;; Plugs headless `gptel-mode' / `gptel-agent' buffers into the
;; backend-agnostic `agent-shell-queue-runtime' vtable contract without
;; modifying upstream `gptel' or `gptel-agent'.
;;
;; Key guarantees:
;; - Headless spawn via `(gptel NAME nil nil nil)' (no buffer display,
;;   no `use-region-p', suppressed `header-line-format').
;; - Process-cached `gptel-agent-update' with explicit invalidation.
;; - Turn FSMs built with `gptel-send--transitions' so `TPRE' (policy
;;   enforcement) and `TSTR' (mid-tool-loop steering) always execute.
;; - Deterministic policy gating through `gptel-pre-tool-call-functions'
;;   reusing `agent-shell-queue-permissions-evaluate' plus buffer-local
;;   `gptel-tools' allowlists (including scoped task profiles such as
;;   `commit-changes').
;; - Full multi-request abort, tracked async `Bash' process cleanup,
;;   headless `TodoWrite' / `Agent' guards, token/cost normalization,
;;   and file-backed transcript save/restore via `sessions.runtime_meta'.
;;
;; Load-time pure: registers no runtime, hooks, timers, or buffers until
;; `agent-shell-queue-runtime-gptel-register' is called.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-queue-runtime)
(require 'agent-shell-queue-permissions)

(declare-function gptel "gptel" (name &optional api-key initial interactive))
(declare-function gptel-request "gptel-request" (&optional prompt &rest args))
(declare-function gptel-make-fsm "gptel-request" (&rest args))
(declare-function gptel-fsm-info "gptel-request" (fsm))
(declare-function gptel-fsm-state "gptel-request" (fsm))
(declare-function gptel--fsm-live-p "gptel" (&optional fsm))
(declare-function gptel--fsm-transition "gptel-request" (fsm &optional next))
(declare-function gptel-backend-name "gptel-request" (backend))
(declare-function gptel-backend-models "gptel-request" (backend))
(declare-function gptel-get-backend "gptel-request" (name))
(declare-function gptel-get-preset "gptel-request" (name))
(declare-function gptel--apply-preset "gptel-request" (preset setter))
(declare-function gptel--model-name "gptel-request" (model))
(declare-function gptel-tool-name "gptel-request" (tool))
(declare-function gptel-tool-description "gptel-request" (tool))
(declare-function gptel-tool-args "gptel-request" (tool))
(declare-function gptel-tool-async "gptel-request" (tool))
(declare-function gptel-tool-category "gptel-request" (tool))
(declare-function gptel-tool-confirm "gptel-request" (tool))
(declare-function gptel-tool-include "gptel-request" (tool))
(declare-function gptel--make-tool-internal "gptel-request" (&rest args))
(declare-function gptel--save-state "gptel" ())
(declare-function gptel--restore-state "gptel" ())
(declare-function gptel-agent-update "gptel-agent" ())
(declare-function gptel-agent-compact
                  "gptel-agent" (&optional extra post-func confirm))
(declare-function gptel-agent--sanitize-buffer "gptel-agent-tools" (name))
(declare-function mcpkit-gptel-setup-session
                  "mcpkit-gptel" (&optional buffer services &rest opts))
(declare-function agent-shell-queue-dispatch-subagent
                  "agent-shell-queue-fleet" (&rest args))

(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel-system-prompt)
(defvar gptel-tools)
(defvar gptel-use-tools)
(defvar gptel-confirm-tool-calls)
(defvar gptel-use-header-line)
(defvar gptel-stream)
(defvar gptel-temperature)
(defvar gptel-max-tokens)
(defvar gptel-pre-tool-call-functions)
(defvar gptel-prompt-transform-functions)
(defvar gptel-send--transitions)
(defvar gptel-send--handlers)
(defvar gptel--fsm-last)
(defvar gptel--request-alist)
(defvar gptel--token-usage)
(defvar gptel--preset)

;;; Customization

(defcustom agent-shell-queue-runtime-gptel-default-preset 'gptel-agent
  "Default `gptel-agent' preset symbol applied to newly spawned buffers."
  :type 'symbol
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-runtime-gptel-transcript-dir nil
  "Directory for file-backed headless `gptel-agent' transcripts.
When nil, transcripts are written only when `:transcript-path' is given."
  :type '(choice (const :tag "Disabled unless explicit" nil)
                 directory)
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-runtime-gptel-diff-max-chars 8000
  "Maximum characters of `git diff' embedded by `commit-changes' assembly."
  :type 'integer
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-runtime-gptel-allow-eval nil
  "When non-nil, allow the `Eval' tool in headless `gptel-agent' sessions.
Disabled by default so arbitrary Elisp cannot bypass pre-tool policy."
  :type 'boolean
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-runtime-gptel-task-profiles
  '((commit-changes
     :description "Inspect repo changes and create a Conventional Commit."
     :tools ("Bash")
     :permission-profile leaf-worktree
     :allowed-commands
     ("\\`git[[:space:]]+\\(?:status\\|diff\\|log\\|branch\\|rev-parse\\|show\\|add\\|commit\\)\\(?:[[:space:]]\\|$\\)")
     :denied-command-regexps
     ("\\bgit[[:space:]]+-c\\b"
      "\\bgit[[:space:]]+push\\b"
      "\\bgit[[:space:]]+reset\\b"
      "\\bgit[[:space:]]+checkout[[:space:]]+--\\b"
      "\\bgit[[:space:]]+clean\\b"
      "\\bgit[[:space:]]+branch\\b.*\\(?:-[dDfMm]\\|--delete\\|--force\\|--move\\|--copy\\)"
      "\\bgit[[:space:]]+\\(?:diff\\|show\\)\\b.*\\(?:--no-ind\\|--out\\|--ext-diff\\)"
      "--output\\b"
      "\\bgit[[:space:]]+commit\\b.*\\(?:--no-ver\\|--ame\\|--file\\|--temp\\|--pathspec-from-file\\|-[a-zA-Z]*[nF]\\)")
     :mcp-enabled nil
     :max-tokens 1024
     :temperature 0.0
     :stream nil
     :embed-git-context t
     :system
     "Create a clean Conventional Commit for the repository changes.
Use the supplied git status and diff context first to minimize tool calls.
Only run scoped git commands (status, diff, log, add, commit). Do not push,
reset, clean, amend unrelated commits, or pass --no-verify. Keep the
subject brief and direct; omit the body unless motivation is needed.")
    (read-only-review
     :description "Read-only repository inspection without edits or shell exec."
     :tools ("Read" "Glob" "Grep" "Diagnostics")
     :permission-profile leaf-readonly
     :mcp-enabled t
     :mcp-gated t
     :stream nil))
  "Alist mapping task-profile symbols to tightly scoped prompt/tool plists."
  :type '(alist :key-type symbol :value-type plist)
  :group 'agent-shell-queue)

(defconst agent-shell-queue-runtime-gptel--tool-kinds
  '(("Read" . "read")
    ("Diagnostics" . "read")
    ("Glob" . "search")
    ("Grep" . "search")
    ("Skill" . "think")
    ("TodoWrite" . "think")
    ("WebSearch" . "fetch")
    ("WebFetch" . "fetch")
    ("Edit" . "edit")
    ("Insert" . "edit")
    ("Write" . "edit")
    ("Mkdir" . "edit")
    ("Bash" . "execute")
    ("Eval" . "execute")
    ("Agent" . "execute"))
  "Mapping from `gptel-agent' tool names to permission action `:kind' strings.")

;;; Process-Level Preset Cache and Buffer-Local State

(defvar agent-shell-queue-runtime-gptel--presets-loaded nil
  "Non-nil once `gptel-agent-update' has been cached for this process.")

(defvar agent-shell-queue-runtime-gptel--killed-procs
  (make-hash-table :test #'eq :weakness 'key)
  "Weak map tracking child processes terminated during abort or kill.")

(defvar-local agent-shell-queue-runtime-gptel--session-id nil
  "Fleet session identifier string associated with the current buffer.")

(defvar-local agent-shell-queue-runtime-gptel--headless-p nil
  "Non-nil when the current `gptel-agent' buffer runs headlessly.")

(defvar-local agent-shell-queue-runtime-gptel--policy nil
  "Buffer-local permission and task-scoping policy plist.")

(defvar-local agent-shell-queue-runtime-gptel--task-profile nil
  "Buffer-local task-profile symbol applied to this session.")

(defvar-local agent-shell-queue-runtime-gptel--child-procs nil
  "Buffer-local list of live async child processes launched by `Bash'.")

(defvar-local agent-shell-queue-runtime-gptel--todos nil
  "Buffer-local todo list captured by headless `TodoWrite' calls.")

(defvar-local agent-shell-queue-runtime-gptel--subscribers nil
  "Buffer-local alist mapping HANDLE integers to (EVENT . CALLBACK).")

(defvar-local agent-shell-queue-runtime-gptel--next-sub-id 0
  "Monotonic subscription handle counter for the current buffer.")

(defvar-local agent-shell-queue-runtime-gptel--transcript-path nil
  "Associated transcript file path for the current `gptel-agent' buffer.")

(defvar-local agent-shell-queue-runtime-gptel--preset-name nil
  "Preset symbol applied when spawning the current buffer.")

;;; Preset Cache Helpers

(defun agent-shell-queue-runtime-gptel--presets-need-load-p (force)
  "Return non-nil when `gptel-agent' presets should be loaded now.
FORCE requests an unconditional rescan."
  (and (fboundp 'gptel-agent-update)
       (or force (not agent-shell-queue-runtime-gptel--presets-loaded))))

(defun agent-shell-queue-runtime-gptel-ensure-presets (&optional force)
  "Ensure `gptel-agent' presets are loaded once per process.
When FORCE is non-nil, rescan preset directories unconditionally."
  (when (agent-shell-queue-runtime-gptel--presets-need-load-p force)
    (gptel-agent-update)
    (setq agent-shell-queue-runtime-gptel--presets-loaded t))
  agent-shell-queue-runtime-gptel--presets-loaded)

(defun agent-shell-queue-runtime-gptel-invalidate-presets ()
  "Clear the process-level `gptel-agent' preset cache."
  (setq agent-shell-queue-runtime-gptel--presets-loaded nil))

;;; Task Profile and Prompt Assembly

(defun agent-shell-queue-runtime-gptel-get-task-profile (profile-or-name)
  "Return task-profile plist for PROFILE-OR-NAME (symbol, string, or plist)."
  (cond
   ((and (listp profile-or-name) (keywordp (car profile-or-name)))
    profile-or-name)
   ((symbolp profile-or-name)
    (cdr (assq profile-or-name agent-shell-queue-runtime-gptel-task-profiles)))
   ((stringp profile-or-name)
    (cdr (assq (intern profile-or-name)
               agent-shell-queue-runtime-gptel-task-profiles)))))

(defun agent-shell-queue-runtime-gptel--git-capture (dir args max-chars)
  "Run `git' in DIR with argv ARGS and return output capped at MAX-CHARS."
  (when (and (stringp dir) (file-directory-p dir) (executable-find "git"))
    (with-temp-buffer
      (let ((default-directory (file-name-as-directory (expand-file-name dir))))
        (when (zerop (apply #'call-process "git" nil t nil args))
          (let ((out (string-trim (buffer-string))))
            (cond
             ((string-empty-p out) nil)
             ((and (integerp max-chars) (> (length out) max-chars))
              (concat (substring out 0 max-chars) "\n[... truncated ...]"))
             (t out))))))))

(cl-defun agent-shell-queue-runtime-gptel-assemble-prompt
    (task-profile &key objective context git-dir diff-max-chars)
  "Build a scoped prompt and option plist for TASK-PROFILE.
Returns a plist containing `:prompt', `:system', `:tools',
`:permission-profile', `:allowed-commands', `:denied-command-regexps',
`:max-tokens', `:temperature', `:stream', and `:mcp-enabled'.

For `commit-changes', embeds compact `git status -s' and capped
`git diff' snapshots from GIT-DIR for minimal tool calls.  OBJECTIVE,
CONTEXT, and DIFF-MAX-CHARS override prompt text and diff truncation."
  (let* ((spec (agent-shell-queue-runtime-gptel-get-task-profile task-profile))
         (cap (or diff-max-chars
                  agent-shell-queue-runtime-gptel-diff-max-chars))
         (embed-git (and git-dir (plist-get spec :embed-git-context)))
         (status-str (when embed-git
                       (agent-shell-queue-runtime-gptel--git-capture
                        git-dir '("status" "-s") 2000)))
         (diff-str (when embed-git
                     (agent-shell-queue-runtime-gptel--git-capture
                      git-dir '("diff" "--stat") 1500)))
         (patch-str (when embed-git
                      (agent-shell-queue-runtime-gptel--git-capture
                       git-dir '("diff") cap)))
         (sections
          (delq nil
                (list (and objective (string-trim objective))
                      (and context (format "Context:\n%s" (string-trim context)))
                      (and status-str
                           (format "Git status:\n```\n%s\n```" status-str))
                      (and diff-str
                           (format "Diff stat:\n```\n%s\n```" diff-str))
                      (and patch-str
                           (format "Unstaged diff:\n```diff\n%s\n```"
                                   patch-str))))))
    (list :task-profile (if (symbolp task-profile) task-profile nil)
          :prompt (string-join sections "\n\n")
          :system (plist-get spec :system)
          :tools (plist-get spec :tools)
          :permission-profile (plist-get spec :permission-profile)
          :allowed-commands (plist-get spec :allowed-commands)
          :denied-command-regexps (plist-get spec :denied-command-regexps)
          :max-tokens (plist-get spec :max-tokens)
          :temperature (plist-get spec :temperature)
          :stream (plist-get spec :stream)
          :mcp-enabled (plist-get spec :mcp-enabled)
          :mcp-gated (plist-get spec :mcp-gated))))

;;; Buffer Predicates and Discovery

(defun agent-shell-queue-runtime-gptel--buffer-p (buf)
  "Return non-nil when BUF is a `gptel-agent' runtime buffer."
  (and (bufferp buf)
       (buffer-live-p buf)
       (or (eq (buffer-local-value 'agent-shell-queue-runtime-id buf)
               'gptel-agent)
           (with-current-buffer buf
             (and (derived-mode-p 'gptel-mode)
                  agent-shell-queue-runtime-gptel--headless-p)))))

(defun agent-shell-queue-runtime-gptel--list-buffers ()
  "Return all live `gptel-agent' runtime buffers."
  (seq-filter #'agent-shell-queue-runtime-gptel--buffer-p (buffer-list)))

(defun agent-shell-queue-runtime-gptel--request-entries (buf)
  "Return all `gptel--request-alist' entries owned by BUF."
  (when (boundp 'gptel--request-alist)
    (seq-filter
     (lambda (entry)
       (let* ((fsm (cadr entry))
              (info (and (fboundp 'gptel-fsm-info) (gptel-fsm-info fsm))))
         (eq (plist-get info :buffer) buf)))
     gptel--request-alist)))

(defun agent-shell-queue-runtime-gptel--busy-p (buf)
  "Return non-nil when `gptel-agent' buffer BUF has active work."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (or (and (fboundp 'gptel--fsm-live-p)
               (bound-and-true-p gptel--fsm-last)
               (gptel--fsm-live-p gptel--fsm-last))
          (not (null (agent-shell-queue-runtime-gptel--request-entries buf)))
          (seq-some #'process-live-p
                    agent-shell-queue-runtime-gptel--child-procs)))))

(defun agent-shell-queue-runtime-gptel--fresh-p (buf)
  "Return non-nil when BUF has no recorded usage or response spans."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((usage (and (boundp 'gptel--token-usage)
                        (or (cadr gptel--token-usage)
                            (car gptel--token-usage)))))
        (and (zerop (or (plist-get usage :input) 0))
             (zerop (or (plist-get usage :output) 0))
             (null (text-property-any (point-min) (point-max)
                                      'gptel 'response)))))))

;;; Async Child Process Tracking and Headless Tool Guards

(defun agent-shell-queue-runtime-gptel--track-process (buf proc)
  "Record async child process PROC as owned by BUF."
  (when (and (buffer-live-p buf) (processp proc))
    (with-current-buffer buf
      (push proc agent-shell-queue-runtime-gptel--child-procs)))
  proc)

(defun agent-shell-queue-runtime-gptel--untrack-process (buf proc)
  "Remove PROC from BUF's tracked child process list."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq agent-shell-queue-runtime-gptel--child-procs
            (delq proc agent-shell-queue-runtime-gptel--child-procs)))))

(defun agent-shell-queue-runtime-gptel--kill-child-procs (buf)
  "Terminate all live child processes owned by BUF and ignore late sentinels."
  (when (buffer-live-p buf)
    (let ((procs (buffer-local-value
                  'agent-shell-queue-runtime-gptel--child-procs buf)))
      (with-current-buffer buf
        (setq agent-shell-queue-runtime-gptel--child-procs nil))
      (dolist (proc procs)
        (when (processp proc)
          (setf (map-elt agent-shell-queue-runtime-gptel--killed-procs proc) t)
          (let ((pbuf (process-buffer proc)))
            (when (process-live-p proc)
              (delete-process proc))
            (when (buffer-live-p pbuf)
              (kill-buffer pbuf))))))))

(defun agent-shell-queue-runtime-gptel--on-kill-buffer ()
  "Cleanup hook killing child processes when a headless buffer closes."
  (agent-shell-queue-runtime-gptel--kill-child-procs (current-buffer)))

(defun agent-shell-queue-runtime-gptel--bash-sentinel
    (owner-buf callback process _event)
  "Handle exit/signal for async `Bash' PROCESS owned by OWNER-BUF.
Invokes CALLBACK with sanitized output unless terminated during abort."
  (when (memq (process-status process) '(exit signal))
    (agent-shell-queue-runtime-gptel--untrack-process owner-buf process)
    (let ((killed (map-elt agent-shell-queue-runtime-gptel--killed-procs
                           process))
          (pbuf (process-buffer process)))
      (if killed
          (when (buffer-live-p pbuf) (kill-buffer pbuf))
        (let ((code (process-exit-status process))
              (output (when (buffer-live-p pbuf)
                        (with-current-buffer pbuf
                          (when (fboundp 'gptel-agent--sanitize-buffer)
                            (gptel-agent--sanitize-buffer "Bash"))
                          (buffer-string)))))
          (when (buffer-live-p pbuf) (kill-buffer pbuf))
          (funcall callback
                   (if (zerop code)
                       (or output "")
                     (format "Command failed with exit code %d:\n%s"
                             code (or output "")))))))))

(defun agent-shell-queue-runtime-gptel--make-bash-fn (owner-buf)
  "Return headless async `Bash' tool function tracked under OWNER-BUF."
  (lambda (callback command)
    (if (not (buffer-live-p owner-buf))
        (funcall callback "Error: session buffer is no longer live")
      (let ((default-directory (buffer-local-value 'default-directory owner-buf))
            (out-buf (generate-new-buffer " *gptel-agent-bash*")))
        (let ((proc (make-process
                     :name "gptel-agent-bash"
                     :buffer out-buf
                     :command (list "bash" "-c" command)
                     :connection-type 'pipe
                     :file-handler t
                     :sentinel
                     (lambda (process event)
                       (agent-shell-queue-runtime-gptel--bash-sentinel
                        owner-buf callback process event)))))
          (agent-shell-queue-runtime-gptel--track-process owner-buf proc)
          proc)))))

(defun agent-shell-queue-runtime-gptel--make-todowrite-fn (owner-buf)
  "Return headless `TodoWrite' function storing todos on OWNER-BUF."
  (lambda (todos)
    (when (buffer-live-p owner-buf)
      (with-current-buffer owner-buf
        (setq-local agent-shell-queue-runtime-gptel--todos todos)))
    t))

(defun agent-shell-queue-runtime-gptel--make-agent-fn (owner-buf)
  "Return headless `Agent' function dispatching children for OWNER-BUF."
  (lambda (callback subagent-type description prompt)
    (cond
     ((not (buffer-live-p owner-buf))
      (funcall callback "Error: parent session buffer is no longer live"))
     ((not (fboundp 'agent-shell-queue-dispatch-subagent))
      (funcall callback "Error: fleet subagent dispatch unavailable"))
     (t
      (let* ((parent-id (buffer-local-value
                         'agent-shell-queue-runtime-gptel--session-id owner-buf))
             (dir (buffer-local-value 'default-directory owner-buf))
             (policy (buffer-local-value
                      'agent-shell-queue-runtime-gptel--policy owner-buf))
             (res (agent-shell-queue-dispatch-subagent
                   :objective (format "[%s] %s\n\n%s"
                                      subagent-type description prompt)
                   :directory dir
                   :parent-session-id parent-id
                   :permission-profile (or (plist-get policy :profile-name)
                                           'leaf-readonly)
                   :runtime 'gptel-agent)))
        (if (plist-get res :ok)
            (funcall callback
                     (format "Dispatched subagent session %s (target %s, token %s)"
                             (plist-get res :session-id)
                             (plist-get res :target-id)
                             (plist-get res :dispatch-token)))
          (funcall callback
                   (format "Error: subagent dispatch failed: %s"
                           (or (plist-get res :reason) "unknown")))))))))

(defun agent-shell-queue-runtime-gptel--clone-tool (tool new-fn)
  "Return a copy of `gptel-tool' TOOL with `:function' replaced by NEW-FN."
  (gptel--make-tool-internal
   :name (gptel-tool-name tool)
   :function new-fn
   :description (gptel-tool-description tool)
   :args (gptel-tool-args tool)
   :async (gptel-tool-async tool)
   :category (gptel-tool-category tool)
   :confirm (gptel-tool-confirm tool)
   :include (gptel-tool-include tool)))

(defun agent-shell-queue-runtime-gptel--wrap-headless-tools (buf tools)
  "Clone `Bash', `TodoWrite', and `Agent' in TOOLS with guards for BUF."
  (seq-map
   (lambda (tool)
     (let ((name (and (fboundp 'gptel-tool-name) (gptel-tool-name tool))))
       (cond
        ((not (fboundp 'gptel--make-tool-internal)) tool)
        ((equal name "Bash")
         (agent-shell-queue-runtime-gptel--clone-tool
          tool (agent-shell-queue-runtime-gptel--make-bash-fn buf)))
        ((equal name "TodoWrite")
         (agent-shell-queue-runtime-gptel--clone-tool
          tool (agent-shell-queue-runtime-gptel--make-todowrite-fn buf)))
        ((equal name "Agent")
         (agent-shell-queue-runtime-gptel--clone-tool
          tool (agent-shell-queue-runtime-gptel--make-agent-fn buf)))
        (t tool))))
   tools))

;;; Deterministic Pre-Tool Policy Enforcement

(defun agent-shell-queue-runtime-gptel--mcp-gateway-p (name)
  "Return non-nil when tool NAME is an MCPKit search-gated gateway tool."
  (member name '("search_tools" "invoke_tool")))

(defun agent-shell-queue-runtime-gptel--tool-kind (name)
  "Return permission action `:kind' string for tool NAME."
  (or (cdr (assoc name agent-shell-queue-runtime-gptel--tool-kinds))
      "execute"))

(defun agent-shell-queue-runtime-gptel--strip-diff-prefix (raw)
  "Strip leading `a/' or `b/' from unified diff header path RAW."
  (cond
   ((string-prefix-p "a/" raw) (substring raw 2))
   ((string-prefix-p "b/" raw) (substring raw 2))
   (t raw)))

(defun agent-shell-queue-runtime-gptel--diff-payload (name args)
  "Return unified diff payload string for `Edit' tool NAME/ARGS, or nil.
Upstream `gptel-agent' passes boolean `:diff t' with the patch in `:new_str'."
  (when (equal name "Edit")
    (let ((diff-flag (or (map-elt args :diff) (map-elt args 'diff)))
          (new-str (or (map-elt args :new_str) (map-elt args 'new_str)))
          (old-str (or (map-elt args :old_str) (map-elt args 'old_str))))
      (cond
       ((and (stringp diff-flag) (not (string-empty-p diff-flag))) diff-flag)
       ((and diff-flag (not (eq diff-flag :json-false))
             (or (null old-str) (eq old-str :json-false)))
        (or new-str ""))
       (t nil)))))

(defun agent-shell-queue-runtime-gptel--extract-diff-paths (diff-str base-dir)
  "Extract target file paths from unified DIFF-STR resolved under BASE-DIR.
Returns cons (VALID-P . PATHS); VALID-P is nil when malformed or escaping."
  (if (not (stringp diff-str))
      (cons nil nil)
    (if (string-match-p "^\\(?:Index:\\|\\*\\*\\* \\)" diff-str)
        (cons nil nil)
      (let ((paths nil)
            (invalid nil)
            (pos 0))
        (while (and (not invalid)
                    (string-match "^\\(?:---\\|\\+\\+\\+\\)[ \t]+\\([^\t\r\n]+\\)"
                                  diff-str pos))
          (setq pos (match-end 0))
          (let* ((raw (string-trim (match-string 1 diff-str)))
                 (rel (agent-shell-queue-runtime-gptel--strip-diff-prefix raw)))
            (cond
             ((equal raw "/dev/null") nil)
             ((or (string-prefix-p "\"" raw)
                  (string-match-p "\\\\" raw)
                  (file-name-absolute-p rel)
                  (agent-shell-queue-permissions--path-traversal-p rel))
              (setq invalid t))
             (t
              (push (if (and (stringp base-dir) (not (string-empty-p base-dir)))
                        (expand-file-name rel base-dir)
                      rel)
                    paths)))))
        (cons (and (not invalid) (not (null paths))) (nreverse paths))))))

(defun agent-shell-queue-runtime-gptel--extract-tool-paths (name args)
  "Extract candidate file paths from tool NAME and ARGS plist."
  (let* ((file-path (or (map-elt args :file_path)
                        (map-elt args 'file_path)))
         (path (or (map-elt args :path)
                   (map-elt args 'path)))
         (filename (or (map-elt args :filename)
                       (map-elt args 'filename)))
         (parent (or (map-elt args :parent)
                     (map-elt args 'parent)))
         (entry (or (map-elt args :name)
                    (map-elt args 'name)))
         (write-joined (and (equal name "Write")
                            (stringp filename)
                            (if (and (stringp path) (not (string-empty-p path)))
                                (expand-file-name filename path)
                              filename)))
         (mkdir-joined (and (equal name "Mkdir")
                            (stringp parent)
                            (stringp entry)
                            (expand-file-name entry parent)))
         (diff-str (agent-shell-queue-runtime-gptel--diff-payload name args))
         (diff-base (and (stringp path)
                         (file-name-directory (expand-file-name path))))
         (diff-info (and diff-str
                         (agent-shell-queue-runtime-gptel--extract-diff-paths
                          diff-str diff-base))))
    (delq nil (append (list file-path path filename write-joined mkdir-joined)
                      (cdr diff-info)))))

(defun agent-shell-queue-runtime-gptel--unsafe-diff-p (name args)
  "Return non-nil when `Edit' tool NAME/ARGS carry a bad or escaping diff."
  (when-let* ((diff-str (agent-shell-queue-runtime-gptel--diff-payload name args)))
    (let* ((path (or (map-elt args :path) (map-elt args 'path)))
           (base (and (stringp path)
                      (file-name-directory (expand-file-name path)))))
      (not (car (agent-shell-queue-runtime-gptel--extract-diff-paths
                 diff-str base))))))

(defun agent-shell-queue-runtime-gptel--command-segments (command)
  "Split shell COMMAND into trimmed segments across `&&', `||', `;', and `|'."
  (seq-remove
   #'string-empty-p
   (mapcar #'string-trim
           (split-string command "&&\\|||\\|[;\n|]" t))))

(defun agent-shell-queue-runtime-gptel--unsafe-shell-meta-p (command)
  "Return non-nil when COMMAND contains disallowed shell metacharacters.
Rejects substitutions, ANSI-C quoting, redirects, lone `&', and any
quoted/escaped flag tokens (both `-...' and `--...')."
  (let ((without-and (replace-regexp-in-string "&&" "" command)))
    (or (string-match-p "\\$\\|`\\|<(\\|>(\\|[><\r\0]" command)
        (string-match-p "\\(?:^\\|[[:space:]]\\)-[a-zA-Z0-9-]*['\"\\\\]" command)
        (string-match-p "&" without-and))))

(defun agent-shell-queue-runtime-gptel--nonempty-string-p (val)
  "Return non-nil when VAL is a non-blank string."
  (and (stringp val) (not (string-empty-p (string-trim val)))))

(defun agent-shell-queue-runtime-gptel--command-allowed-p
    (command allowed-rx denied-rx)
  "Return cons (OK-P . REASON) checking COMMAND against ALLOWED-RX/DENIED-RX."
  (cond
   ((not (agent-shell-queue-runtime-gptel--nonempty-string-p command))
    (cons nil "invalid-command"))
   ((seq-some (lambda (rx) (string-match-p rx command)) denied-rx)
    (cons nil "task-command-denied"))
   ((and allowed-rx
         (agent-shell-queue-runtime-gptel--unsafe-shell-meta-p command))
    (cons nil "command-contains-disallowed-metacharacters"))
   ((and allowed-rx
         (let ((segs (agent-shell-queue-runtime-gptel--command-segments
                      command)))
           (or (null segs)
               (seq-some
                (lambda (seg)
                  (not (seq-some (lambda (rx) (string-match-p rx seg))
                                 allowed-rx)))
                segs))))
    (cons nil "command-outside-task-allowlist"))
   (t (cons t "ok"))))

(defun agent-shell-queue-runtime-gptel--pre-tool-deny-reason
    (policy name args verdict)
  "Return denial reason string for tool NAME/ARGS under POLICY, or nil."
  (let* ((allowed-tools (plist-get policy :allowed-tools))
         (denied-tools (plist-get policy :denied-tools))
         (cmd (or (map-elt args :command) (map-elt args 'command)))
         (cmd-check (if (equal name "Bash")
                        (agent-shell-queue-runtime-gptel--command-allowed-p
                         cmd
                         (plist-get policy :allowed-commands)
                         (plist-get policy :denied-command-regexps))
                      (cons t "ok"))))
    (cond
     ((and denied-tools (member name denied-tools))
      (format "tool-denied:%s" name))
     ((and (equal name "Eval")
           (plist-get policy :headless)
           (not agent-shell-queue-runtime-gptel-allow-eval))
      "eval-disabled-headless")
     ((and allowed-tools (not (member name allowed-tools)))
      (format "tool-not-in-allowlist:%s" name))
     ((agent-shell-queue-runtime-gptel--unsafe-diff-p name args)
      "diff-path-invalid-or-outside-worktree")
     ((eq (plist-get verdict :decision) 'deny)
      (plist-get verdict :reason))
     ((not (car cmd-check))
      (cdr cmd-check))
     ((and (eq (plist-get verdict :decision) 'ask)
           (plist-get policy :headless))
      (plist-get verdict :reason)))))

(defun agent-shell-queue-runtime-gptel--pre-tool-check (call-info)
  "Buffer-local `gptel-pre-tool-call-functions' policy gate for CALL-INFO."
  (when-let* ((policy agent-shell-queue-runtime-gptel--policy))
    (let* ((name (plist-get call-info :name))
           (args (plist-get call-info :args)))
      (cond
       ;; Gateway tools enforce per-tool policy inside their own closures.
       ((agent-shell-queue-runtime-gptel--mcp-gateway-p name)
        (when (plist-get policy :headless) (list :confirm nil)))
       (t
        (let* ((cmd (or (map-elt args :command) (map-elt args 'command)))
               (action (list :kind (agent-shell-queue-runtime-gptel--tool-kind name)
                             :tool-name name
                             :title name
                             :paths (agent-shell-queue-runtime-gptel--extract-tool-paths
                                     name args)
                             :command (and (stringp cmd) cmd)))
               (verdict (agent-shell-queue-permissions-evaluate
                         (plist-get policy :profile)
                         action
                         :worktree (plist-get policy :worktree)
                         :sandbox-active (plist-get policy :sandbox-active)
                         :headless (plist-get policy :headless)))
               (deny-reason
                (agent-shell-queue-runtime-gptel--pre-tool-deny-reason
                 policy name args verdict)))
          (cond
           (deny-reason
            (let ((msg (format "Permission denied (%s): %s" deny-reason name)))
              (if (plist-get policy :stop-on-deny)
                  (list :stop t :stop-reason msg)
                (list :block msg))))
           ((plist-get policy :headless)
            (list :confirm nil))
           (t nil))))))))

(defun agent-shell-queue-runtime-gptel--filter-tools-for-policy
    (tools policy)
  "Filter TOOLS list to those permitted by POLICY plist."
  (let* ((profile (agent-shell-queue-permissions-get-profile
                   (plist-get policy :profile)))
         (deny-kinds (plist-get profile :deny-kinds))
         (allow-kinds (plist-get profile :allow-kinds))
         (allowed-tools (plist-get policy :allowed-tools))
         (denied-tools (plist-get policy :denied-tools)))
    (seq-filter
     (lambda (tool)
       (let* ((name (and (fboundp 'gptel-tool-name) (gptel-tool-name tool)))
              (mcp-gateway-p (agent-shell-queue-runtime-gptel--mcp-gateway-p name))
              (kind (agent-shell-queue-runtime-gptel--tool-kind name)))
         (and (not (and denied-tools (member name denied-tools)))
              (not (and (equal name "Eval")
                        (plist-get policy :headless)
                        (not agent-shell-queue-runtime-gptel-allow-eval)))
              (or mcp-gateway-p
                  (and (or (null allowed-tools)
                           (member name allowed-tools))
                       (not (member kind deny-kinds))
                       (or (null allow-kinds)
                           (member kind allow-kinds)))))))
     tools)))

(defun agent-shell-queue-runtime-gptel--apply-policy (buf profile &optional spec)
  "Apply permission PROFILE and optional SPEC plist to BUF."
  (when (buffer-live-p buf)
    (let* ((resolved (agent-shell-queue-permissions-get-profile profile))
           (policy (list :profile (or resolved profile)
                         :profile-name (if (symbolp profile) profile nil)
                         :worktree (or (plist-get spec :worktree)
                                       (buffer-local-value 'default-directory buf))
                         :sandbox-active (plist-get spec :sandbox-active)
                         :headless (if (plist-member spec :headless)
                                       (plist-get spec :headless)
                                     (buffer-local-value
                                      'agent-shell-queue-runtime-gptel--headless-p
                                      buf))
                         :allowed-tools (plist-get spec :allowed-tools)
                         :denied-tools (plist-get spec :denied-tools)
                         :allowed-commands (plist-get spec :allowed-commands)
                         :denied-command-regexps
                         (plist-get spec :denied-command-regexps)
                         :stop-on-deny (plist-get spec :stop-on-deny))))
      (unless resolved
        (user-error "Unknown permission profile: %S" profile))
      (with-current-buffer buf
        (setq-local agent-shell-queue-runtime-gptel--policy policy)
        (add-hook 'gptel-pre-tool-call-functions
                  #'agent-shell-queue-runtime-gptel--pre-tool-check nil t)
        (when (boundp 'gptel-tools)
          (setq-local gptel-tools
                      (agent-shell-queue-runtime-gptel--filter-tools-for-policy
                       gptel-tools policy)))
        (setq-local gptel-confirm-tool-calls nil))
      policy)))

;;; Metadata, Usage Normalization, and Configuration

(defun agent-shell-queue-runtime-gptel--model-has-metadata-p (model)
  "Return non-nil when symbol MODEL carries context or cost plist keys."
  (and (symbolp model)
       (let ((plist (symbol-plist model)))
         (or (plist-member plist :context-window)
             (plist-member plist :input-cost)
             (plist-member plist :output-cost)))))

(defun agent-shell-queue-runtime-gptel--model-plist ()
  "Return metadata plist for buffer-local `gptel-model' on `gptel-backend'."
  (cond
   ((and (boundp 'gptel-model)
         (agent-shell-queue-runtime-gptel--model-has-metadata-p gptel-model))
    (symbol-plist gptel-model))
   ((and (boundp 'gptel-backend) gptel-backend
         (boundp 'gptel-model) gptel-model
         (fboundp 'gptel-backend-models))
    (let* ((models (gptel-backend-models gptel-backend))
           (target (if (fboundp 'gptel--model-name)
                       (gptel--model-name gptel-model)
                     (format "%s" gptel-model)))
           (entry (seq-find
                   (lambda (m)
                     (equal (if (consp m)
                                (format "%s" (car m))
                              (format "%s" m))
                            target))
                   models)))
      (cond
       ((consp entry) (cdr entry))
       ((symbolp entry) (symbol-plist entry)))))))

(defun agent-shell-queue-runtime-gptel--usage (buf)
  "Return normalized token and cost usage plist for `gptel-agent' BUF."
  (if (not (buffer-live-p buf))
      (list :runtime 'gptel-agent :input-tokens 0 :output-tokens 0
            :thought-tokens 0 :cached-read-tokens 0 :cache-write-tokens 0
            :total-tokens 0 :context-used 0 :context-size 0
            :context-percent 0.0 :cost-usd 0.0 :cost-currency "USD")
    (with-current-buffer buf
      (let* ((raw (and (boundp 'gptel--token-usage)
                       (or (cadr gptel--token-usage)
                           (car gptel--token-usage))))
             (input (or (plist-get raw :input) 0))
             (output (or (plist-get raw :output) 0))
             (cached (or (plist-get raw :cached) 0))
             (cache-write (or (plist-get raw :cache) 0))
             (total (+ input output))
             (meta (agent-shell-queue-runtime-gptel--model-plist))
             (ctx-k (or (plist-get meta :context-window) 0))
             (ctx-size (round (* ctx-k 1000)))
             (ctx-used (+ input cached cache-write))
             (ctx-pct (if (> ctx-size 0)
                          (/ (* 100.0 ctx-used) ctx-size)
                        0.0))
             (in-cost (or (plist-get meta :input-cost) 0.0))
             (out-cost (or (plist-get meta :output-cost) 0.0))
             (cost (+ (* (/ input 1000000.0) in-cost)
                      (* (/ output 1000000.0) out-cost))))
        (list :runtime 'gptel-agent
              :input-tokens input
              :output-tokens output
              :thought-tokens 0
              :cached-read-tokens cached
              :cache-write-tokens cache-write
              :total-tokens total
              :context-used ctx-used
              :context-size ctx-size
              :context-percent ctx-pct
              :cost-usd cost
              :cost-currency "USD")))))

(defun agent-shell-queue-runtime-gptel--session-info (buf)
  "Return normalized session metadata plist for `gptel-agent' BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let* ((backend-name (when (and (boundp 'gptel-backend) gptel-backend
                                      (fboundp 'gptel-backend-name))
                             (gptel-backend-name gptel-backend)))
             (model-name (when (and (boundp 'gptel-model) gptel-model)
                           (if (fboundp 'gptel--model-name)
                               (gptel--model-name gptel-model)
                             (format "%s" gptel-model))))
             (tpath agent-shell-queue-runtime-gptel--transcript-path))
        (list :runtime 'gptel-agent
              :buffer-name (buffer-name buf)
              :provider backend-name
              :backend backend-name
              :model model-name
              :preset (or agent-shell-queue-runtime-gptel--preset-name
                          (and (boundp 'gptel--preset) gptel--preset))
              :task-profile agent-shell-queue-runtime-gptel--task-profile
              :cwd default-directory
              :title (buffer-name buf)
              :session-id agent-shell-queue-runtime-gptel--session-id
              :transcript-path tpath
              :supports-fork t
              :supports-steer t
              :supports-resume (and tpath t))))))

(defun agent-shell-queue-runtime-gptel--apply-preset-local (preset)
  "Apply PRESET buffer-locally using `gptel--apply-preset'."
  (when (and preset (fboundp 'gptel--apply-preset))
    (when (or (not (fboundp 'gptel-get-preset))
              (gptel-get-preset preset))
      (gptel--apply-preset
       preset (lambda (sym val) (set (make-local-variable sym) val)))
      (setq-local agent-shell-queue-runtime-gptel--preset-name preset)
      t)))

(defun agent-shell-queue-runtime-gptel--configure (buf spec)
  "Apply model, backend, preset, or prompt overrides from SPEC to BUF."
  (if (not (buffer-live-p buf))
      (list :ok nil :applied nil :errors (list "Buffer is not live"))
    (let (applied errors)
      (with-current-buffer buf
        (when-let* ((preset (plist-get spec :preset)))
          (if (agent-shell-queue-runtime-gptel--apply-preset-local preset)
              (push (cons :preset preset) applied)
            (push (format "Unknown preset: %S" preset) errors)))
        (when-let* ((backend (plist-get spec :backend)))
          (let ((obj (if (stringp backend)
                         (and (fboundp 'gptel-get-backend)
                              (gptel-get-backend backend))
                       backend)))
            (if obj
                (progn
                  (setq-local gptel-backend obj)
                  (push (cons :backend backend) applied))
              (push (format "Unknown backend: %S" backend) errors))))
        (when-let* ((model-id (plist-get spec :model-id)))
          (setq-local gptel-model
                      (if (stringp model-id) (intern model-id) model-id))
          (push (cons :model-id model-id) applied))
        (when (plist-member spec :system)
          (setq-local gptel-system-prompt (plist-get spec :system))
          (push (cons :system (plist-get spec :system)) applied))
        (when (plist-member spec :max-tokens)
          (setq-local gptel-max-tokens (plist-get spec :max-tokens))
          (push (cons :max-tokens (plist-get spec :max-tokens)) applied))
        (when (plist-member spec :temperature)
          (setq-local gptel-temperature (plist-get spec :temperature))
          (push (cons :temperature (plist-get spec :temperature)) applied))
        (when (plist-member spec :stream)
          (setq-local gptel-stream (plist-get spec :stream))
          (push (cons :stream (plist-get spec :stream)) applied))
        (when-let* ((tp (plist-get spec :task-profile)))
          (setq-local agent-shell-queue-runtime-gptel--task-profile tp)
          (push (cons :task-profile tp) applied)))
      (list :ok (null errors)
            :applied (nreverse applied)
            :errors (nreverse errors)))))

;;; Subscriptions, Turns, Steering, Fork, and Clear/Compact

(defun agent-shell-queue-runtime-gptel--subscribe (buf event callback)
  "Subscribe CALLBACK to normalized EVENT on `gptel-agent' buffer BUF."
  (when (and (buffer-live-p buf) (functionp callback))
    (with-current-buffer buf
      (let ((handle (cl-incf agent-shell-queue-runtime-gptel--next-sub-id)))
        (push (cons handle (cons event callback))
              agent-shell-queue-runtime-gptel--subscribers)
        handle))))

(defun agent-shell-queue-runtime-gptel--unsubscribe (buf handle)
  "Remove subscription HANDLE from `gptel-agent' buffer BUF."
  (when (and (buffer-live-p buf) handle)
    (with-current-buffer buf
      (setq agent-shell-queue-runtime-gptel--subscribers
            (assq-delete-all handle
                             agent-shell-queue-runtime-gptel--subscribers)))
    t))

(defun agent-shell-queue-runtime-gptel--emit (buf event payload)
  "Deliver EVENT and PAYLOAD to matching subscribers on BUF."
  (when (buffer-live-p buf)
    (dolist (sub (copy-sequence
                  (buffer-local-value
                   'agent-shell-queue-runtime-gptel--subscribers buf)))
      (when (or (eq (cadr sub) event) (eq (cadr sub) t))
        (with-demoted-errors "gptel-agent subscriber error: %S"
          (funcall (cddr sub) payload))))))

(defun agent-shell-queue-runtime-gptel--start-position (start-token)
  "Normalize START-TOKEN (marker, integer, or nil) to a buffer position."
  (max (point-min)
       (cond
        ((markerp start-token) (marker-position start-token))
        ((integerp start-token) start-token)
        (t (point-min)))))

(defun agent-shell-queue-runtime-gptel--extract-response (buf start-token)
  "Extract `gptel' = `response' spans in BUF from START-TOKEN onward."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((pos (agent-shell-queue-runtime-gptel--start-position start-token))
            (end (point-max))
            chunks)
        (while (< pos end)
          (let ((prop (get-text-property pos 'gptel))
                (next (next-single-property-change pos 'gptel nil end)))
            (when (eq prop 'response)
              (push (buffer-substring-no-properties pos next) chunks))
            (setq pos next)))
        (apply #'concat (nreverse chunks))))))

(defun agent-shell-queue-runtime-gptel--terminal-status (fsm info)
  "Map FSM state and INFO plist to `done', `error', or `aborted'."
  (let ((state (and (fboundp 'gptel-fsm-state) (gptel-fsm-state fsm))))
    (cond
     ((eq state 'ABRT) 'aborted)
     ((or (eq state 'ERRS) (plist-get info :error)) 'error)
     (t 'done))))

(defun agent-shell-queue-runtime-gptel--submit (buf text &optional spec)
  "Submit prompt TEXT to `gptel-agent' BUF using `gptel-send--transitions'.
Returns starting buffer position integer for `extract-response'."
  (when (buffer-live-p buf)
    (unless (fboundp 'gptel-request)
      (require 'gptel))
    (with-current-buffer buf
      (goto-char (point-max))
      (let ((start-pos (point))
            (stream (if (and spec (plist-member spec :stream))
                        (plist-get spec :stream)
                      (and (boundp 'gptel-stream) gptel-stream)))
            (emitted nil))
        (when (and (stringp text) (not (string-empty-p text)))
          (insert text))
        (let* ((fsm (gptel-make-fsm :table gptel-send--transitions
                                    :handlers gptel-send--handlers))
               (on-done
                (lambda (info)
                  (unless emitted
                    (setq emitted t)
                    (let ((status (agent-shell-queue-runtime-gptel--terminal-status
                                   fsm info)))
                      (agent-shell-queue-runtime-gptel--emit
                       buf 'turn-complete
                       (list :event 'turn-complete
                             :runtime 'gptel-agent
                             :buffer buf
                             :status status
                             :start-pos start-pos
                             :response
                             (agent-shell-queue-runtime-gptel--extract-response
                              buf start-pos)
                             :error (plist-get info :error)
                             :usage
                             (agent-shell-queue-runtime-gptel--usage buf))))))))
          (gptel-request nil
            :stream stream
            :dry-run t
            :transforms (and (boundp 'gptel-prompt-transform-functions)
                             gptel-prompt-transform-functions)
            :fsm fsm)
          ;; Attach terminal listener and record FSM BEFORE transitioning so
          ;; synchronous DONE/ERRS/ABRT paths always emit turn-complete.
          (let ((info (gptel-fsm-info fsm)))
            (plist-put info :post (cons on-done (plist-get info :post)))
            (plist-put info :dry-run nil))
          (setq-local gptel--fsm-last fsm)
          (gptel--fsm-transition fsm)
          start-pos)))))

(defun agent-shell-queue-runtime-gptel--interrupt (buf &optional _force)
  "Cancel all active `gptel' requests and child processes owned by BUF."
  (when (buffer-live-p buf)
    (unwind-protect
        (dolist (entry (agent-shell-queue-runtime-gptel--request-entries buf))
          (let* ((fsm (cadr entry))
                 (info (gptel-fsm-info fsm))
                 (abort-fn (cddr entry)))
            (setq gptel--request-alist (delq entry gptel--request-alist))
            (with-demoted-errors "gptel-agent abort callback error: %S"
              (when-let* ((cb (plist-get info :callback))
                          ((functionp cb)))
                (funcall cb 'abort info)))
            (with-demoted-errors "gptel-agent abort-fn error: %S"
              (when (functionp abort-fn)
                (funcall abort-fn)))
            (with-demoted-errors "gptel-agent abort transition error: %S"
              (when (fboundp 'gptel--fsm-transition)
                (gptel--fsm-transition fsm 'ABRT)))))
      (agent-shell-queue-runtime-gptel--kill-child-procs buf))
    t))

(defun agent-shell-queue-runtime-gptel--append-steering (existing text)
  "Append steering message TEXT to EXISTING value."
  (cond
   ((null existing) text)
   ((listp existing) (append existing (list text)))
   (t (list existing text))))

(defun agent-shell-queue-runtime-gptel--steer (buf text)
  "Inject native mid-tool-loop steering TEXT into BUF's active FSM."
  (if (not (buffer-live-p buf))
      'unsupported
    (with-current-buffer buf
      (let* ((fsm (or (and (bound-and-true-p gptel--fsm-last)
                           (or (not (fboundp 'gptel--fsm-live-p))
                               (gptel--fsm-live-p gptel--fsm-last))
                           gptel--fsm-last)
                      (cadr (car (agent-shell-queue-runtime-gptel--request-entries
                                  buf)))))
             (info (and fsm (fboundp 'gptel-fsm-info) (gptel-fsm-info fsm))))
        (if (and fsm info)
            (let ((next (agent-shell-queue-runtime-gptel--append-steering
                         (plist-get info :steering-message) text)))
              (plist-put info :steering-message next)
              'steered)
          'unsupported)))))

(defun agent-shell-queue-runtime-gptel--clear-context (buf &optional spec)
  "Clear or compact context in `gptel-agent' buffer BUF per SPEC plist."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (if (eq (plist-get spec :mode) :compact)
          (when (fboundp 'gptel-agent-compact)
            (gptel-agent-compact (plist-get spec :extra)
                                 (plist-get spec :post-func)
                                 nil))
        (let ((inhibit-read-only t))
          (erase-buffer))
        (setq-local gptel--token-usage nil)
        (setq-local gptel--fsm-last nil)
        t))))

(defun agent-shell-queue-runtime-gptel--fork (src-buf spec)
  "Clone `gptel-agent' SRC-BUF using SPEC plist with text properties/locals."
  (when (buffer-live-p src-buf)
    (let* ((name (generate-new-buffer-name
                  (or (plist-get spec :buffer-name)
                      (format "%s<fork>" (buffer-name src-buf)))))
           (dst (generate-new-buffer name))
           (copy-vars '(default-directory
                        agent-shell-queue-runtime-id
                        agent-shell-queue-runtime-gptel--headless-p
                        agent-shell-queue-runtime-gptel--policy
                        agent-shell-queue-runtime-gptel--task-profile
                        agent-shell-queue-runtime-gptel--preset-name
                        gptel-backend
                        gptel-model
                        gptel-system-prompt
                        gptel-tools
                        gptel-use-tools
                        gptel-confirm-tool-calls
                        gptel-use-header-line
                        gptel-stream
                        gptel-temperature
                        gptel-max-tokens
                        gptel-pre-tool-call-functions
                        gptel--preset)))
      (with-current-buffer dst
        (let ((src-mode (buffer-local-value 'major-mode src-buf)))
          (cond
           ((and src-mode (not (eq src-mode 'fundamental-mode))
                 (fboundp src-mode))
            (delay-mode-hooks (funcall src-mode)))
           ((fboundp 'text-mode)
            (delay-mode-hooks (text-mode)))))
        (when (fboundp 'gptel-mode)
          (delay-mode-hooks (gptel-mode)))
        (insert-buffer-substring src-buf)
        (dolist (var copy-vars)
          (when (local-variable-p var src-buf)
            (set (make-local-variable var) (buffer-local-value var src-buf))))
        (when (bound-and-true-p agent-shell-queue-runtime-gptel--headless-p)
          (setq-local gptel-use-header-line nil)
          (setq-local header-line-format nil))
        (setq-local agent-shell-queue-runtime-gptel--session-id
                    (or (plist-get spec :item-id)
                        (plist-get spec :session-id)))
        (setq-local agent-shell-queue-runtime-gptel--child-procs nil)
        (setq-local agent-shell-queue-runtime-gptel--subscribers nil)
        (setq-local gptel--fsm-last nil)
        (when (local-variable-p 'gptel-tools dst)
          (setq-local gptel-tools
                      (agent-shell-queue-runtime-gptel--wrap-headless-tools
                       dst gptel-tools)))
        (add-hook 'kill-buffer-hook
                  #'agent-shell-queue-runtime-gptel--on-kill-buffer nil t))
      (when-let* ((profile (plist-get spec :permission-profile)))
        (let ((prev (buffer-local-value
                     'agent-shell-queue-runtime-gptel--policy src-buf)))
          (agent-shell-queue-runtime-gptel--apply-policy
           dst profile
           (list :worktree (or (plist-get spec :worktree)
                               (plist-get prev :worktree))
                 :sandbox-active (if (plist-member spec :sandbox-active)
                                     (plist-get spec :sandbox-active)
                                   (plist-get prev :sandbox-active))
                 :headless (if (plist-member spec :headless)
                               (plist-get spec :headless)
                             (plist-get prev :headless))
                 :allowed-tools (or (plist-get spec :allowed-tools)
                                    (plist-get prev :allowed-tools))
                 :denied-tools (or (plist-get spec :denied-tools)
                                   (plist-get prev :denied-tools))
                 :allowed-commands (or (plist-get spec :allowed-commands)
                                       (plist-get prev :allowed-commands))
                 :denied-command-regexps
                 (or (plist-get spec :denied-command-regexps)
                     (plist-get prev :denied-command-regexps))
                 :stop-on-deny (if (plist-member spec :stop-on-deny)
                                   (plist-get spec :stop-on-deny)
                                 (plist-get prev :stop-on-deny))))))
      dst)))

;;; Transcript Persistence and Restore

(defun agent-shell-queue-runtime-gptel-save-transcript (buf &optional path)
  "Persist BUF to PATH using `gptel--save-state' and return metadata plist."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let* ((raw-sid (or agent-shell-queue-runtime-gptel--session-id
                          (buffer-name buf)))
             (sid (replace-regexp-in-string "[^[:alnum:]_-]" "_" raw-sid))
             (target (or path
                         agent-shell-queue-runtime-gptel--transcript-path
                         (when agent-shell-queue-runtime-gptel-transcript-dir
                           (expand-file-name
                            (format "%s.org" sid)
                            agent-shell-queue-runtime-gptel-transcript-dir)))))
        (unless target
          (user-error "No transcript path configured for %s" (buffer-name buf)))
        (make-directory (file-name-directory target) t)
        (setq-local agent-shell-queue-runtime-gptel--transcript-path target)
        (let ((buffer-file-name (expand-file-name target)))
          (when (fboundp 'gptel--save-state)
            (gptel--save-state))
          (write-region (point-min) (point-max) buffer-file-name nil 'silent))
        (let ((info (agent-shell-queue-runtime-gptel--session-info buf)))
          (list :transcript-path (expand-file-name target)
                :backend (plist-get info :backend)
                :model (plist-get info :model)
                :preset (plist-get info :preset)))))))

(defun agent-shell-queue-runtime-gptel-restore-transcript
    (runtime-meta &optional spec)
  "Restore a headless `gptel-agent' buffer from RUNTIME-META and SPEC.
Loads into a fresh buffer with `enable-local-variables' restricted to
`:safe' and `enable-local-eval' disabled so agent-authored transcripts
cannot run arbitrary local code.  Defaults to `leaf-readonly' policy."
  (let ((path (plist-get runtime-meta :transcript-path)))
    (unless (and (stringp path) (file-readable-p path))
      (user-error "Transcript file is not readable: %S" path))
    (let* ((full (expand-file-name path))
           (enable-local-variables nil)
           (enable-local-eval nil)
           (buf (generate-new-buffer
                 (generate-new-buffer-name
                  (format "*gptel-agent:%s*"
                          (or (plist-get spec :item-id)
                              (plist-get spec :session-id)
                              (file-name-base full)))))))
      (with-current-buffer buf
        (insert-file-contents full)
        (setq-local buffer-file-name full)
        (set-buffer-modified-p nil)
        (set-auto-mode t)
        (when (and (fboundp 'gptel-mode) (not (bound-and-true-p gptel-mode)))
          (gptel-mode 1))
        ;; Never honor untrusted file-local preset/backend/tool vars.
        (setq-local agent-shell-queue-runtime-id 'gptel-agent)
        (setq-local agent-shell-queue-runtime-gptel--headless-p t)
        (setq-local agent-shell-queue-runtime-gptel--session-id
                    (or (plist-get spec :item-id)
                        (plist-get spec :session-id)
                        (plist-get runtime-meta :session-id)))
        (setq-local agent-shell-queue-runtime-gptel--transcript-path full)
        (setq-local agent-shell-queue-runtime-gptel--preset-name
                    (plist-get runtime-meta :preset))
        (setq-local gptel-confirm-tool-calls nil)
        (setq-local gptel-use-header-line nil)
        (setq-local header-line-format nil)
        (when (boundp 'gptel-tools)
          (setq-local gptel-tools
                      (agent-shell-queue-runtime-gptel--wrap-headless-tools
                       buf gptel-tools)))
        (add-hook 'kill-buffer-hook
                  #'agent-shell-queue-runtime-gptel--on-kill-buffer nil t))
      ;; Restore explicit trusted metadata before applying policy.
      (let ((restore-cfg (list :backend (plist-get runtime-meta :backend)
                               :model-id (plist-get runtime-meta :model)
                               :preset (plist-get runtime-meta :preset))))
        (agent-shell-queue-runtime-gptel--configure buf restore-cfg))
      (when spec
        (agent-shell-queue-runtime-gptel--configure buf spec))
      (agent-shell-queue-runtime-gptel--apply-policy
       buf (or (plist-get spec :permission-profile) 'leaf-readonly) spec)
      buf)))

;;; Headless Spawner

(defun agent-shell-queue-runtime-gptel--spawn-buffer (spec)
  "Create a non-interactive `gptel-mode' buffer for spawn SPEC."
  (unless (fboundp 'gptel)
    (require 'gptel))
  (let* ((dir (expand-file-name (or (plist-get spec :dir) default-directory)))
         (item-id (or (plist-get spec :item-id)
                      (plist-get spec :session-id)))
         (raw-name (or (plist-get spec :buffer-name)
                       (format "*gptel-agent:%s*"
                               (or item-id
                                   (file-name-nondirectory
                                    (directory-file-name dir))))))
         (buf-name (generate-new-buffer-name raw-name))
         (buf (gptel buf-name nil nil nil)))
    (with-current-buffer buf
      (setq-local default-directory (file-name-as-directory dir)))
    buf))

(defun agent-shell-queue-runtime-gptel--resolve-mcp-enabled (spec task-spec role)
  "Resolve whether MCP tools should be enabled from SPEC, TASK-SPEC, and ROLE."
  (cond
   ((plist-member spec :mcp-enabled) (plist-get spec :mcp-enabled))
   ((plist-member task-spec :mcp-enabled) (plist-get task-spec :mcp-enabled))
   (role t)
   (t nil)))

(defun agent-shell-queue-runtime-gptel--attach-mcp (buf spec task-spec profile role)
  "Attach scoped/gated MCP tools to BUF per SPEC, TASK-SPEC, PROFILE, and ROLE."
  (when (fboundp 'mcpkit-gptel-setup-session)
    (let ((eff-role (or role (and profile
                                  (plist-get
                                   (agent-shell-queue-permissions-get-profile
                                    profile)
                                   :mcp-role))))
          (gated-opts (when (or (plist-member spec :mcp-gated)
                                (plist-member task-spec :mcp-gated))
                        (list :gated (if (plist-member spec :mcp-gated)
                                         (plist-get spec :mcp-gated)
                                       (plist-get task-spec :mcp-gated))))))
      (apply #'mcpkit-gptel-setup-session
             buf
             :role eff-role
             :allowed-tools (plist-get spec :mcp-allowed-tools)
             :denied-tools (plist-get spec :mcp-denied-tools)
             (append (when (plist-member spec :mcp-services)
                       (list :services (plist-get spec :mcp-services)))
                     gated-opts)))))

(defun agent-shell-queue-runtime-gptel--spawn (spec)
  "Spawn and configure a headless `gptel-agent' session from SPEC plist."
  (let* ((task-profile (plist-get spec :task-profile))
         (task-spec (and task-profile
                         (agent-shell-queue-runtime-gptel-get-task-profile
                          task-profile)))
         (headless (if (plist-member spec :headless)
                       (plist-get spec :headless)
                     t))
         (preset (or (plist-get spec :preset)
                     agent-shell-queue-runtime-gptel-default-preset))
         (profile (or (plist-get spec :permission-profile)
                      (plist-get task-spec :permission-profile)))
         (role (plist-get spec :role))
         (mcp-enabled (agent-shell-queue-runtime-gptel--resolve-mcp-enabled
                       spec task-spec role))
         (buf (agent-shell-queue-runtime-gptel--spawn-buffer spec)))
    (agent-shell-queue-runtime-gptel-ensure-presets)
    (with-current-buffer buf
      (setq-local agent-shell-queue-runtime-id 'gptel-agent)
      (setq-local agent-shell-queue-runtime-gptel--headless-p headless)
      (setq-local agent-shell-queue-runtime-gptel--session-id
                  (or (plist-get spec :item-id)
                      (plist-get spec :session-id)))
      (setq-local agent-shell-queue-runtime-gptel--task-profile task-profile)
      (setq-local agent-shell-queue-runtime-gptel--transcript-path
                  (plist-get spec :transcript-path))
      (agent-shell-queue-runtime-gptel--apply-preset-local preset)
      (add-hook 'kill-buffer-hook
                #'agent-shell-queue-runtime-gptel--on-kill-buffer nil t))
    ;; Apply task defaults, then explicit caller overrides (preset already applied).
    (when task-spec
      (agent-shell-queue-runtime-gptel--configure buf task-spec))
    (let ((cfg-spec (copy-sequence spec)))
      (cl-remf cfg-spec :preset)
      (agent-shell-queue-runtime-gptel--configure buf cfg-spec))
    ;; Ensure headless buffers never prompt interactively or show header lines.
    (with-current-buffer buf
      (setq-local gptel-confirm-tool-calls nil)
      (when headless
        (setq-local gptel-use-header-line nil)
        (setq-local header-line-format nil)))
    ;; Optionally attach scoped/gated MCP tools.
    (when mcp-enabled
      (agent-shell-queue-runtime-gptel--attach-mcp
       buf spec task-spec profile role))
    ;; Wrap interactive tools for headless safety.
    (when headless
      (with-current-buffer buf
        (when (boundp 'gptel-tools)
          (setq-local gptel-tools
                      (agent-shell-queue-runtime-gptel--wrap-headless-tools
                       buf gptel-tools)))))
    ;; Enforce permission and task-profile tool allowlists deterministically.
    ;; Headless sessions always receive at least `leaf-readonly' so `Eval'
    ;; and mutating tools cannot run ungated.
    (when (or headless profile (plist-get spec :allowed-tools)
              (plist-get task-spec :tools)
              (plist-get task-spec :allowed-commands))
      (agent-shell-queue-runtime-gptel--apply-policy
       buf (or profile (if headless 'leaf-readonly 'leaf-worktree))
       (list :worktree (buffer-local-value 'default-directory buf)
             :sandbox-active (plist-get spec :sandbox-active)
             :headless headless
             :allowed-tools (or (plist-get spec :allowed-tools)
                                (plist-get task-spec :tools))
             :denied-tools (or (plist-get spec :denied-tools)
                               (plist-get task-spec :denied-tools))
             :allowed-commands (or (plist-get spec :allowed-commands)
                                   (plist-get task-spec :allowed-commands))
             :denied-command-regexps
             (or (plist-get spec :denied-command-regexps)
                 (plist-get task-spec :denied-command-regexps))
             :stop-on-deny (plist-get spec :stop-on-deny))))
    buf))

(defun agent-shell-queue-runtime-gptel--kill-session (buf)
  "Abort active work and kill `gptel-agent' session buffer BUF."
  (when (buffer-live-p buf)
    (agent-shell-queue-runtime-gptel--interrupt buf t)
    (kill-buffer buf)))

;;; Runtime Struct Constructor and Registration

(defun agent-shell-queue-runtime-gptel-make ()
  "Construct the `gptel-agent' `agent-shell-queue-runtime' struct."
  (agent-shell-queue-runtime-create
   :id 'gptel-agent
   :buffer-p #'agent-shell-queue-runtime-gptel--buffer-p
   :list-buffers #'agent-shell-queue-runtime-gptel--list-buffers
   :session-info #'agent-shell-queue-runtime-gptel--session-info
   :busy-p #'agent-shell-queue-runtime-gptel--busy-p
   :fresh-p #'agent-shell-queue-runtime-gptel--fresh-p
   :mode-blocked-p (lambda (_buf _modes) nil)
   :spawn #'agent-shell-queue-runtime-gptel--spawn
   :fork #'agent-shell-queue-runtime-gptel--fork
   :submit #'agent-shell-queue-runtime-gptel--submit
   :subscribe #'agent-shell-queue-runtime-gptel--subscribe
   :unsubscribe #'agent-shell-queue-runtime-gptel--unsubscribe
   :extract-response #'agent-shell-queue-runtime-gptel--extract-response
   :interrupt #'agent-shell-queue-runtime-gptel--interrupt
   :steer #'agent-shell-queue-runtime-gptel--steer
   :clear-context #'agent-shell-queue-runtime-gptel--clear-context
   :usage #'agent-shell-queue-runtime-gptel--usage
   :configure #'agent-shell-queue-runtime-gptel--configure
   :apply-policy #'agent-shell-queue-runtime-gptel--apply-policy
   :kill-session #'agent-shell-queue-runtime-gptel--kill-session))

;;;###autoload
(defun agent-shell-queue-runtime-gptel-register ()
  "Register the `gptel-agent' backend with `agent-shell-queue-runtime'."
  (agent-shell-queue-register-runtime
   (agent-shell-queue-runtime-gptel-make)))

(provide 'agent-shell-queue-runtime-gptel)
;;; agent-shell-queue-runtime-gptel.el ends here
