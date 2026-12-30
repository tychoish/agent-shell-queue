;;; agent-shell-queue-permissions.el --- Permission profiles and gating -*- lexical-binding: t; -*-

;;; Commentary:
;; Declarative least-privilege permission profiles (`front-desk',
;; `orchestrator', `leaf-readonly', `leaf-worktree', `leaf-sandboxed'),
;; runtime-agnostic action evaluation (reusable by `gptel-agent' pre-tool
;; hooks), buffer-aware ACP permission responder dispatching, incoming
;; `fs/*' path-resolver guards, and per-spawn CLI/MCP config wrapping.
;;
;; Load-time pure: installs no global responder until
;; `agent-shell-queue-permissions-install-responder' is called.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function agent-shell--make-acp-client "agent-shell" (&rest args))

(defvar agent-shell-permission-responder-function)
(defvar agent-shell-text-file-capabilities)
(defvar agent-shell-path-resolver-function)
(defvar agent-shell-command-prefix)
(defvar mcpkit-agent-shell-role)
(defvar mcpkit-agent-shell-token)

;;; Customization and Profiles

(defcustom agent-shell-queue-permissions-denied-command-regexps
  '("\\bgit[[:space:]]+push[[:space:]]+\\(?:--force\\|-f\\)\\b"
    "\\bgit[[:space:]]+reset[[:space:]]+--hard\\b"
    "\\brm[[:space:]]+-[a-zA-Z]*r[a-zA-Z]*f[a-zA-Z]*[[:space:]]+\\(?:/\\|~\\)\\(?:[[:space:]]\\|$\\)"
    "\\brm[[:space:]]+-[a-zA-Z]*f[a-zA-Z]*r[a-zA-Z]*[[:space:]]+\\(?:/\\|~\\)\\(?:[[:space:]]\\|$\\)")
  "Regexps matching destructive shell commands rejected in worktree profiles."
  :type '(repeat regexp)
  :group 'agent-shell-queue)

(defcustom agent-shell-queue-permissions-cli-restriction-alist
  '((claude-code :flags ("--allowedTools" "Read,Glob,Grep,WebFetch,WebSearch"))
    (codex :flags ("--sandbox" "read-only"))
    (gemini-cli :flags ("--approval-mode" "plan"))
    (opencode :flags ("--mode" "plan")))
  "Alist mapping agent `:identifier' symbols to read-only CLI launch overrides."
  :type '(alist :key-type symbol :value-type plist)
  :group 'agent-shell-queue)

(defconst agent-shell-queue-permissions-profiles
  '((front-desk
     :description "Human-facing read-only shell with fleet steering MCP tools."
     :allow-kinds ("read" "search" "think" "fetch")
     :deny-kinds ("edit" "delete" "move" "execute")
     :allow-text-file-write nil
     :session-mode-id "plan"
     :mcp-role front-desk
     :require-cli-restriction t)
    (orchestrator
     :description "Distribute-only coordinator with no edits or shell exec."
     :allow-kinds ("read" "search" "think")
     :deny-kinds ("edit" "delete" "move" "execute" "fetch")
     :allow-text-file-write nil
     :session-mode-id "plan"
     :mcp-role orchestrator
     :require-cli-restriction t)
    (leaf-readonly
     :description "Read-only leaf session for research or code review."
     :allow-kinds ("read" "search" "think" "fetch")
     :deny-kinds ("edit" "delete" "move" "execute")
     :allow-text-file-write nil
     :session-mode-id "plan"
     :mcp-role leaf-readonly
     :require-cli-restriction t)
    (leaf-worktree
     :description "Worktree-bounded leaf rejecting outside-tree writes."
     :allow-kinds ("read" "search" "think" "fetch"
                   "edit" "delete" "move" "execute")
     :deny-kinds ()
     :worktree-only t
     :allow-text-file-write t
     :mcp-role leaf
     :require-cli-restriction nil)
    (leaf-sandboxed
     :description "Auto-approved leaf allowed only inside active OS sandbox."
     :allow-kinds ("read" "search" "think" "fetch"
                   "edit" "delete" "move" "execute")
     :deny-kinds ()
     :allow-text-file-write t
     :require-sandbox t
     :sandboxes (bubblewrap devcontainer)
     :mcp-role leaf
     :require-cli-restriction nil))
  "Built-in named permission profile specifications.")

(defvar-local agent-shell-queue-permissions--buffer-policy nil
  "Buffer-local plist (:profile :worktree :sandbox-active :headless).")

(defvar agent-shell-queue-permissions--by-buffer (make-hash-table :test #'eq)
  "Fallback map of live buffer to active policy plist for ACP callbacks.")

(defvar agent-shell-queue-permissions--saved-responder nil
  "Previous `agent-shell-permission-responder-function' saved on install.")

(defvar agent-shell-queue-permissions--installed-p nil
  "Non-nil while `agent-shell-queue-permissions-acp-responder' is installed.")

;;; Profile Resolution and Path Checks

(defun agent-shell-queue-permissions-get-profile (profile-or-name)
  "Return policy plist for PROFILE-OR-NAME (symbol, string, or plist)."
  (cond
   ((and (listp profile-or-name) (keywordp (car profile-or-name)))
    profile-or-name)
   ((symbolp profile-or-name)
    (cdr (assq profile-or-name agent-shell-queue-permissions-profiles)))
   ((stringp profile-or-name)
    (cdr (assq (intern profile-or-name)
               agent-shell-queue-permissions-profiles)))))

(defun agent-shell-queue-permissions--path-traversal-p (path)
  "Return non-nil if PATH contains a `..' traversal segment."
  (and (stringp path)
       (string-match-p "\\(?:^\\|/\\)\\.\\.$\\|\\(?:^\\|/\\)\\.\\./" path)))

(defun agent-shell-queue-permissions--path-within-p (path worktree)
  "Return non-nil when PATH resolves strictly inside canonical WORKTREE."
  (when (and (stringp path)
             (not (string-empty-p path))
             (stringp worktree)
             (not (string-empty-p worktree))
             (not (agent-shell-queue-permissions--path-traversal-p path)))
    (let* ((root (file-name-as-directory
                  (file-truename (expand-file-name worktree))))
           (expanded (if (file-name-absolute-p path)
                         (expand-file-name path)
                       (expand-file-name path root)))
           (real (file-truename expanded)))
      (or (equal (directory-file-name real) (directory-file-name root))
          (string-prefix-p root real)))))

(defun agent-shell-queue-permissions--destructive-command-p (command)
  "Return non-nil when COMMAND matches a denied destructive command pattern."
  (and (stringp command)
       (seq-some (lambda (rx) (string-match-p rx command))
                 agent-shell-queue-permissions-denied-command-regexps)))

;;; Runtime-Agnostic Action Evaluator

(defun agent-shell-queue-permissions--normalize-kind (kind)
  "Normalize action KIND symbol or string to lowercase string, or nil."
  (cond
   ((stringp kind) (downcase kind))
   ((symbolp kind) (and kind (downcase (symbol-name kind))))))

(defun agent-shell-queue-permissions--check-worktree-paths
    (kind paths worktree)
  "Validate PATHS for KIND against WORKTREE; return denial reason or nil."
  (let ((mutating-p (member kind '("edit" "delete" "move")))
        (outside (seq-find (lambda (p)
                             (not (agent-shell-queue-permissions--path-within-p
                                   p worktree)))
                           paths)))
    (cond
     ((null worktree) "worktree-not-configured")
     ((and mutating-p (null paths)) "mutating-action-missing-paths")
     (outside (format "path-outside-worktree:%s" outside)))))

(cl-defun agent-shell-queue-permissions-evaluate
    (profile-or-name action &key worktree sandbox-active headless)
  "Evaluate ACTION plist against PROFILE-OR-NAME without runtime coupling.
ACTION supports keys `:kind', `:title', `:paths', `:command', and `:tool-name'.
Returns plist (:decision `allow'|`deny'|`ask' :reason STR)."
  (let* ((profile (agent-shell-queue-permissions-get-profile profile-or-name))
         (kind (agent-shell-queue-permissions--normalize-kind
                (plist-get action :kind)))
         (paths (plist-get action :paths))
         (command (plist-get action :command))
         (deny-kinds (plist-get profile :deny-kinds))
         (allow-kinds (plist-get profile :allow-kinds)))
    (cond
     ((null profile)
      (list :decision 'deny :reason "unknown-permission-profile"))
     ((and (plist-get profile :require-sandbox) (not sandbox-active))
      (list :decision 'deny :reason "sandbox-not-active"))
     ((and kind (member kind deny-kinds))
      (list :decision 'deny :reason (format "kind-denied:%s" kind)))
     ((agent-shell-queue-permissions--destructive-command-p command)
      (list :decision 'deny :reason "destructive-command-denied"))
     ((and (plist-get profile :worktree-only)
           (let ((why (agent-shell-queue-permissions--check-worktree-paths
                       kind paths worktree)))
             why))
      (list :decision 'deny
            :reason (agent-shell-queue-permissions--check-worktree-paths
                     kind paths worktree)))
     ((and kind (member kind allow-kinds))
      (list :decision 'allow :reason (format "kind-allowed:%s" kind)))
     (headless
      (list :decision 'deny :reason (format "unlisted-kind-headless:%s" (or kind "nil"))))
     (t
      (list :decision 'ask :reason (format "unlisted-kind:%s" (or kind "nil")))))))

;;; ACP Payload Extraction and Responder

(defun agent-shell-queue-permissions--extract-paths (tool-call)
  "Extract candidate file paths from ACP TOOL-CALL alist."
  (let* ((locations (map-elt tool-call :locations))
         (diffs (map-elt tool-call :diffs))
         (raw-input (map-elt tool-call :raw-input))
         (loc-paths (seq-keep (lambda (loc) (map-elt loc 'path)) locations))
         (diff-paths (seq-keep (lambda (d) (map-elt d :file)) diffs))
         (raw-paths (delq nil
                          (list (map-elt raw-input 'file_path)
                                (map-elt raw-input 'path)
                                (map-elt raw-input :file_path)
                                (map-elt raw-input :path)))))
    (seq-uniq (append loc-paths diff-paths raw-paths))))

(defun agent-shell-queue-permissions--action-from-acp (permission)
  "Normalize ACP PERMISSION alist into an evaluator action plist."
  (let* ((tool-call (map-elt permission :tool-call))
         (raw-input (map-elt tool-call :raw-input))
         (command (or (map-elt tool-call :command)
                      (map-elt raw-input 'command)
                      (map-elt raw-input :command))))
    (list :kind (map-elt tool-call :kind)
          :title (map-elt tool-call :title)
          :paths (agent-shell-queue-permissions--extract-paths tool-call)
          :command (and (stringp command) command))))

(defun agent-shell-queue-permissions--pick-option (options kinds)
  "Return the first option in OPTIONS matching a kind in KINDS."
  (seq-some (lambda (kind)
              (seq-find (lambda (opt) (equal (map-elt opt :kind) kind))
                        options))
            kinds))

(defun agent-shell-queue-permissions--active-policy ()
  "Return active policy plist for current buffer, or nil."
  (or agent-shell-queue-permissions--buffer-policy
      (map-elt agent-shell-queue-permissions--by-buffer (current-buffer))))

(defun agent-shell-queue-permissions-acp-responder (permission)
  "Handle ACP PERMISSION request using the buffer's active permission profile.
Prefers `reject_once' on denial (since `agent-shell' drops `reject_always').
Returns non-nil when handled."
  (if-let* ((policy (agent-shell-queue-permissions--active-policy)))
      (let* ((action (agent-shell-queue-permissions--action-from-acp permission))
             (verdict (agent-shell-queue-permissions-evaluate
                       (plist-get policy :profile)
                       action
                       :worktree (plist-get policy :worktree)
                       :sandbox-active (plist-get policy :sandbox-active)
                       :headless (plist-get policy :headless)))
             (decision (plist-get verdict :decision))
             (options (map-elt permission :options))
             (respond (map-elt permission :respond)))
        (pcase decision
          ('allow
           (when-let* ((choice (agent-shell-queue-permissions--pick-option
                                options '("allow_once" "allow_always"))))
             (funcall respond (map-elt choice :option-id))
             t))
          ('deny
           (when-let* ((choice (agent-shell-queue-permissions--pick-option
                                options '("reject_once" "reject_always"))))
             (funcall respond (map-elt choice :option-id))
             t))
          (_
           (when (functionp agent-shell-queue-permissions--saved-responder)
             (funcall agent-shell-queue-permissions--saved-responder
                      permission)))))
    (when (functionp agent-shell-queue-permissions--saved-responder)
      (funcall agent-shell-queue-permissions--saved-responder permission))))

(defun agent-shell-queue-permissions-install-responder ()
  "Install `agent-shell-queue-permissions-acp-responder' globally."
  (unless agent-shell-queue-permissions--installed-p
    (setq agent-shell-queue-permissions--saved-responder
          (and (boundp 'agent-shell-permission-responder-function)
               agent-shell-permission-responder-function))
    (setq agent-shell-permission-responder-function
          #'agent-shell-queue-permissions-acp-responder)
    (setq agent-shell-queue-permissions--installed-p t))
  t)

(defun agent-shell-queue-permissions-uninstall-responder ()
  "Restore the previous `agent-shell-permission-responder-function'."
  (when agent-shell-queue-permissions--installed-p
    (setq agent-shell-permission-responder-function
          agent-shell-queue-permissions--saved-responder)
    (setq agent-shell-queue-permissions--saved-responder nil)
    (setq agent-shell-queue-permissions--installed-p nil))
  t)

;;; Buffer Application, Path Resolver Guard, and Config Wrapping

(defun agent-shell-queue-permissions--cleanup-buffer ()
  "Remove current buffer entry from the fallback policy table."
  (map-delete agent-shell-queue-permissions--by-buffer (current-buffer)))

(defun agent-shell-queue-permissions--make-path-resolver (profile worktree)
  "Build `agent-shell-path-resolver-function' enforcing PROFILE on WORKTREE."
  (lambda (path)
    (when (and (plist-get profile :worktree-only)
               (not (agent-shell-queue-permissions--path-within-p path worktree)))
      (error "Permission denied: path %s is outside worktree %s" path worktree))
    path))

(cl-defun agent-shell-queue-permissions-apply-buffer
    (buf profile-or-name &key worktree sandbox-active headless mcp-role mcp-token)
  "Apply permission PROFILE-OR-NAME and guards buffer-locally on BUF."
  (let ((profile (agent-shell-queue-permissions-get-profile profile-or-name)))
    (unless profile
      (user-error "Unknown permission profile: %S" profile-or-name))
    (let ((policy (list :profile profile
                        :profile-name (if (symbolp profile-or-name)
                                          profile-or-name
                                        (plist-get profile :name))
                        :worktree worktree
                        :sandbox-active sandbox-active
                        :headless headless)))
      (with-current-buffer buf
        (setq-local agent-shell-queue-permissions--buffer-policy policy)
        (setf (map-elt agent-shell-queue-permissions--by-buffer buf) policy)
        (add-hook 'kill-buffer-hook
                  #'agent-shell-queue-permissions--cleanup-buffer nil t)
        (unless (plist-get profile :allow-text-file-write)
          (setq-local agent-shell-text-file-capabilities nil))
        (when (plist-get profile :worktree-only)
          (setq-local agent-shell-path-resolver-function
                      (agent-shell-queue-permissions--make-path-resolver
                       profile worktree)))
        (let ((eff-role (or mcp-role (plist-get profile :mcp-role))))
          (when eff-role
            (setq-local mcpkit-agent-shell-role eff-role)))
        (when mcp-token
          (setq-local mcpkit-agent-shell-token mcp-token)))
      policy)))

(cl-defun agent-shell-queue-permissions-wrap-agent-config
    (config profile-or-name &key worktree mcp-url mcp-headers sandbox-cmd)
  "Return a derived agent CONFIG alist enforcing PROFILE-OR-NAME.
Never mutates CONFIG in place.  Injects `:default-session-mode-id', optional
`:mcp-servers', and wraps `:client-maker' with CLI restriction flags or
SANDBOX-CMD."
  (let ((profile (agent-shell-queue-permissions-get-profile profile-or-name)))
    (unless profile
      (user-error "Unknown permission profile: %S" profile-or-name))
    (let* ((derived (copy-alist config))
           (ident (map-elt config :identifier))
           (mode-id (plist-get profile :session-mode-id))
           (orig-maker (map-elt config :client-maker))
           (cli-spec (cdr (assq ident
                                agent-shell-queue-permissions-cli-restriction-alist)))
           (extra-flags (and (plist-get profile :require-cli-restriction)
                             (plist-get cli-spec :flags)))
           (prefix (or sandbox-cmd
                       (and (plist-get profile :require-sandbox)
                            worktree
                            (executable-find "bwrap")
                            (list "bwrap" "--ro-bind" "/" "/"
                                  "--bind" (expand-file-name worktree)
                                  (expand-file-name worktree)
                                  "--dev" "/dev" "--proc" "/proc"
                                  "--unshare-all" "--share-net" "--")))))
      (when mode-id
        (setf (map-elt derived :default-session-mode-id)
              (lambda () mode-id)))
      (when mcp-url
        (setf (map-elt derived :mcp-servers)
              (list `((name . "emacs")
                      (type . "http")
                      (url . ,mcp-url)
                      (headers . ,(or mcp-headers ()))))))
      (when (and orig-maker (or extra-flags prefix))
        (setf (map-elt derived :client-maker)
              (lambda (buffer)
                (let ((agent-shell-command-prefix
                       (append prefix
                               (and (boundp 'agent-shell-command-prefix)
                                    (if (functionp agent-shell-command-prefix)
                                        (funcall agent-shell-command-prefix buffer)
                                      agent-shell-command-prefix)))))
                  (if extra-flags
                      (let ((client (funcall orig-maker buffer)))
                        (if (listp client)
                            (plist-put
                             (copy-sequence client)
                             :command-params
                             (append (plist-get client :command-params)
                                     extra-flags))
                          client))
                    (funcall orig-maker buffer))))))
      derived)))

(cl-defun agent-shell-queue-permissions-preflight
    (config profile-or-name &key worktree sandbox-cmd)
  "Validate that CONFIG can enforce PROFILE-OR-NAME before spawning.
Returns plist (:ok BOOL :reason STR)."
  (let* ((profile (agent-shell-queue-permissions-get-profile profile-or-name))
         (ident (map-elt config :identifier)))
    (cond
     ((null profile)
      (list :ok nil :reason "unknown-permission-profile"))
     ((and (plist-get profile :require-cli-restriction)
           (not (assq ident
                      agent-shell-queue-permissions-cli-restriction-alist)))
      (list :ok nil
            :reason (format "no-cli-restriction-for-provider:%S" ident)))
     ((and (plist-get profile :worktree-only)
           (not (and (stringp worktree) (not (string-empty-p worktree)))))
      (list :ok nil :reason "worktree-required"))
     ((and (plist-get profile :require-sandbox)
           (not (or sandbox-cmd
                    (executable-find "bwrap")
                    (and worktree
                         (file-exists-p
                          (expand-file-name ".devcontainer/devcontainer.json"
                                            worktree))))))
      (list :ok nil :reason "sandbox-unavailable"))
     (t
      (list :ok t :reason "ok")))))

(provide 'agent-shell-queue-permissions)
;;; agent-shell-queue-permissions.el ends here