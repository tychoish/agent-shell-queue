;;; agent-shell-queue-proposals.el --- Reviewed prompt proposals -*- lexical-binding: t; -*-

;;; Commentary:

;; Held prompt creation and human release for agent-authored queue work.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-queue-core)

(defvar-local agent-shell-queue--proposal-destination-token nil
  "Identity of this live buffer for proposal review; never persisted.")

(defun agent-shell-queue-proposal-data (item)
  "Return ITEM's proposal metadata, or nil for ordinary queue work."
  (when-let* ((serialized (agent-shell-queue-item-proposal item)))
    (json-parse-string serialized :object-type 'plist
                       :array-type 'array :null-object nil :false-object nil)))

(defun agent-shell-queue--proposal-source (source)
  "Validate and normalize the optional SOURCE reference."
  (when source
    (unless (and (plistp source)
                 (stringp (plist-get source :provider))
                 (not (string-empty-p (plist-get source :provider)))
                 (or (listp (plist-get source :entry_ids))
                     (vectorp (plist-get source :entry_ids)))
                 (seq-every-p (lambda (identity)
                                (and (stringp identity)
                                     (not (string-empty-p identity))))
                              (plist-get source :entry_ids)))
      (user-error "Source requires provider and an array of entry_ids"))
    (list :provider (plist-get source :provider)
          :entry_ids (vconcat (plist-get source :entry_ids)))))

(defun agent-shell-queue--normalize-proposal-deps (deps)
  "Normalize and validate DEPS list for held proposals."
  (when deps
    (let ((items (cond
                  ((vectorp deps) (append deps nil))
                  ((listp deps) deps)
                  (t (user-error "Proposal dependencies must be a list or vector")))))
      (seq-map (lambda (dep)
                 (unless (plistp dep)
                   (user-error "Dependency must be an object with id and on"))
                 (let* ((id (plist-get dep :id))
                        (raw-on (plist-get dep :on))
                        (on (cond
                             ((keywordp raw-on) raw-on)
                             ((symbolp raw-on) (intern (concat ":" (symbol-name raw-on))))
                             ((stringp raw-on)
                              (intern (if (string-prefix-p ":" raw-on)
                                          raw-on
                                        (concat ":" raw-on))))
                             (t nil))))
                   (unless (and (stringp id) (not (string-empty-p id)))
                     (user-error "Dependency requires a nonempty :id"))
                   (unless (memq on '(:success :failure :aborted :started :completed))
                     (user-error "Unknown dependency trigger: %S" raw-on))
                   (list :id id :on on)))
               items))))

(defun agent-shell-queue--normalize-proposal-shell-spec (spec)
  "Normalize optional SHELL-SPEC plist for held proposals."
  (when spec
    (unless (plistp spec)
      (user-error "Proposal shell_spec must be an object/plist"))
    (let ((out nil)
          (tail spec))
      (while tail
        (let* ((raw-k (car tail))
               (k (pcase raw-k
                    (:context_policy :context-policy)
                    (:fork_from :fork-from)
                    (:fork_fallback :fork-fallback)
                    (_ raw-k)))
               (v (cadr tail)))
          (when v
            (setq out
                  (append out
                          (list k
                                (pcase k
                                  ((or :strategy :context-policy :fork-fallback)
                                   (cond
                                    ((symbolp v)
                                     (if (keywordp v)
                                         (intern (substring (symbol-name v) 1))
                                       v))
                                    ((stringp v)
                                     (intern (if (string-prefix-p ":" v)
                                                 (substring v 1)
                                               v)))
                                    (t (user-error "Invalid %S value: %S" k v))))
                                  (:display
                                   (cond
                                    ((keywordp v) v)
                                    ((symbolp v) (intern (concat ":" (symbol-name v))))
                                    ((stringp v)
                                     (intern (if (string-prefix-p ":" v)
                                                 v
                                               (concat ":" v))))
                                    (t (user-error "Invalid :display value: %S" v))))
                                  (:providers
                                   (let ((lst (if (vectorp v) (append v nil) v)))
                                     (unless (listp lst)
                                       (user-error "Invalid :providers value: %S" v))
                                     (seq-map (lambda (p) (format "%s" p)) lst)))
                                  (:dir
                                   (agent-shell-queue--canonicalize-dir v))
                                  (_ v))))))
          (setq tail (cddr tail))))
      out)))

(defun agent-shell-queue--proposal-new-shell-spec-p (spec)
  "Return non-nil when SPEC describes a valid new-shell target without a buffer."
  (and spec
       (eq (plist-get spec :strategy) 'new)
       (stringp (plist-get spec :dir))
       (not (string-empty-p (plist-get spec :dir)))))

(defun agent-shell-queue--proposal-fingerprint (item buffer-name)
  "Hash ITEM's reviewed payload and its BUFFER-NAME destination."
  (let ((buffer (get-buffer buffer-name)))
    (secure-hash
     'sha256
     (prin1-to-string
      (list (agent-shell-queue-item-args item)
            buffer-name
            (and buffer
                 (with-current-buffer buffer
                   (or agent-shell-queue--proposal-destination-token
                       (setq agent-shell-queue--proposal-destination-token
                             (agent-shell-queue--gen-id)))))
            (agent-shell-queue-item-directory item)
            (and buffer (buffer-local-value 'default-directory buffer))
            (agent-shell-queue-item-background item)
            (agent-shell-queue-item-kind item)
            (agent-shell-queue--executor-name (agent-shell-queue-item-executor item))
            (plist-get (agent-shell-queue-proposal-data item) :source)
            (agent-shell-queue-item-dependencies item)
            (agent-shell-queue-item-shell-spec item))))))

(defun agent-shell-queue--invalidate-proposal (item)
  "Return proposal ITEM to review after an edit or interrupted dispatch."
  (when-let* ((metadata (agent-shell-queue-proposal-data item)))
    (setq metadata (plist-put metadata :approved_hash :null))
    (setf (agent-shell-queue-item-proposal item) (json-serialize metadata))
    (unless (memq (agent-shell-queue-item-status item) '(done aborted))
      (setf (agent-shell-queue-item-status item) 'blocked.review))))

(defun agent-shell-queue--assert-proposal-released (item &optional buffer-name)
  "Refuse proposal ITEM unless its current revision was released by a human.
BUFFER-NAME is its current bucket. Ordinary queue items are unaffected."
  (when-let* ((metadata (agent-shell-queue-proposal-data item)))
    (when (memq (agent-shell-queue-item-status item) '(done aborted running interjecting))
      (user-error "Proposal is already dispatched or closed"))
    (let ((destination (or buffer-name
                           (car (agent-shell-queue--item-by-id
                                 (agent-shell-queue-item-id item))))))
      (unless (and (plist-get metadata :approved_hash)
                   (equal (plist-get metadata :approved_hash)
                          (agent-shell-queue--proposal-fingerprint item destination)))
        (agent-shell-queue--invalidate-proposal item)
        (agent-shell-queue--save)
        (user-error "Proposal awaits human review; use release-proposal")))))

(defun agent-shell-queue--assert-proposal-copyable (item)
  "Require a new request for replaying proposal ITEM."
  (when (agent-shell-queue-item-proposal item)
    (user-error "Create a new proposal with a new request_id for another run"))
  t)

(defun agent-shell-queue-propose
    (prompt buffer request-id &optional source background dependencies shell-spec)
  "Persist a held PROMPT for BUFFER or new-shell SHELL-SPEC under REQUEST-ID.
SOURCE references context, never instructions.  BACKGROUND configures dispatch.
Optional DEPENDENCIES and SHELL-SPEC attach DAG edges and shell specs.
Same-key retries return the original item without replacing human edits.
Conflicting reuse fails, including after completion or rejection."
  (unless (and (stringp prompt) (not (string-empty-p (string-trim prompt))))
    (user-error "Proposal prompt must be nonempty"))
  (unless (and (stringp request-id) (not (string-empty-p request-id)))
    (user-error "Proposal request_id must be nonempty"))
  (let* ((norm-deps (agent-shell-queue--normalize-proposal-deps dependencies))
         (norm-spec (agent-shell-queue--normalize-proposal-shell-spec shell-spec))
         (has-buffer-p (and (stringp buffer) (not (string-empty-p buffer))))
         (new-shell-p (agent-shell-queue--proposal-new-shell-spec-p norm-spec)))
    (unless (or has-buffer-p new-shell-p)
      (user-error "Proposal requires an explicit buffer or shell-spec with :strategy new and :dir"))
    (let* ((context (agent-shell-queue--proposal-source source))
           (text (agent-shell-queue--clean-args prompt))
           (request-hash (secure-hash
                          'sha256 (prin1-to-string
                                   (list text buffer (and background t) context
                                         norm-deps norm-spec)))))
      (with-agent-shell-queue
        (let ((existing
               (seq-find
                (lambda (item)
                  (equal request-id
                         (plist-get (agent-shell-queue-proposal-data item) :request_id)))
                (seq-mapcat #'cdr (agent-shell-queue-store-items agent-shell-queue--store)))))
          (if existing
              (progn
                (unless (equal request-hash
                               (plist-get (agent-shell-queue-proposal-data existing)
                                          :request_hash))
                  (user-error "request_id already names a different proposal"))
                existing)
            (let* ((destination (when has-buffer-p (get-buffer buffer)))
                   (target-dir (if has-buffer-p
                                   (progn
                                     (unless (agent-shell-queue--agent-shell-buffer-p destination)
                                       (user-error "No live agent-shell buffer named %s" buffer))
                                     (buffer-local-value 'default-directory destination))
                                 (plist-get norm-spec :dir)))
                   (bucket (if has-buffer-p
                               buffer
                             (agent-shell-queue--bucket-for-dir target-dir)))
                   (item (agent-shell-queue--make-item
                          text background 'prompt nil nil norm-deps norm-spec)))
              (when norm-deps
                (agent-shell-queue--validate-no-cycle-p
                 (agent-shell-queue-item-id item) norm-deps))
              (setf (agent-shell-queue-item-status item) 'blocked.review
                    (agent-shell-queue-item-directory item) target-dir
                    (agent-shell-queue-item-proposal item)
                    (json-serialize (list :request_id request-id
                                          :request_hash request-hash
                                          :source context)))
              (agent-shell-queue--add-item-to-bucket bucket item)
              item)))))))

(defun agent-shell-queue-release-proposal (id)
  "Interactively review and release proposal ID without dispatching it.
Release is bound to payload, destination, dependencies, and shell-spec.
This command is intentionally not exposed as an MCP release tool."
  (interactive
   (list (or (and (derived-mode-p 'agent-shell-queue-mode)
                  (tabulated-list-get-id))
             (bound-and-true-p agent-shell-queue--item-view-id)
             (read-string "Proposal ID: "))))
  (unless (called-interactively-p 'interactive)
    (user-error "Proposal release requires interactive human review"))
  (agent-shell-queue--ensure-loaded)
  (let* ((pair (or (agent-shell-queue--item-by-id id)
                   (user-error "Unknown proposal: %s" id)))
         (bucket (car pair))
         (item (cdr pair))
         (metadata (agent-shell-queue-proposal-data item))
         (destination (get-buffer bucket))
         (spec (agent-shell-queue-item-shell-spec item))
         (deps (agent-shell-queue-item-dependencies item))
         (new-shell-p (and (agent-shell-queue--dir-bucket-p bucket)
                           (agent-shell-queue--proposal-new-shell-spec-p spec)))
         (revision (agent-shell-queue--proposal-fingerprint item bucket)))
    (unless (and metadata
                 (eq (agent-shell-queue-item-status item) 'blocked.review)
                 (eq (agent-shell-queue-item-kind item) 'prompt)
                 (not (agent-shell-queue-item-executor item)))
      (user-error "Item is not a held prompt proposal"))
    (if new-shell-p
        (unless (equal (agent-shell-queue-item-directory item)
                       (plist-get spec :dir))
          (user-error "Proposal directory mismatches shell-spec; review a new proposal"))
      (unless (agent-shell-queue--agent-shell-buffer-p destination)
        (user-error "Proposal destination is no longer an agent shell"))
      (unless (equal (agent-shell-queue-item-directory item)
                     (buffer-local-value 'default-directory destination))
        (user-error "Proposal destination directory changed; review a new proposal")))
    (unless (yes-or-no-p
             (format "Release task to %s from %S%s%s?\n%s\n"
                     bucket
                     (plist-get metadata :source)
                     (if deps (format "\nDependencies: %S" deps) "")
                     (if spec (format "\nShell spec: %S" spec) "")
                     (agent-shell-queue-item-args item)))
      (user-error "Proposal remains held"))
    (unless (and (equal pair (agent-shell-queue--item-by-id id))
                 (eq (agent-shell-queue-item-status item) 'blocked.review)
                 (equal revision (agent-shell-queue--proposal-fingerprint item bucket)))
      (user-error "Proposal changed during review; review it again"))
    (setq metadata (plist-put metadata :approved_hash revision))
    (setf (agent-shell-queue-item-proposal item) (json-serialize metadata)
          (agent-shell-queue-item-status item)
          (if (agent-shell-queue--dependencies-satisfied-p item)
              'active
            'blocked.dep))
    (condition-case problem
        (progn
          (agent-shell-queue--save)
          (when destination
            (agent-shell-queue--ensure-subscription destination))
          (agent-shell-queue--refresh-buffer)
          id)
      (error
       (agent-shell-queue--invalidate-proposal item)
       (signal (car problem) (cdr problem))))))

(defun agent-shell-queue--reject-proposal (item)
  "Reject ITEM while retaining its request identity as a durable tombstone."
  (agent-shell-queue--assert-not-running item)
  (unless (memq (agent-shell-queue-item-status item) '(done aborted))
    (agent-shell-queue--invalidate-proposal item)
    (setf (agent-shell-queue-item-status item) 'done
          (agent-shell-queue-item-outcome item) 'rejected
          (agent-shell-queue-item-completed item) (float-time))
    (agent-shell-queue--notify-dependents item :failure))
  (agent-shell-queue--save))

(provide 'agent-shell-queue-proposals)
;;; agent-shell-queue-proposals.el ends here
