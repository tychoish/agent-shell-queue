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
            (plist-get (agent-shell-queue-proposal-data item) :source))))))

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

(defun agent-shell-queue-propose (prompt buffer request-id &optional source background)
  "Persist a held PROMPT for explicit BUFFER under REQUEST-ID.
SOURCE references context, never instructions. BACKGROUND configures dispatch.
Same-key retries return the original item without replacing human edits.
Conflicting reuse fails, including after completion or rejection."
  (unless (and (stringp prompt) (not (string-empty-p (string-trim prompt))))
    (user-error "Proposal prompt must be nonempty"))
  (unless (and (stringp request-id) (not (string-empty-p request-id)))
    (user-error "Proposal request_id must be nonempty"))
  (unless (and (stringp buffer) (not (string-empty-p buffer)))
    (user-error "Proposal requires an explicit buffer name"))
  (let* ((context (agent-shell-queue--proposal-source source))
         (text (agent-shell-queue--clean-args prompt))
         (request-hash (secure-hash
                        'sha256 (prin1-to-string
                                 (list text buffer (and background t) context)))))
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
          (let* ((destination (get-buffer buffer))
                 (item (agent-shell-queue--make-item text background 'prompt)))
            (unless (agent-shell-queue--agent-shell-buffer-p destination)
              (user-error "No live agent-shell buffer named %s" buffer))
            (setf (agent-shell-queue-item-status item) 'blocked.review
                  (agent-shell-queue-item-directory item)
                  (buffer-local-value 'default-directory destination)
                  (agent-shell-queue-item-proposal item)
                  (json-serialize (list :request_id request-id
                                        :request_hash request-hash
                                        :source context)))
            (agent-shell-queue--add-item-to-bucket buffer item)
            item))))))

(defun agent-shell-queue-release-proposal (id)
  "Interactively review and release proposal ID without dispatching it.
Release is bound to this exact payload, destination, and shell directory.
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
         (item (cdr pair))
         (metadata (agent-shell-queue-proposal-data item))
         (destination (get-buffer (car pair)))
         (revision (agent-shell-queue--proposal-fingerprint item (car pair))))
    (unless (and metadata
                 (eq (agent-shell-queue-item-status item) 'blocked.review)
                 (eq (agent-shell-queue-item-kind item) 'prompt)
                 (not (agent-shell-queue-item-executor item)))
      (user-error "Item is not a held prompt proposal"))
    (unless (agent-shell-queue--agent-shell-buffer-p destination)
      (user-error "Proposal destination is no longer an agent shell"))
    (unless (equal (agent-shell-queue-item-directory item)
                   (buffer-local-value 'default-directory destination))
      (user-error "Proposal destination directory changed; review a new proposal"))
    (unless (yes-or-no-p
             (format "Release task to %s from %S?\n%s\n"
                     (car pair) (plist-get metadata :source)
                     (agent-shell-queue-item-args item)))
      (user-error "Proposal remains held"))
    (unless (and (equal pair (agent-shell-queue--item-by-id id))
                 (eq (agent-shell-queue-item-status item) 'blocked.review)
                 (equal revision (agent-shell-queue--proposal-fingerprint item (car pair))))
      (user-error "Proposal changed during review; review it again"))
    (setq metadata (plist-put metadata :approved_hash revision))
    (setf (agent-shell-queue-item-proposal item) (json-serialize metadata)
          (agent-shell-queue-item-status item) 'active)
    (condition-case problem
        (progn
          (agent-shell-queue--save)
          (agent-shell-queue--ensure-subscription destination)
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
          (agent-shell-queue-item-completed item) (float-time)))
  (agent-shell-queue--save))

(provide 'agent-shell-queue-proposals)
;;; agent-shell-queue-proposals.el ends here
