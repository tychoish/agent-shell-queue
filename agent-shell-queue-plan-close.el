;;; agent-shell-queue-plan-close.el --- Zero-LLM plan closeout button -*- lexical-binding: t; -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Keywords: tools, agent-shell

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Tracks the active Denote plan ID on `agent-shell' buffers and displays an
;; inline, single-click closeout fragment (`[Close Plan]', `[Sweep & Close]',
;; `[Open Plan]') when all plan tasks are DONE and `#+execution_status:' is
;; not yet `complete'.  Clicking a closeout button calls
;; `denote-workflow-notes-close' directly with zero LLM roundtrip.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function denote-workflow-notes-close "denote-workflow-notes"
                  (note &rest args))
(declare-function denote-workflow-notes-plan-close-status "denote-workflow-notes"
                  (note))
(declare-function denote-mcp--find-file "denote-mcp" (identifier))
(declare-function agent-shell-ui-make-fragment-model "agent-shell-ui"
                  (&rest args))
(declare-function agent-shell-ui-update-fragment "agent-shell-ui"
                  (&rest args))

(defvar-local agent-shell-queue-active-plan-id nil
  "Denote plan ID, path, or slug currently being executed in this buffer.")

(defconst agent-shell-queue-plan-close-namespace "plan-close"
  "Fragment namespace used for inline plan closeout prompts.")

(defun agent-shell-queue-set-active-plan (plan-id &optional buffer)
  "Associate Denote PLAN-ID with BUFFER (defaults to current buffer)."
  (interactive "sDenote plan ID, path, or slug: ")
  (let ((buf (or buffer (current-buffer))))
    (when (and (buffer-live-p buf)
               (stringp plan-id)
               (not (string-empty-p (string-trim plan-id))))
      (with-current-buffer buf
        (setq agent-shell-queue-active-plan-id (string-trim plan-id))))))

(defun agent-shell-queue-plan-close--format-effects (effects)
  "Return a short human-readable summary string for closeout EFFECTS."
  (mapconcat
   (lambda (eff)
     (let ((name (plist-get eff :effect))
           (status (plist-get eff :status))
           (err (plist-get eff :error)))
       (if err
           (format "%s=%s (%s)" name status err)
         (format "%s=%s" name status))))
   (if (vectorp effects) (append effects nil) effects)
   ", "))

(defun agent-shell-queue-plan-close--refresh-visited (old-file new-file)
  "Refresh open Emacs buffer for OLD-FILE or open NEW-FILE after rename."
  (let ((old-buf (and old-file (find-buffer-visiting old-file))))
    (cond
     ((and old-buf new-file (not (equal old-file new-file)))
      (with-current-buffer old-buf
        (unless (buffer-modified-p)
          (kill-buffer old-buf)))
      (find-file-noselect new-file))
     (old-buf
      (with-current-buffer old-buf
        (unless (buffer-modified-p)
          (revert-buffer t t t))))
     ((and new-file (file-exists-p new-file))
      (find-file-noselect new-file)))))

(defun agent-shell-queue-plan-close--render-fragment (buf plan-id label body)
  "Insert or update the closeout fragment in BUF for PLAN-ID.
Uses LABEL as the left header and BODY as the rendered text/buttons."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (if (and (derived-mode-p 'agent-shell-mode)
               (fboundp 'agent-shell-ui-make-fragment-model)
               (fboundp 'agent-shell-ui-update-fragment))
          (let ((model (agent-shell-ui-make-fragment-model
                        :namespace-id agent-shell-queue-plan-close-namespace
                        :block-id plan-id
                        :label-left label
                        :body body)))
            (agent-shell-ui-update-fragment model :create-new t :no-undo t))
        (let ((inhibit-read-only t)
              (start nil))
          (save-excursion
            (goto-char (point-min))
            (while (and (not start)
                        (not (eobp)))
              (when (equal (get-text-property
                            (point) 'agent-shell-plan-close-id)
                           plan-id)
                (setq start (point)))
              (unless start
                (goto-char (or (next-single-property-change
                                (point) 'agent-shell-plan-close-id)
                               (point-max)))))
            (if start
                (let ((end (or (next-single-property-change
                                start 'agent-shell-plan-close-id)
                               (point-max))))
                  (delete-region start end)
                  (goto-char start))
              (goto-char (point-max))
              (unless (bolp) (insert "\n")))
            (insert (propertize (concat label "\n" body "\n")
                                'agent-shell-plan-close-id plan-id))))))))

(defun agent-shell-queue-plan-close--open-plan (plan-id file)
  "Open the Denote plan identified by FILE or PLAN-ID."
  (let ((target (or (and file (file-exists-p file) file)
                    (and (fboundp 'denote-mcp--find-file)
                         (denote-mcp--find-file plan-id))
                    (and (file-exists-p plan-id) plan-id))))
    (if target
        (find-file target)
      (user-error "Could not locate plan %s" plan-id))))

(defun agent-shell-queue-plan-close--make-button (label action help)
  "Return a propertized clickable button string with LABEL, ACTION, and HELP."
  (buttonize label (lambda (_data) (funcall action)) nil help))

(defun agent-shell-queue-plan-close--build-buttons (buf plan-id file)
  "Return propertized action buttons for BUF, PLAN-ID, and FILE."
  (concat
   (agent-shell-queue-plan-close--make-button
    "[Close Plan]"
    (lambda ()
      (agent-shell-queue-plan-close--execute buf plan-id file nil))
    "Close plan directly (requires answered questions, no LLM call)")
   "  "
   (agent-shell-queue-plan-close--make-button
    "[Sweep & Close]"
    (lambda ()
      (agent-shell-queue-plan-close--execute buf plan-id file t))
    "Sweep open questions to ANSWERED and close plan (no LLM call)")
   "  "
   (agent-shell-queue-plan-close--make-button
    "[Open Plan]"
    (lambda ()
      (agent-shell-queue-plan-close--open-plan plan-id file))
    "Open the Denote plan note")))

(defun agent-shell-queue-plan-close--execute (buf plan-id file sweep-p)
  "Execute direct closeout for PLAN-ID (FILE) from BUF.
When SWEEP-P is non-nil, pass `:resolve-questions t'."
  (if (not (fboundp 'denote-workflow-notes-close))
      (agent-shell-queue-plan-close--render-fragment
       buf plan-id
       (format "Plan %s — closeout unavailable" plan-id)
       (concat "denote-workflow-notes-close is not loaded. Load denote-mcp to close.\n"
               (agent-shell-queue-plan-close--build-buttons buf plan-id file)))
    (condition-case err
        (let* ((res (denote-workflow-notes-close (or file plan-id)
                                            :confirmed t
                                            :resolve-questions (and sweep-p t)
                                            :close-agenda t
                                            :mark-executed t))
               (status (plist-get res :status))
               (new-path (plist-get res :path))
               (summary (agent-shell-queue-plan-close--format-effects
                         (plist-get res :effects))))
          (agent-shell-queue-plan-close--refresh-visited file new-path)
          (if (equal status "ok")
              (agent-shell-queue-plan-close--render-fragment
               buf plan-id
               (format "Plan %s closed" plan-id)
               (format "Closed (%s).\n%s"
                       summary
                       (agent-shell-queue-plan-close--make-button
                        "[Open Plan]"
                        (lambda ()
                          (agent-shell-queue-plan-close--open-plan
                           plan-id new-path))
                        "Open the closed Denote plan note")))
            (agent-shell-queue-plan-close--render-fragment
             buf plan-id
             (format "Plan %s closeout partial" plan-id)
             (format "Partial closeout: %s\n%s"
                     summary
                     (agent-shell-queue-plan-close--build-buttons
                      buf plan-id (or new-path file)))))
          res)
      (error
       (agent-shell-queue-plan-close--render-fragment
        buf plan-id
        (format "Plan %s closeout blocked" plan-id)
        (format "%s\n%s"
                (error-message-string err)
                (agent-shell-queue-plan-close--build-buttons buf plan-id file)))
       nil))))

;;;###autoload
(defun agent-shell-queue-close-active-plan (&optional sweep-p)
  "Close the Denote plan associated with the current buffer.
With prefix argument SWEEP-P, sweep unresolved questions to ANSWERED."
  (interactive "P")
  (let ((plan-id agent-shell-queue-active-plan-id))
    (unless (and (stringp plan-id) (not (string-empty-p plan-id)))
      (user-error "No active Denote plan associated with this buffer"))
    (let ((file (and (fboundp 'denote-workflow-notes-plan-close-status)
                     (plist-get (denote-workflow-notes-plan-close-status plan-id)
                                :file))))
      (agent-shell-queue-plan-close--execute
       (current-buffer) plan-id file sweep-p))))

(defun agent-shell-queue-plan-close-check-buffer (&optional buf)
  "Render closeout buttons in BUF if its active plan is ready to close."
  (let ((target (or buf (current-buffer))))
    (when (buffer-live-p target)
      (let ((plan-id (buffer-local-value 'agent-shell-queue-active-plan-id
                                         target)))
        (when (and (stringp plan-id)
                   (not (string-empty-p plan-id))
                   (fboundp 'denote-workflow-notes-plan-close-status))
          (condition-case err
              (let ((info (denote-workflow-notes-plan-close-status plan-id)))
                (when (plist-get info :ready)
                  (let* ((file (plist-get info :file))
                         (qcount (or (plist-get info :question-count) 0))
                         (note (if (> qcount 0)
                                   (format "All tasks DONE (%d open question%s)."
                                           qcount (if (= qcount 1) "" "s"))
                                 "All tasks DONE. Ready to close.")))
                    (agent-shell-queue-plan-close--render-fragment
                     target plan-id
                     (format "Plan %s ready to close" plan-id)
                     (format "%s\n%s"
                             note
                             (agent-shell-queue-plan-close--build-buttons
                              target plan-id file)))
                    t)))
            (error
             (message "plan-close check failed for %s: %s"
                      plan-id (error-message-string err))
             nil)))))))

(defun agent-shell-queue-plan-close--on-item-done (buf-name _item)
  "Check BUF-NAME for a close-ready Denote plan after a queued item ends."
  (when-let* ((buf (and (stringp buf-name) (get-buffer buf-name))))
    (agent-shell-queue-plan-close-check-buffer buf)))

(defun agent-shell-queue-plan-close-install-hook ()
  "Register plan-close completion check on `agent-shell-queue-item-done-hook'."
  (add-hook 'agent-shell-queue-item-done-hook
            #'agent-shell-queue-plan-close--on-item-done))

(defun agent-shell-queue-plan-close-uninstall-hook ()
  "Remove plan-close completion check from `agent-shell-queue-item-done-hook'."
  (remove-hook 'agent-shell-queue-item-done-hook
               #'agent-shell-queue-plan-close--on-item-done))

(provide 'agent-shell-queue-plan-close)
;;; agent-shell-queue-plan-close.el ends here
