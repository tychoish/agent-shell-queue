;;; agent-shell-queue-desktop.el --- Desktop session persistence for agent-shell -*- lexical-binding: t; -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Keywords: tools, agent-shell
;; Version: 0.1.0
;; URL: https://github.com/tychoish/agent-shell-queue
;; Package-Requires: ((emacs "29.1"))

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Provides Emacs `desktop' save/restore integration for `agent-shell-mode'
;; buffers, preserving session IDs, working directories, buffer naming,
;; agent-shell-queue plan/task/item linkage, and optional SQLite session
;; records.  Compatible with staged restoration in `sprite-desktop'.

;;; Code:

(require 'desktop)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-queue-core)

(declare-function agent-shell--resolved-agent-configs "agent-shell")
(declare-function agent-shell--start "agent-shell")
(declare-function agent-shell-queue-db-load-sessions "agent-shell-queue-db" (&optional buffer-name))
(declare-function agent-shell-queue-db-save-session "agent-shell-queue-db" (session &rest args))

(defvar agent-shell--state)
(defvar agent-shell-buffer-name-format)
(defvar agent-shell-mode-hook)
(defvar agent-shell-queue-db--connection)

(defvar-local agent-shell-queue-desktop--plan-id nil
  "Plan identifier linked to the current `agent-shell' buffer.")

(defvar-local agent-shell-queue-desktop--task-id nil
  "Task identifier linked to the current `agent-shell' buffer.")

(defvar-local agent-shell-queue-desktop--queue-item-id nil
  "Queue item identifier linked to the current `agent-shell' buffer.")

(defvar-local agent-shell-queue-desktop--resumable nil
  "Non-nil when this restored `agent-shell' buffer has resumable task state.")

(defvar agent-shell-queue-desktop-resume-hook nil
  "Abnormal hook run after restoring a buffer with resumable queue/plan state.
Functions are called with two arguments: (BUFFER METADATA).")

(defun agent-shell-queue-desktop--db-active-p ()
  "Return non-nil when the SQLite queue backend is loaded and open."
  (and (fboundp 'agent-shell-queue-db-save-session)
       (fboundp 'agent-shell-queue-db-load-sessions)
       (bound-and-true-p agent-shell-queue-db--connection)
       (fboundp 'sqlitep)
       (sqlitep agent-shell-queue-db--connection)))

(defun agent-shell-queue-desktop-extract-metadata (&optional buffer)
  "Return a pure readable desktop metadata plist for BUFFER, or nil.
BUFFER defaults to the current buffer.  Returns nil unless BUFFER is a
live `agent-shell-mode' buffer whose session has an `:identifier', a
`:session-id', a valid working directory, and restorable session state."
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and (derived-mode-p 'agent-shell-mode)
                   (boundp 'agent-shell--state)
                   agent-shell--state)
          (let* ((state agent-shell--state)
                 (identifier (map-nested-elt state '(:agent-config :identifier)))
                 (session-id (or (map-nested-elt state '(:session :id))
                                 (map-elt state :resume-session-id)))
                 (supports-caps (or (map-contains-key state :supports-session-load)
                                    (map-contains-key state :supports-session-resume)))
                 (can-restore (or (not supports-caps)
                                  (map-elt state :supports-session-load)
                                  (map-elt state :supports-session-resume)))
                 (used-p (or (not (or (map-contains-key state :request-count)
                                      (map-contains-key state :resume-session-id)))
                             (equal (map-elt state :resume-session-id) session-id)
                             (> (or (map-elt state :request-count) 0) 0))))
            (when (and identifier
                       (stringp session-id)
                       (not (string-empty-p session-id))
                       can-restore
                       used-p
                       (stringp default-directory)
                       (not (string-empty-p default-directory)))
              (list :identifier identifier
                    :session-id session-id
                    :cwd (file-name-as-directory default-directory)
                    :buffer-name (or (when (and (boundp 'agent-shell-buffer-name-format)
                                                (functionp agent-shell-buffer-name-format))
                                       (map-elt state :base-buffer-name))
                                     (buffer-name buf))
                    :fixed-name (and (boundp 'agent-shell-buffer-name-format)
                                     (eq agent-shell-buffer-name-format 'fixed))
                    :plan-id agent-shell-queue-desktop--plan-id
                    :task-id agent-shell-queue-desktop--task-id
                    :queue-item-id agent-shell-queue-desktop--queue-item-id))))))))

(defun agent-shell-queue-desktop-save-buffer (_desktop-dirname)
  "Return desktop metadata plist for the current `agent-shell' buffer, or nil.
Suitable as a buffer-local `desktop-save-buffer' value.  When the SQLite
backend is active, also persists session linkage to the `sessions' table."
  (when-let* ((metadata (agent-shell-queue-desktop-extract-metadata (current-buffer))))
    (when (agent-shell-queue-desktop--db-active-p)
      (agent-shell-queue-db-save-session metadata))
    metadata))

(defun agent-shell-queue-desktop--restore-queue-linkage
    (buf target-name plan-id task-id queue-item-id metadata)
  "Re-subscribe ASQ for BUF and normalize any matching in-flight items.
TARGET-NAME is the saved buffer name when different from BUF's name.
PLAN-ID, TASK-ID, QUEUE-ITEM-ID, and METADATA identify linked task state."
  (when (and (boundp 'agent-shell-queue--store) agent-shell-queue--store)
    (when (fboundp 'agent-shell-queue--ensure-loaded)
      (agent-shell-queue--ensure-loaded))
    (let* ((items (agent-shell-queue-store-items agent-shell-queue--store))
           (bucket-names (seq-uniq (delq nil (list (buffer-name buf) target-name)) #'equal))
           (bucket-items (seq-mapcat (lambda (name) (cdr (assoc name items))) bucket-names))
           (linked-item (and queue-item-id
                             (fboundp 'agent-shell-queue--item-by-id)
                             (cdr (agent-shell-queue--item-by-id queue-item-id))))
           (candidates (if (and linked-item (not (memq linked-item bucket-items)))
                           (cons linked-item bucket-items)
                         bucket-items))
           (in-flight (seq-filter
                       (lambda (item)
                         (memq (agent-shell-queue-item-status item) '(running active)))
                       candidates))
           (normalized nil))
      (seq-do (lambda (item)
                (when (eq (agent-shell-queue-item-status item) 'running)
                  (agent-shell-queue--normalize-running-item item)
                  (setq normalized t)))
              in-flight)
      (when (or in-flight
                (and (or plan-id task-id) (null linked-item)))
        (with-current-buffer buf
          (setq agent-shell-queue-desktop--resumable t))
        (run-hook-with-args 'agent-shell-queue-desktop-resume-hook buf metadata))
      (when (and normalized (fboundp 'agent-shell-queue--save))
        (agent-shell-queue--save))))
  (when (fboundp 'agent-shell-queue--ensure-subscription)
    (agent-shell-queue--ensure-subscription buf)))

;;;###autoload
(defun agent-shell-queue-desktop-restore-buffer (_file-name buffer-name misc-data)
  "Restore an `agent-shell-mode' buffer from desktop MISC-DATA.
Intended for `desktop-buffer-mode-handlers' under `agent-shell-mode'.
Returns the restored buffer, or nil when restoration cannot proceed."
  (let* ((db-entry (when (and buffer-name (agent-shell-queue-desktop--db-active-p))
                     (car (agent-shell-queue-db-load-sessions buffer-name))))
         (data (cond
                ((and misc-data (listp misc-data)) misc-data)
                (db-entry db-entry)
                (t nil)))
         (raw-id (or (map-elt data :identifier)
                     (map-elt data :agent-id)
                     (map-elt db-entry :agent-id)))
         (identifier (if (stringp raw-id)
                         (intern raw-id)
                       raw-id))
         (session-id (or (map-elt data :session-id)
                         (map-elt db-entry :session-id)))
         (cwd (or (map-elt data :cwd)
                  (map-elt db-entry :cwd)))
         (target-name (or (map-elt data :buffer-name)
                          (map-elt db-entry :buffer-name)
                          buffer-name))
         (plan-id (or (map-elt data :plan-id)
                      (map-elt db-entry :plan-id)))
         (task-id (or (map-elt data :task-id)
                      (map-elt db-entry :task-id)))
         (queue-item-id (or (map-elt data :queue-item-id)
                            (map-elt db-entry :queue-item-id)))
         (config (and identifier
                      (fboundp 'agent-shell--resolved-agent-configs)
                      (seq-find (lambda (cfg)
                                  (eq (map-elt cfg :identifier) identifier))
                                (agent-shell--resolved-agent-configs)))))
    (cond
     ((not (and identifier
                (stringp session-id)
                (not (string-empty-p session-id))
                (stringp cwd)
                (not (string-empty-p cwd))))
      nil)
     ((not (file-directory-p cwd))
      (display-warning 'agent-shell-queue-desktop
                       (format "Skipping restore for %s: directory %s no longer exists"
                               (or target-name buffer-name) cwd))
      nil)
     ((not (and (fboundp 'agent-shell--start) config))
      (display-warning 'agent-shell-queue-desktop
                       (format "Skipping restore for %s: agent config %s not found"
                               (or target-name buffer-name) identifier))
      nil)
     (t
      (let* ((resolved-name (unless (and target-name (get-buffer target-name))
                              target-name))
             (buf (condition-case err
                      (agent-shell--start
                       :config config
                       :session-id session-id
                       :cwd cwd
                       :buffer-name resolved-name
                       :fixed-buffer-name (and resolved-name (map-elt data :fixed-name))
                       :new-session t
                       :no-focus t)
                    (error
                     (display-warning 'agent-shell-queue-desktop
                                      (format "Failed to restore %s (%s): %s"
                                              (or target-name buffer-name)
                                              identifier
                                              (error-message-string err)))
                     nil))))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (setq agent-shell-queue-desktop--plan-id plan-id)
            (setq agent-shell-queue-desktop--task-id task-id)
            (setq agent-shell-queue-desktop--queue-item-id queue-item-id)
            (setq-local desktop-save-buffer #'agent-shell-queue-desktop-save-buffer))
          (agent-shell-queue-desktop--restore-queue-linkage
           buf target-name plan-id task-id queue-item-id data)
          (when (agent-shell-queue-desktop--db-active-p)
            (agent-shell-queue-db-save-session
             (list :buffer-name (buffer-name buf)
                   :session-id session-id
                   :identifier identifier
                   :cwd (file-name-as-directory cwd)
                   :plan-id plan-id
                   :task-id task-id
                   :queue-item-id queue-item-id)))
          buf))))))

;;;###autoload
(when (boundp 'desktop-buffer-mode-handlers)
  (add-to-list 'desktop-buffer-mode-handlers
               '(agent-shell-mode . agent-shell-queue-desktop-restore-buffer)))

(defun agent-shell-queue-desktop--setup-buffer ()
  "Configure `desktop-save-buffer' in the current `agent-shell-mode' buffer."
  (setq-local desktop-save-buffer #'agent-shell-queue-desktop-save-buffer))

;;;###autoload
(defun agent-shell-queue-desktop-enable ()
  "Enable desktop persistence for `agent-shell-mode' buffers."
  (interactive)
  (add-hook 'agent-shell-mode-hook #'agent-shell-queue-desktop--setup-buffer)
  (when (boundp 'desktop-buffer-mode-handlers)
    (add-to-list 'desktop-buffer-mode-handlers
                 '(agent-shell-mode . agent-shell-queue-desktop-restore-buffer)))
  (seq-do (lambda (buf)
            (with-current-buffer buf
              (when (derived-mode-p 'agent-shell-mode)
                (agent-shell-queue-desktop--setup-buffer))))
          (buffer-list)))

;;;###autoload
(defun agent-shell-queue-desktop-disable ()
  "Disable desktop persistence for `agent-shell-mode' buffers."
  (interactive)
  (remove-hook 'agent-shell-mode-hook #'agent-shell-queue-desktop--setup-buffer)
  (when (boundp 'desktop-buffer-mode-handlers)
    (setq desktop-buffer-mode-handlers
          (seq-remove (lambda (entry)
                        (and (eq (car entry) 'agent-shell-mode)
                             (eq (cdr entry) #'agent-shell-queue-desktop-restore-buffer)))
                      desktop-buffer-mode-handlers)))
  (seq-do (lambda (buf)
            (with-current-buffer buf
              (when (and (derived-mode-p 'agent-shell-mode)
                         (eq desktop-save-buffer #'agent-shell-queue-desktop-save-buffer))
                (kill-local-variable 'desktop-save-buffer))))
          (buffer-list)))

(provide 'agent-shell-queue-desktop)

;;; agent-shell-queue-desktop.el ends here
