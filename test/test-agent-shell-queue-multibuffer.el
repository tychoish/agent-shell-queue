;;; test-agent-shell-queue-multibuffer.el --- Queue views -*- lexical-binding: t; -*-

;;; Commentary:
;; Regression coverage for independent queue display buffers.

;;; Code:

(require 'ert)
(require 'agent-shell-queue)

(ert-deftest agent-shell-queue/multibuffer-refresh-fans-out ()
  (let ((first (generate-new-buffer "*queue-view-first*"))
        (second (generate-new-buffer "*queue-view-second*"))
        refreshed)
    (unwind-protect
        (progn
          (with-current-buffer first (setq major-mode 'agent-shell-queue-mode))
          (with-current-buffer second (setq major-mode 'agent-shell-queue-mode))
          (let ((original (symbol-function 'agent-shell-queue-buffer-refresh)))
            (unwind-protect
                (progn
                  (fset 'agent-shell-queue-buffer-refresh
                        (lambda () (push (current-buffer) refreshed)))
                  (agent-shell-queue--refresh-buffer)
                  (should (memq first refreshed))
                  (should (memq second refreshed)))
              (fset 'agent-shell-queue-buffer-refresh original))))
      (kill-buffer first)
      (kill-buffer second))))

(ert-deftest agent-shell-queue/multibuffer-kill-keeps-running-items ()
  (let* ((first (generate-new-buffer "*queue-view-first*"))
         (second (generate-new-buffer "*queue-view-second*"))
         (running (agent-shell-queue-item--make :id "running" :status 'running))
         (active (agent-shell-queue-item--make :id "active" :status 'active))
         (agent-shell-queue--store
          (agent-shell-queue--make-store :items (list (list "shell" running active))))
         (agent-shell-queue--loaded t))
    (unwind-protect
        (progn
          (with-current-buffer second (setq major-mode 'agent-shell-queue-mode))
          (with-current-buffer first
            (setq major-mode 'agent-shell-queue-mode)
            (agent-shell-queue--on-queue-buffer-kill))
          (should (eq 'running (agent-shell-queue-item-status running)))
          (should (eq 'active (agent-shell-queue-item-status active))))
      (kill-buffer first)
      (kill-buffer second))))

(ert-deftest agent-shell-queue/multibuffer-filter-clone-and-live-refresh ()
  (let* ((agent-shell-queue--loaded t)
         (dashux-saved-views nil)
         (done (agent-shell-queue-item--make
                :id "done" :kind 'prompt :args "finished" :status 'done))
         (active (agent-shell-queue-item--make
                  :id "active" :kind 'prompt :args "work" :status 'active))
         (agent-shell-queue--store
          (agent-shell-queue--make-store :items (list (list "shell" done active))))
         clone)
    (with-temp-buffer
      (unwind-protect
          (progn
            (agent-shell-queue-mode)
            (dashux-add-clause '(status + active))
            (should (= 1 (length tabulated-list-entries)))
            (should (string-match-p "+status:active" (buffer-name)))
            (should-error (dashux-add-clause '(text + "missing")) :type 'user-error)
            (dashux-save "work")
            (setq clone (save-window-excursion (dashux-clone)))
            (with-current-buffer clone
              (should (= 1 (length tabulated-list-entries)))
              (setq agent-shell-queue-show-buffer-column nil))
            (should agent-shell-queue-show-buffer-column)
            (setf (agent-shell-queue-item-status done) 'active)
            (agent-shell-queue--refresh-buffer)
            (should (= 2 (length tabulated-list-entries)))
            (with-current-buffer clone
              (should (= 2 (length tabulated-list-entries)))
              (should (equal dashux--base dashux--current))))
        (remove-hook 'kill-buffer-hook #'agent-shell-queue--on-queue-buffer-kill t)
        (when (buffer-live-p clone)
          (with-current-buffer clone
            (remove-hook 'kill-buffer-hook #'agent-shell-queue--on-queue-buffer-kill t))
          (kill-buffer clone))))))

(provide 'test-agent-shell-queue-multibuffer)
;;; test-agent-shell-queue-multibuffer.el ends here
