;;; codex-emash-test.el --- Codex ACP integration tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defvar codex-emash-command)
(defvar codex-emash-usage-command)

(defconst codex-emash-test--server
  (expand-file-name "fixtures/codex-acp.py" (file-name-directory load-file-name)))

(defun codex-emash-test--wait (predicate)
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should (funcall predicate))))

(ert-deftest codex-emash-stdio-session ()
  (should (commandp 'codex-emash))
  (require 'codex-emash)
  (let ((codex-emash-command (list (executable-find "python3") codex-emash-test--server))
        (emash-permission-prompt-policy 'always-queue)
        (emash-composer-permission-reader (lambda (_prompt choices)
                                           (should (member "Reject" choices))
                                           "Reject"))
        (existing (buffer-list)))
    (save-window-excursion
      (unwind-protect
          (progn
            (codex-emash)
            (codex-emash-test--wait
             (lambda () (string-search "Saved session" (buffer-string))))
            (should (derived-mode-p 'emash-session-list-mode))
            (emash-session-open-at-point)
            (codex-emash-test--wait
             (lambda () (and (derived-mode-p 'codex-emash-mode)
                             (string-search "Past reply" (buffer-string))
                             (not emash-transcript--busy))))
            (emash-composer-replace "Hello Codex")
            (emash-send-or-cancel)
            (codex-emash-test--wait
             (lambda () (= 1 (emash-composer-pending-count (current-buffer)))))
            (emash-answer-permission)
            (codex-emash-test--wait
             (lambda () (and (string-search "Denied, continuing." (buffer-string))
                             (not emash-transcript--busy))))
            (goto-char (point-min))
            (should (= 1 (how-many "Hello Codex" (point-min) (point-max))))
            (should (string-empty-p (emash-composer-text)))
            (emash-ui-set-fold "tool-tool-1" nil)
            (should (string-search "Tool denied" (buffer-string)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (should (member '("Workspace Write" . "workspace-write") choices))
                         "Workspace Write")))
              (emash-select-mode))
            (codex-emash-test--wait
             (lambda () (string-search "Mode selected" (buffer-string))))
            (codex-emash-new-session temporary-file-directory)
            (codex-emash-test--wait
             (lambda () (and (derived-mode-p 'codex-emash-mode)
                             (string-search "new-sid" (buffer-name))
                             (not emash-transcript--busy)))))
        (dolist (buffer (buffer-list))
          (unless (memq buffer existing)
            (with-current-buffer buffer
              (when (derived-mode-p 'codex-emash-mode 'emash-session-list-mode)
                (kill-buffer buffer)))))))))

(ert-deftest codex-emash-shows-account-usage-without-a-chat ()
  (should (commandp 'codex-emash-usage))
  (require 'codex-emash)
  (let ((codex-emash-usage-command (list (executable-find "python3") codex-emash-test--server)))
    (save-window-excursion
      (unwind-protect
          (progn
            (codex-emash-usage)
            (codex-emash-test--wait
             (lambda () (string-search "75% remaining" (buffer-string))))
            (should buffer-read-only)
            (should (string-search "5h" (buffer-string)))
            (should (string-search "7d" (buffer-string)))
            (should (string-search "100% remaining" (buffer-string)))
            (should (string-search (format-time-string "%Y-%m-%d %H:%M %Z" 1800000000)
                                   (buffer-string)))
            (call-interactively (key-binding (kbd "g")))
            (codex-emash-test--wait
             (lambda () (string-search "75% remaining" (buffer-string)))))
        (when-let* ((buffer (get-buffer "*codex-emash-usage*")))
          (kill-buffer buffer))))))

;;; codex-emash-test.el ends here
