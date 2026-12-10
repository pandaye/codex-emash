;;; codex-emash-test.el --- Codex ACP integration tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defvar codex-emash-command)
(defvar codex-emash-usage-command)
(defvar codex-emash--client)
(defvar codex-emash--commands)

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
            (should (eq (key-binding (kbd "u")) #'codex-emash-usage))
            (emash-session-open-at-point)
            (codex-emash-test--wait
             (lambda () (and codex-emash--commands emash-transcript--replaying)))
            (should-not (string-search "Past question" (buffer-string)))
            (codex-emash-test--wait
             (lambda () (and (derived-mode-p 'codex-emash-mode)
                             (string-search "Past reply" (buffer-string))
                             (not emash-transcript--busy))))
            (should (string-match-p "Test GPT · medium" (emash-transcript-mode-line)))
            (should (equal (buffer-name) "codex: Saved session"))
            (should (eq (key-binding (kbd "C-c C-u")) #'codex-emash-usage))
            (emash-composer-replace "Unsent draft")
            (emash-ui-with-transcript-write
              (save-excursion
                (goto-char (emash-ui-insert-point))
                (insert "Stale display\n")))
            (let ((connection codex-emash--client))
              (should (commandp 'codex-emash-reload))
              (codex-emash-reload)
              (should (eq connection codex-emash--client))
              (codex-emash-test--wait
               (lambda () (and (not emash-transcript--busy)
                               (string-search "Past reply" (buffer-string))))))
            (should-not (string-search "Stale display" (buffer-string)))
            (should (equal (emash-composer-text) "Unsent draft"))
            (should (string-search "Past reply" (buffer-string)))
            (goto-char (point-min))
            (search-forward "Copy")
            (should (equal (get-text-property (match-beginning 0) 'line-prefix) " "))
            (emash-composer-replace "Hello Codex")
            (emash-send-or-cancel)
            (codex-emash-test--wait
             (lambda () (= 1 (emash-composer-pending-count (current-buffer)))))
            (emash-answer-permission)
            (codex-emash-test--wait
             (lambda () (and (string-search "Denied, continuing." (buffer-string))
                             (not emash-transcript--busy))))
            (goto-char (point-min))
            (should (equal (buffer-name) "codex: Updated Codex title"))
            (should (= 1 (how-many "Hello Codex" (point-min) (point-max))))
            (should (string-empty-p (emash-composer-text)))
            (emash-ui-set-fold "tool-tool-1" nil)
            (should (string-search "Tool denied" (buffer-string)))
            (should (string-match-p "▸ .*Run a quiet command" (buffer-string)))
            (emash-ui-set-fold "tool-tool-2" nil)
            (should (string-match-p "▾ .*Run a quiet command" (buffer-string)))
            (should (string-search "$ true" (buffer-string)))
            (should (string-match-p "▸ .*Read notes.txt" (buffer-string)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (should (member '("Workspace Write" . "workspace-write") choices))
                         "Workspace Write")))
              (emash-select-mode))
            (codex-emash-test--wait
             (lambda () (and (string-search "high" (emash-transcript-mode-line))
                             (string-search "Mode selected" (buffer-string)))))
            (codex-emash-new-session temporary-file-directory)
            (codex-emash-test--wait
             (lambda () (and (derived-mode-p 'codex-emash-mode)
                             (equal (buffer-name) "codex: new-sid")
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
             (lambda () (string-search "75%" (buffer-string))))
            (should buffer-read-only)
            (should (string-search "Codex Account Quota" (buffer-string)))
            (should (string-match-p (concat "5h +"
                                           (make-string 15 ?█) (make-string 5 ?░) " +75%")
                                    (buffer-string)))
            (should (string-match-p (concat "7d +" (make-string 20 ?█) " +100%")
                                    (buffer-string)))
            (should (string-search (format-time-string "\n    Resets: %Y-%m-%d %H:%M %Z"
                                                       1800000000)
                                   (buffer-string)))
            (call-interactively (key-binding (kbd "g")))
            (codex-emash-test--wait
             (lambda () (string-search "75%" (buffer-string)))))
        (when-let* ((buffer (get-buffer "*codex-emash-usage*")))
          (kill-buffer buffer))))))

;;; codex-emash-test.el ends here
