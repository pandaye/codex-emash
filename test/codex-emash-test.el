;;; codex-emash-test.el --- Codex App Server integration tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defvar codex-emash-command)
(defvar codex-emash-usage-command)
(defvar codex-emash--client)
(defvar codex-emash--effort)

(ert-deftest codex-emash-fragmented-rpc ()
  (require 'codex-emash)
  (let* (seen
         (conn (codex-emash-rpc--create
                :notification-handler (lambda (msg) (push (alist-get 'method msg) seen)))))
    (codex-emash-rpc--filter conn nil "{\"method\":\"")
    (let ((prefix (codex-emash-rpc-partial conn)))
      (codex-emash-rpc--filter conn nil "一")
      (should (eq prefix (cdr (codex-emash-rpc-partial conn)))))
    (codex-emash-rpc--filter conn nil "二\"}\n\n{\"method\":\"三\"}\n{")
    (codex-emash-rpc--filter conn nil "\"method\":\"四\"}\n")
    (should (equal (reverse seen) '("一二" "三" "四")))))

(ert-deftest codex-emash-command-output-chunks ()
  (require 'codex-emash)
  (with-temp-buffer
    (codex-emash-mode)
    (setq-local codex-emash--session-id "s")
    (dolist (text '("first" " second"))
      (codex-emash--notification
       `((method . "item/commandExecution/outputDelta")
         (params (threadId . "s") (itemId . "x") (delta . ,text)))))
    (should (equal (gethash "x" codex-emash--item-deltas) '(" second" "first")))
    (codex-emash--notification
     '((method . "item/completed")
       (params (threadId . "s") (item (type . "commandExecution") (id . "x")))))
    (should (string-search "first second" (buffer-string)))))

(defconst codex-emash-test--server
  (expand-file-name "fixtures/app-server.py" (file-name-directory load-file-name)))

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
            (let ((preview (plist-get (cadr emash-session--items) :title)))
              (should (string-prefix-p "Review 任务" preview))
              (should (<= (string-width preview) 72)))
            (should (eq (key-binding (kbd "u")) #'codex-emash-usage))
            (emash-session-open-at-point)
            (should emash-transcript--replaying)
            (should-not (string-search "Past question" (buffer-string)))
            (codex-emash-test--wait
             (lambda () (and (derived-mode-p 'codex-emash-mode)
                             (string-search "Past reply" (buffer-string))
                             (not emash-transcript--busy))))
            (should (string-match-p "recorded-model · medium" (emash-transcript-mode-line)))
            (should (equal (buffer-name) "codex: Saved session"))
            (should-not (string-search "Saved session" (emash-transcript-mode-line)))
            (should (eq (key-binding (kbd "C-c C-u")) #'codex-emash-usage))
            (emash-composer-replace "Unsent draft")
            (emash-ui-with-transcript-write
              (save-excursion
                (goto-char (emash-ui-insert-point))
                (insert "Stale display\n")))
            (let ((connection codex-emash--client))
              (setq codex-emash--usage '((totalTokens . 40633))
                    emash-transcript--ctx-used 638601
                    emash-transcript--ctx-size 258400)
              (should (string-search " · 247%%>" (emash-transcript-mode-line)))
              (should (commandp 'codex-emash-reload))
              (codex-emash-reload)
              (should (eq connection codex-emash--client))
              (codex-emash-test--wait
               (lambda () (and (not emash-transcript--busy)
                               (string-search "Past reply" (buffer-string))))))
            (should (string-search " · 16%%>" (emash-transcript-mode-line)))
            (should-not (string-search "Stale display" (buffer-string)))
            (should (equal (emash-composer-text) "Unsent draft"))
            (should (string-search "Past reply" (buffer-string)))
            (goto-char (point-min))
            (search-forward "Copy")
            (should (equal (get-text-property (match-beginning 0) 'line-prefix) "  "))
            (should (string-match-p "recorded-model · medium" (emash-transcript-mode-line)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (should (member "high" choices))
                         "high")))
              (emash-select-effort)
              (codex-emash-test--wait (lambda () (equal codex-emash--effort "high"))))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (should (member '("Ask as needed" . "on-request") choices))
                         "Ask as needed")))
              (emash-select-mode))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt choices &rest _)
                         (should (member '("Read Only" . "readOnly") choices))
                         "Read Only")))
              (emash-select-mode))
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
            (should-not (string-search "Updated Codex title" (emash-transcript-mode-line)))
            (should (string-search " · 25%%>" (emash-transcript-mode-line)))
            (should (= 1 (how-many "Hello Codex" (point-min) (point-max))))
            (should (string-empty-p (emash-composer-text)))
            (emash-ui-set-fold "tool-tool-1" nil)
            (should (string-search "Tool denied" (buffer-string)))
            (should (string-match-p "▸ .*true" (buffer-string)))
            (emash-ui-set-fold "tool-tool-2" nil)
            (should (string-match-p "▾ .*true" (buffer-string)))
            (should (string-search "$ true" (buffer-string)))
            (should (= 1 (how-many "Denied, continuing." (point-min) (point-max))))
            (codex-emash-new-session temporary-file-directory)
            (codex-emash-test--wait
             (lambda () (and (derived-mode-p 'codex-emash-mode)
                             (equal (buffer-name) "codex: new-sid")
                             (not emash-transcript--busy)))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-live-p buffer) (not (memq buffer existing)))
            (with-current-buffer buffer
              (when (derived-mode-p 'codex-emash-mode 'emash-session-list-mode)
                (kill-buffer buffer)))))))))

(ert-deftest codex-emash-displays-history-while-another-writer-is-active ()
  (require 'codex-emash)
  (let ((codex-emash-command (list (executable-find "python3") codex-emash-test--server))
        (process-environment (copy-sequence process-environment)))
    (setenv "CODEX_EMASH_TEST_ACTIVE_WRITER" "1")
    (save-window-excursion
      (codex-emash-open-session "saved-sid" temporary-file-directory)
      (let ((buffer (current-buffer)))
        (unwind-protect
            (progn
              (codex-emash-test--wait (lambda () (not emash-transcript--busy)))
              (should (string-search "Past reply" (buffer-string)))
              (should (string-search "read-only" (emash-transcript-mode-line)))
              (emash-composer-replace "Unsent")
              (should-error (codex-emash-send-or-cancel) :type 'user-error)
              (should (equal "Unsent" (emash-composer-text)))
              (codex-emash-reload-session)
              (codex-emash-test--wait (lambda () (not emash-transcript--busy)))
              (should (string-search "Past reply" (buffer-string))))
          (kill-buffer buffer))))))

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

(ert-deftest codex-emash-agent-review ()
  (let* ((codex-emash-command (list (executable-find "python3") codex-emash-test--server))
         (emash-agent-allowed-roots (list default-directory))
         (emash-agent-confirm nil)
         (emash-agent-profiles '(("review" :backend codex :model "recorded-model"
                                   :effort "high" :access read-only)))
         (win (selected-window))
         (id (plist-get (emash-agent-delegate "review" (expand-file-name default-directory)
                                              "one" "Review docs") :task_id))
         (job (emash-agent--get id)))
    (unwind-protect
        (progn
          (emash-agent-send id "two")
          (codex-emash-test--wait
           (lambda () (and (= (emash-agent-task-round job) 2)
                           (eq (emash-agent-task-status job) 'completed))))
          (should (eq (selected-window) win))
          (should (equal (emash-agent-task-result job) "two"))
          (should (equal (plist-get (emash-agent--snapshot job 1) :result) "one"))
          (emash-agent-send id "hold")
          (codex-emash-test--wait (lambda () (eq (emash-agent-task-status job) 'running)))
          (emash-agent-cancel id)
          (codex-emash-test--wait (lambda () (eq (emash-agent-task-status job) 'cancelled))))
      (when-let* ((buf (emash-agent-task-buffer job))) (kill-buffer buf)))))

(ert-deftest codex-emash-agent-failed-review ()
  (let ((codex-emash-command (list (executable-find "python3") codex-emash-test--server))
        (emash-agent-allowed-roots (list default-directory))
        (emash-agent-confirm nil)
        (emash-agent-profiles '(("review" :backend codex :model "recorded-model"
                                  :effort "high" :access read-only))))
    (dolist (text '("fail" "disconnect"))
      (let* ((v (emash-agent-delegate "review" (expand-file-name default-directory) text))
             (id (plist-get v :task_id))
             (job (emash-agent--get id)))
        (unwind-protect
            (progn
              (emash-agent-send id "never")
              (codex-emash-test--wait (lambda () (emash-agent-task-closed job)))
              (should (eq 'failed (emash-agent-task-status job)))
              (should (equal "cancelled" (plist-get (emash-agent--snapshot job 2) :status)))
              (should-not (emash-agent-task-result job)))
          (when-let* ((buf (emash-agent-task-buffer job))) (kill-buffer buf)))))))

;;; codex-emash-test.el ends here
