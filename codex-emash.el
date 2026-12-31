;;; codex-emash.el --- Codex App Server backend for emash -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (emash-core "0.1.0"))
;; Keywords: tools, ai
;; URL: https://github.com/pandaye/codex-emash
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; TUI-first Codex App Server client using the shared `emash-core' interface.

;;; Code:

(require 'codex-emash-rpc)
(require 'emash-core)
(require 'seq)
(require 'subr-x)

(defcustom codex-emash-command '("codex" "app-server" "--listen" "stdio://")
  "Command and arguments for Codex App Server."
  :type '(cons string (repeat string))
  :group 'emash)

(defcustom codex-emash-usage-command nil
  "Optional App Server command for account usage.  Nil uses `codex-emash-command'."
  :type '(choice (const nil) (cons string (repeat string)))
  :group 'emash)

(defvar-local codex-emash--client nil)
(defvar-local codex-emash--ready nil)
(defvar-local codex-emash--session-id nil)
(defvar-local codex-emash--turn-id nil)
(defvar-local codex-emash--model nil)
(defvar-local codex-emash--read-only nil)
(defvar-local codex-emash--effort nil)
(defvar-local codex-emash--approval-policy nil)
(defvar-local codex-emash--sandbox nil)
(defvar-local codex-emash--list-loading nil)
(defvar-local codex-emash--next-cursor nil)
(defvar-local codex-emash--item-deltas nil)
(defvar-local codex-emash--item-delta-sizes nil)
(defvar-local codex-emash--load-all nil)
(defvar-local codex-emash--usage nil)

(defcustom codex-emash-max-rpc-pages 200
  "Maximum cursor pagination rounds for `thread/turns/list' or `model/list'."
  :type 'integer
  :group 'emash)

(defun codex-emash--append-output-delta (item-id delta)
  "Record streaming command output DELTA for ITEM-ID with bounded memory."
  (when (and (stringp item-id) (stringp delta) (not (string-empty-p delta)))
    (unless (hash-table-p codex-emash--item-delta-sizes)
      (setq codex-emash--item-delta-sizes (make-hash-table :test 'equal)))
    (let* ((cap (if (and (integerp emash-max-tool-output-chars)
                         (> emash-max-tool-output-chars 0))
                    (* 2 emash-max-tool-output-chars)
                  32768))
           (cur (gethash item-id codex-emash--item-delta-sizes 0))
           (len (length delta)))
      (when (< cur cap)
        (let ((slice (if (> (+ cur len) cap)
                         (substring delta 0 (- cap cur))
                       delta)))
          (push slice (gethash item-id codex-emash--item-deltas))
          (puthash item-id (+ cur (length slice))
                   codex-emash--item-delta-sizes))))))

(defun codex-emash--live-p ()
  (codex-emash-rpc-live-p codex-emash--client))

(defun codex-emash--request (method params success failure)
  (let ((buffer (current-buffer))
        (client codex-emash--client))
    (condition-case err
        (codex-emash-rpc-request
         client method params
         (lambda (ok result)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (when (eq client codex-emash--client)
                 (if ok (funcall success result)
                   (funcall failure (or (alist-get 'message result)
                                        "Codex App Server request failed"))))))))
      (error (funcall failure (error-message-string err))))))

(defun codex-emash--stop ()
  (when (and codex-emash--client emash-agent-current) (emash-agent-close))
  (let ((client codex-emash--client))
    (setq codex-emash--client nil codex-emash--ready nil codex-emash--turn-id nil)
    (codex-emash-rpc-stop client)))

(defun codex-emash--connect (success failure &optional command)
  (condition-case err
      (progn
        (unless (codex-emash--live-p)
          (codex-emash--stop)
          (setq codex-emash--client
                (codex-emash-rpc-start
                 (or command codex-emash-command) (current-buffer)
                 (when (derived-mode-p 'codex-emash-mode) #'codex-emash--notification)
                 (when (derived-mode-p 'codex-emash-mode) #'codex-emash--server-request)
                 #'codex-emash--connection-lost)))
        (if codex-emash--ready
            (funcall success)
          (codex-emash--request
           "initialize" '((clientInfo . ((name . "codex-emash") (version . "0.1.0"))))
           (lambda (_)
             (codex-emash-rpc-notify codex-emash--client "initialized" nil)
             (setq codex-emash--ready t)
             (funcall success))
           failure)))
    (error (funcall failure (error-message-string err)))))

(defun codex-emash--connection-lost (client text)
  (when (eq client codex-emash--client)
    (when emash-agent-current (emash-agent-close))
    (setq codex-emash--client nil codex-emash--ready nil codex-emash--turn-id nil)
    (when (and (derived-mode-p 'codex-emash-mode) emash-transcript--busy)
      (setq emash-transcript--replaying nil)
      (emash-composer-cancel-pending-for-buffer (current-buffer))
      (emash-transcript-error text))))

(defun codex-emash--item (item replay)
  (let-alist item
    (pcase .type
      ("userMessage"
       (when replay
         (emash-transcript-user-message
          (mapconcat (lambda (part) (or (alist-get 'text part) ""))
                     .content "\n"))))
      ("agentMessage"
       (unless (and (not replay) (gethash .id codex-emash--item-deltas))
         (when (stringp .text) (emash-transcript-assistant-chunk .text))))
      ("reasoning"
       (unless (and (not replay) (gethash .id codex-emash--item-deltas))
         (let ((text (string-join (append (or (and (> (length .summary) 0) .summary) .content) nil) "\n")))
           (unless (string-empty-p text) (emash-transcript-thought-chunk text)))))
      ((or "commandExecution" "fileChange" "mcpToolCall" "dynamicToolCall"
           "collabAgentToolCall" "webSearch")
       (let* ((changes (mapconcat
                        (lambda (change)
                          (let-alist change (format "%s\n%s" .path (or .diff ""))))
                        .changes "\n"))
              (raw-output
               (or .aggregatedOutput
                   (when-let* ((parts (gethash .id codex-emash--item-deltas)))
                     (mapconcat #'identity (reverse parts) ""))))
              (body (emash-transcript-truncate-output
                     (string-join
                      (delq nil (list (and .command (concat "$ " .command))
                                      raw-output
                                      (unless (string-empty-p changes) changes)
                                      .error.message))
                      "\n"))))
         (when (member .status '("completed" "failed" "declined" "interrupted"))
           (remhash .id codex-emash--item-deltas)
           (when (hash-table-p codex-emash--item-delta-sizes)
             (remhash .id codex-emash--item-delta-sizes)))
         (emash-transcript-upsert-tool-card
          .id :title (or .command .tool .query
                         (and (> (length .changes) 0) (alist-get 'path (elt .changes 0)))
                         .type)
          :status (pcase .status
                    ("completed" "completed")
                    ((or "failed" "declined" "interrupted") "failed")
                    (_ "pending"))
          :body body))))))

;;; Delegated reviews

(defvar-local codex-emash--review-round nil)
(defvar-local codex-emash--review-answer nil)

(defun codex-emash--review-fail (job n text)
  (when (emash-agent-active-p job n)
    (emash-agent-update job n 'error "review_failed")
    (emash-transcript-error text)))

(defun codex-emash-agent-cancel (job n)
  (with-current-buffer (emash-agent-task-buffer job)
    (cond
     (codex-emash--turn-id
      (codex-emash--request
       "turn/interrupt" `((threadId . ,codex-emash--session-id)
                          (turnId . ,codex-emash--turn-id))
       #'ignore (lambda (_) (emash-agent-update job n 'error "interrupt_failed"))))
     ;; A submitted turn without an ID will interrupt in its response callback.
     ((not (equal n codex-emash--review-round))
      (emash-agent-update job n 'cancelled)))))

(defun codex-emash--title (text)
  "Keep TEXT compact even when Codex returns a whole prompt."
  (when-let* ((line (emash-transcript-single-line-title text))
              ((not (string-empty-p line))))
    (truncate-string-to-width line 72 nil nil "…")))

(defun codex-emash--agent-read-only-p (job)
  "Return non-nil when delegated JOB uses `read-only' access."
  (eq (plist-get (emash-agent-task-profile job) :access) 'read-only))

(defun codex-emash--disable-emash-mcp-config (config)
  "Return `mcp_servers' overrides disabling only `emash' in CONFIG."
  (seq-map (lambda (entry) (list (car entry) '(enabled . :false)))
           (seq-filter (lambda (entry)
                         (let ((key (car entry)))
                           (and (or (symbolp key) (stringp key))
                                (equal (if (symbolp key) (symbol-name key) key)
                                       "emash"))))
                       (alist-get 'mcp_servers config))))

(defun codex-emash-agent-send (job n text)
  (with-current-buffer (emash-agent-task-buffer job)
    (unless (and (codex-emash--live-p) (not codex-emash--turn-id)
                 (equal codex-emash--session-id (emash-agent-task-session job)))
      (error "Review thread unavailable"))
    (setq codex-emash--review-round n codex-emash--review-answer nil
          emash-transcript--busy t codex-emash--usage nil)
    (clrhash codex-emash--item-deltas)
    (emash-transcript-user-message text)
    (let* ((read-only (codex-emash--agent-read-only-p job))
           (approval (if read-only "never" "on-request"))
           (sandbox-policy (if read-only
                               '((type . "readOnly") (networkAccess . :false))
                             '((type . "workspaceWrite")))))
      (codex-emash--request
       "turn/start"
       (append `((threadId . ,codex-emash--session-id)
                 (approvalPolicy . ,approval)
                 (sandboxPolicy . ,sandbox-policy)
                 (input . [((type . "text") (text . ,text) (text_elements . []))]))
               (when codex-emash--model `((model . ,codex-emash--model)))
               (when codex-emash--effort `((effort . ,codex-emash--effort))))
       (lambda (res)
         (setq codex-emash--turn-id (alist-get 'id (alist-get 'turn res)))
         (cond ((not codex-emash--turn-id) (emash-agent-update job n 'error "missing_turn"))
               ((eq (emash-agent-task-status job) 'cancelling)
                (codex-emash-agent-cancel job n))
               (t
                (when (= n 1)
                  (codex-emash--request
                   "thread/name/set" `((threadId . ,codex-emash--session-id)
                                       (name . ,emash-transcript--title))
                   #'ignore (lambda (err) (message "Codex review title: %s" err))))
                (emash-agent-update job n 'progress))))
       (lambda (_) (emash-agent-update job n 'error "turn_start_failed"))))))

(defun codex-emash--review-open (job n text config fail)
  (let* ((dir (emash-agent-task-cwd job))
         (read-only (codex-emash--agent-read-only-p job))
         (sandbox (if read-only "read-only" "workspace-write"))
         (expected-sandbox (if read-only "readOnly" "workspaceWrite"))
         (approval (if read-only "never" "on-request"))
         (disabled (codex-emash--disable-emash-mcp-config config))
         (thread-config (append (when disabled `((mcp_servers . ,disabled)))
                                '((features . ((apps . :false))))
                                (when codex-emash--effort
                                  `((model_reasoning_effort . ,codex-emash--effort))))))
    (codex-emash--request
     "thread/start"
     (append `((cwd . ,dir)
               (sandbox . ,sandbox)
               (approvalPolicy . ,approval)
               (config . ,thread-config))
             (when codex-emash--model `((model . ,codex-emash--model))))
     (lambda (res)
       (when (emash-agent-active-p job n)
         (let-alist res
           (if (not (and (stringp .thread.id)
                         (file-equal-p .thread.cwd dir)
                         (equal .sandbox.type expected-sandbox)
                         (or (not read-only)
                             (and (equal .model codex-emash--model)
                                  (equal .approvalPolicy "never")
                                  (eq .sandbox.networkAccess :false)))))
               (funcall fail "Review policy or model mismatch")
             (setq codex-emash--session-id .thread.id)
             (setf (emash-agent-task-session job) .thread.id)
             (codex-emash-agent-send job n text)))))
     fail)))

(defun codex-emash-agent-start (job n text)
  (with-current-buffer (generate-new-buffer (format "codex: %s" (emash-agent-task-name job)))
    (setq default-directory (emash-agent-task-cwd job))
    (codex-emash-mode)
    (emash-agent-bind job)
    (let* ((profile (emash-agent-task-profile job))
           (req-model (plist-get profile :model))
           (req-effort (plist-get profile :effort)))
      (setq-local emash-auto-approve-policy nil)
      (setq codex-emash--model req-model
            codex-emash--effort req-effort
            codex-emash--read-only (codex-emash--agent-read-only-p job))
      (emash-transcript-set-title (or (codex-emash--title (emash-agent-task-title job))
                                      (emash-agent-task-name job)))
      (let ((fail (lambda (msg) (codex-emash--review-fail job n msg))))
        (codex-emash--connect
         (lambda ()
           (codex-emash--models
            nil nil
            (lambda (models)
              (when (emash-agent-active-p job n)
                (let* ((model (if req-model
                                  (seq-find (lambda (m)
                                              (equal (alist-get 'model m) req-model))
                                            models)
                                (or (seq-find (lambda (m)
                                                (eq (alist-get 'isDefault m) t))
                                              models)
                                    (car models))))
                       (resolved-model (and model (alist-get 'model model)))
                       (supported (alist-get 'supportedReasoningEfforts model))
                       (effort-ok (if req-effort
                                      (seq-some (lambda (eff)
                                                  (equal req-effort
                                                         (alist-get 'reasoningEffort eff)))
                                                supported)
                                    t))
                       (resolved-effort
                        (or req-effort
                            (alist-get 'defaultReasoningEffort model)
                            (and (> (length supported) 0)
                                 (alist-get 'reasoningEffort (elt supported 0))))))
                  (if (or (not (stringp resolved-model)) (not effort-ok))
                      (funcall fail "Unknown review model or effort")
                    (setq codex-emash--model resolved-model
                          codex-emash--effort resolved-effort)
                    (codex-emash--request
                     "config/read" `((cwd . ,default-directory))
                     (lambda (res)
                       (when (emash-agent-active-p job n)
                         (codex-emash--review-open job n text (alist-get 'config res) fail)))
                     fail)))))
            fail))
         fail)))))

(emash-agent-register-backend 'codex
                              :access-modes '(read-only workspace-write)
                              :available (lambda () (executable-find (car codex-emash-command)))
                              :start #'codex-emash-agent-start
                              :send #'codex-emash-agent-send
                              :cancel #'codex-emash-agent-cancel)

(emash-topics-register-backend 'codex
                               :label "Codex"
                               :available (lambda () (executable-find (car codex-emash-command)))
                               :open #'codex-emash-open-session
                               :new #'codex-emash-new-session
                               :list-sessions-fn #'codex-emash)

(defun codex-emash--notification (notification)
  (let-alist (alist-get 'params notification)
    (when (and codex-emash--session-id (equal .threadId codex-emash--session-id)
               (not emash-transcript--replaying)
               (or (not emash-agent-current)
                   (and codex-emash--turn-id
                        (equal (or .turnId .turn.id) codex-emash--turn-id))))
      (pcase (alist-get 'method notification)
        ("thread/name/updated" (emash-transcript-set-title (codex-emash--title .threadName)))
        ("turn/started"
         (setq codex-emash--turn-id .turn.id emash-transcript--busy t))
        ("item/started"
         (unless (member .item.type '("agentMessage" "reasoning" "userMessage"))
           (codex-emash--item .item nil)))
        ("item/completed"
         (when (and emash-agent-current (equal .item.type "agentMessage")
                    (not (equal .item.phase "commentary")))
           (setq codex-emash--review-answer .item.text))
         (codex-emash--item .item nil))
        ("item/agentMessage/delta"
         (puthash .itemId t codex-emash--item-deltas)
         (emash-transcript-assistant-chunk .delta))
        ((or "item/reasoning/summaryTextDelta" "item/reasoning/textDelta")
         (let* ((summary (equal (alist-get 'method notification) "item/reasoning/summaryTextDelta"))
                (previous (gethash .itemId codex-emash--item-deltas)))
           (when (or (null previous) (eq previous (if summary 'summary 'content)))
             (puthash .itemId (if summary 'summary 'content) codex-emash--item-deltas)
             (emash-transcript-thought-chunk .delta))))
        ("item/commandExecution/outputDelta"
         (codex-emash--append-output-delta .itemId .delta))
        ("thread/tokenUsage/updated"
         (setq codex-emash--usage .tokenUsage.last
               emash-transcript--ctx-used .tokenUsage.last.totalTokens
               emash-transcript--ctx-size .tokenUsage.modelContextWindow)
         (force-mode-line-update))
        ("turn/completed"
         (setq codex-emash--turn-id nil)
         (emash-composer-cancel-pending-for-buffer (current-buffer))
         (when emash-agent-current
           (let ((event (cond ((equal .turn.status "interrupted") 'cancelled)
                              ((and (equal .turn.status "completed") (not .turn.error)
                                    (stringp codex-emash--review-answer)) 'completed)
                              (t 'error))))
             (emash-agent-update emash-agent-current codex-emash--review-round event
                                 (if (eq event 'completed) codex-emash--review-answer
                                   "review_failed"))))
         (if .turn.error.message
             (emash-transcript-error .turn.error.message)
           (emash-transcript-finish-turn (alist-get 'totalTokens codex-emash--usage)
                                         (alist-get 'outputTokens codex-emash--usage)
                                         .turn.status)))))))

(defun codex-emash--server-request (client request)
  (let-alist request
    (let* ((id .id)
           (buf (current-buffer))
           (job emash-agent-current)
           (round codex-emash--review-round)
           (permissions (equal .method "item/permissions/requestApproval"))
           (grants .params.permissions)
           (reply
            (lambda (decision)
              (when (codex-emash-rpc-live-p client)
                (codex-emash-rpc-respond
                 client id
                 (if permissions
                     `((permissions . ,(if (and grants (equal decision "accept"))
                                           grants (make-hash-table)))
                       (scope . "turn"))
                   `((decision . ,decision))))))))
      (cond
       ((not (member .method '("item/commandExecution/requestApproval"
                               "item/fileChange/requestApproval"
                               "item/permissions/requestApproval")))
        (codex-emash-rpc-error client id -32601 "Method not supported"))
       ((and job (codex-emash--agent-read-only-p job))
        (funcall reply "decline"))
       ((or (and job (not (emash-agent-active-p job round)))
            (not (and codex-emash--session-id (equal .params.threadId codex-emash--session-id)
                      (or (null codex-emash--turn-id)
                          (equal .params.turnId codex-emash--turn-id)))))
        (funcall reply "cancel"))
       (t
        (let* ((title (or .params.command .params.reason
                          (if grants (json-serialize grants) "Codex approval")))
               (detail (if (and .params.command .params.reason
                                (not (equal .params.command .params.reason)))
                           (format "%s\n%s" .params.reason .params.command)
                         title))
               (choices (append '(("Approve once" . "accept"))
                                (unless permissions '(("Approve for session" . "acceptForSession")))
                                '(("Reject" . "decline") ("Cancel turn" . "cancel"))))
               (item nil)
               (finish
                (lambda (decision)
                  (when item
                    (setq emash-composer--pending-interactions
                          (remq item emash-composer--pending-interactions)))
                  (when (buffer-live-p buf)
                    (with-current-buffer buf (force-mode-line-update)))
                  (funcall reply decision)
                  (when (and job round
                             (buffer-live-p buf)
                             (eq (emash-agent-task-status job) 'waiting-user)
                             (zerop (emash-composer-pending-count buf))
                             (buffer-local-value 'codex-emash--turn-id buf))
                    (emash-agent-update job round 'progress)))))
          (when job
            (emash-agent-update job round 'permission))
          (setq item
                (list :id id :tag 'codex :kind 'approval
                      :buffer buf :title title :detail detail
                      :choices choices
                      :on-decision finish
                      :cancel-fn (lambda (_) (funcall finish "cancel"))
                      :prompt-fn
                      (lambda (_)
                        (let ((decision "cancel"))
                          (unwind-protect
                              (when (codex-emash-rpc-live-p client)
                                (let ((prompt (format "Codex permission [%s]: " title)))
                                  (setq decision
                                        (or (cdr (assoc
                                                  (if emash-composer-permission-reader
                                                      (funcall emash-composer-permission-reader
                                                               prompt (mapcar #'car choices))
                                                    (completing-read prompt choices nil t))
                                                  choices))
                                            "cancel"))))
                            (funcall finish decision))))))
          (emash-composer-enqueue-or-prompt item)))))))

(defun codex-emash--mode-line-items ()
  (list (when codex-emash--model
          (propertize codex-emash--model 'face 'emash-prompt-face))
        codex-emash--effort
        (when codex-emash--read-only "read-only")))

(defun codex-emash--select-config (category)
  (when emash-agent-current (user-error "This review is managed by Emash delegation"))
  (unless (and codex-emash--session-id (codex-emash--live-p))
    (user-error "No connected Codex session"))
  (if (equal category "mode")
      (let* ((choices '(("Use configured defaults" . "default")
                        ("Read Only" . "readOnly")
                        ("Workspace Write" . "workspaceWrite")
                        ("Ask as needed" . "on-request")
                        ("Ask for untrusted commands" . "untrusted")
                        ("Never ask" . "never")))
             (choice (completing-read "Codex permission: " choices nil t)))
        (pcase (cdr (assoc choice choices))
          ("default" (setq codex-emash--sandbox nil codex-emash--approval-policy nil))
          ((and (or "readOnly" "workspaceWrite") sandbox)
           (setq codex-emash--sandbox sandbox))
          ((and (pred stringp) policy)
           (setq codex-emash--approval-policy policy))))
    (let ((buf (current-buffer)))
      (codex-emash--models
       nil nil
       (lambda (models)
         ;; Defer minibuffer prompt out of the RPC process filter so it never
         ;; deadlocks `rimel' / `read-key' or blocks process I/O.
         (run-at-time
          0 nil
          (lambda ()
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (if (or (> (minibuffer-depth) 0)
                        (and (fboundp 'emash-composer--busy-reading-key-p)
                             (emash-composer--busy-reading-key-p)))
                    (message "Codex: finish current input, then retry C-c C-m / C-c C-e")
                  (let ((model (seq-find (lambda (entry)
                                           (equal (alist-get 'model entry) codex-emash--model))
                                         models)))
                    (if (equal category "model")
                        (let* ((ids (mapcar (lambda (entry) (alist-get 'model entry)) models))
                               (id (completing-read "Codex model: " ids nil t)))
                          (when-let* ((entry (seq-find (lambda (entry)
                                                         (equal (alist-get 'model entry) id))
                                                       models)))
                            (setq codex-emash--model id
                                  codex-emash--effort (alist-get 'defaultReasoningEffort entry))))
                      (let* ((efforts (seq-map (lambda (entry) (alist-get 'reasoningEffort entry))
                                               (alist-get 'supportedReasoningEfforts model)))
                             (choice (and efforts (completing-read "Codex effort: " efforts nil t))))
                        (when (member choice efforts) (setq codex-emash--effort choice))))
                    (force-mode-line-update))))))))))))

(defun codex-emash--valid-next-cursor-p (next prev page)
  "Return non-nil when NEXT is a new non-empty cursor within PAGE cap."
  (and (stringp next)
       (not (string-empty-p next))
       (not (equal next prev))
       (< page codex-emash-max-rpc-pages)))

(defun codex-emash--models (cursor models callback &optional failure page)
  (let ((page (or page 0)))
    (codex-emash--request
     "model/list" (when cursor `((cursor . ,cursor)))
     (lambda (result)
       (let-alist result
         (let ((all (append models .data nil)))
           (if (codex-emash--valid-next-cursor-p .nextCursor cursor page)
               (codex-emash--models .nextCursor all callback failure (1+ page))
             (funcall callback all)))))
     (or failure (lambda (text) (message "Codex: %s" text))))))

(defun codex-emash--render-history (thread turns)
  (let* ((draft (emash-composer-text))
         (inhibit-read-only t)
         (inhibit-redisplay t)
         (max-turns (and (not codex-emash--load-all)
                         (boundp 'emash-max-replay-turns)
                         (integerp emash-max-replay-turns)
                         (> emash-max-replay-turns 0)
                         emash-max-replay-turns))
         (total (length turns))
         (hidden (if (and max-turns (> total max-turns))
                     (- total max-turns)
                   0))
         (visible-turns (if (> hidden 0) (nthcdr hidden turns) turns)))
    (erase-buffer)
    (emash-transcript-reset-state)
    (emash-composer-setup)
    (emash-composer-replace draft)
    (setq emash-transcript--replaying t)
    (when (> hidden 0)
      (emash-transcript-insert-hidden-notice
       (format "… %d earlier %s hidden (showing latest %d; press C-u C-c C-r to load all) …\n\n"
               hidden (if (= hidden 1) "turn" "turns") max-turns)))
    (dolist (turn visible-turns)
      (dolist (item (append (alist-get 'items turn) nil))
        (codex-emash--item item t))
      (emash-transcript-finish-turn))
    ;; Live buffers from older versions cached cumulative usage.
    (setq emash-transcript--replaying nil
          codex-emash--load-all nil
          emash-transcript--ctx-used (alist-get 'totalTokens codex-emash--usage))
    (if-let* ((title (or (codex-emash--title (alist-get 'name thread))
                         emash-transcript--title
                         (codex-emash--title (alist-get 'preview thread)))))
        (emash-transcript-set-title title)
      (codex-emash--update-buffer-title nil))
    (emash-transcript-finish-turn)))

(defun codex-emash--read-history (callback fail)
  (codex-emash--request
   "thread/read" `((threadId . ,codex-emash--session-id))
   (lambda (result)
     (let-alist result
       (if (equal .thread.historyMode "paginated")
           (codex-emash--read-turns .thread nil nil callback fail 0)
         (codex-emash--request
          "thread/read" `((threadId . ,codex-emash--session-id) (includeTurns . t))
          (lambda (history)
            (let-alist history
              (funcall callback .thread (append .thread.turns nil))))
          fail))))
   fail))

(defun codex-emash--read-turns (thread cursor turns callback fail &optional page)
  (let ((page (or page 0)))
    (codex-emash--request
     "thread/turns/list"
     (append `((threadId . ,codex-emash--session-id) (sortDirection . "asc")
               (itemsView . "full") (limit . 50))
             (when cursor `((cursor . ,cursor))))
     (lambda (result)
       (let-alist result
         (let ((all (nconc turns (append .data nil))))
           (if (codex-emash--valid-next-cursor-p .nextCursor cursor page)
               (codex-emash--read-turns thread .nextCursor all callback fail (1+ page))
             (funcall callback thread all)))))
     fail)))

(defun codex-emash--update-buffer-title (title)
  "Name the chat buffer after TITLE, falling back to the short session ID."
  (unless emash-agent-current
    (when (and codex-emash--session-id title)
      (emash-topics-update-session-title 'codex codex-emash--session-id title))
    (when (or codex-emash--session-id title)
      (let* ((target (format "codex: %s"
                             (emash-chat-short-title (or codex-emash--session-id "session")
                                                     title)))
             (name (generate-new-buffer-name target (buffer-name))))
        (unless (equal name (buffer-name))
          (rename-buffer name))))))

(define-derived-mode codex-emash-mode emash-mode "Codex"
  "Chat with Codex App Server."
  (setq-local codex-emash--item-deltas (make-hash-table :test 'equal)
              codex-emash--item-delta-sizes (make-hash-table :test 'equal)
              emash-transcript-title-fn #'codex-emash--update-buffer-title
              emash-transcript-mode-line-fn #'codex-emash--mode-line-items
              emash-chat--send-fn #'codex-emash-send-or-cancel
              emash-chat--cancel-fn #'codex-emash-cancel
              emash-chat--reload-fn #'codex-emash-reload-session
              emash-chat--sessions-fn #'codex-emash
              emash-chat--kill-fn #'codex-emash--stop
              emash-chat--select-model-fn (lambda () (codex-emash--select-config "model"))
              emash-chat--select-effort-fn (lambda () (codex-emash--select-config "thought_level"))
              emash-chat--select-mode-fn (lambda () (codex-emash--select-config "mode"))))

(keymap-set codex-emash-mode-map "C-c C-t" #'undefined)
(keymap-set codex-emash-mode-map "C-c C-u" #'codex-emash-usage)

(defun codex-emash-cancel ()
  "Ask Codex to cancel the active turn."
  (interactive)
  (unless (and codex-emash--turn-id (codex-emash--live-p))
    (user-error "No active Codex turn"))
  (codex-emash--request
   "turn/interrupt" `((threadId . ,codex-emash--session-id) (turnId . ,codex-emash--turn-id))
   #'ignore (lambda (text) (message "Codex: %s" text))))

(defun codex-emash-send-or-cancel (&optional _arg)
  "Send the composer text or cancel an active turn when the composer is empty."
  (interactive)
  (when emash-agent-current (user-error "This review is managed by Emash delegation"))
  (unless (and codex-emash--session-id (codex-emash--live-p))
    (user-error "No connected Codex session"))
  (when codex-emash--read-only
    (user-error "Codex session is read-only. Close it in the other client, then press C-c C-r"))
  (let* ((draft (emash-composer-text))
         (text (string-trim draft)))
    (cond
     (emash-transcript--replaying (user-error "Codex is loading session history"))
     (emash-transcript--busy
      (if (string-empty-p text) (codex-emash-cancel)
        (user-error "A Codex turn is already running")))
     ((string-empty-p text) (user-error "Enter a message"))
     (t
      (emash-composer-record-history text)
      (emash-composer-clear)
      (emash-transcript-user-message text)
      (clrhash codex-emash--item-deltas)
      (when (hash-table-p codex-emash--item-delta-sizes)
        (clrhash codex-emash--item-delta-sizes))
      (setq emash-transcript--busy t codex-emash--usage nil)
      (force-mode-line-update)
      (let ((payload-text (emash-topics-prepare-prompt text)))
        (codex-emash--request
         "turn/start"
         (append `((threadId . ,codex-emash--session-id)
                   (input . [((type . "text") (text . ,payload-text) (text_elements . []))]))
                 (when codex-emash--model `((model . ,codex-emash--model)))
                 (when codex-emash--effort `((effort . ,codex-emash--effort)))
                 (when codex-emash--approval-policy
                   `((approvalPolicy . ,codex-emash--approval-policy)))
                 (when codex-emash--sandbox
                   `((sandboxPolicy . ((type . ,codex-emash--sandbox))))))
         (lambda (result)
           (when emash-transcript--busy
             (setq codex-emash--turn-id (alist-get 'id (alist-get 'turn result)))))
         (lambda (error-text)
           (emash-composer-cancel-pending-for-buffer (current-buffer))
           (emash-transcript-error error-text)
           (when (string-empty-p (emash-composer-text))
             (emash-composer-replace draft)))))))))

(defun codex-emash--open-thread (session-id cwd success fail)
  (if session-id
      (codex-emash--request
       "thread/read" `((threadId . ,session-id))
       (lambda (result)
         (let-alist result
           (codex-emash--request
            "thread/resume"
            (append `((threadId . ,session-id) (excludeTurns . t))
                    (when .thread.model `((model . ,.thread.model)))
                    (when .thread.modelProvider `((modelProvider . ,.thread.modelProvider)))
                    (when .thread.reasoningEffort
                      `((config . ((model_reasoning_effort . ,.thread.reasoningEffort))))))
            (lambda (resumed)
              (setq codex-emash--read-only nil)
              (funcall success resumed))
            (lambda (text)
              (if (equal text (format "thread %s already has an active writer" session-id))
                  (progn
                    (setq codex-emash--read-only t)
                    (message "Codex session is open elsewhere. Showing saved history read-only")
                    (funcall success
                             `((thread . ,.thread)
                               (model . ,.thread.model)
                               (reasoningEffort . ,.thread.reasoningEffort))))
                (funcall fail text))))))
       fail)
    (codex-emash--request "thread/start" `((cwd . ,cwd)) success fail)))

(defun codex-emash--chat (cwd &optional session-id title on-created)
  (setq cwd (file-name-as-directory (expand-file-name cwd)))
  (unless (and (not (file-remote-p cwd)) (file-directory-p cwd))
    (user-error "Codex requires an existing local directory: %s" cwd))
  (if-let* ((existing
             (and session-id
                  (seq-find (lambda (buffer)
                              (with-current-buffer buffer
                                (and (derived-mode-p 'codex-emash-mode)
                                     (equal codex-emash--session-id session-id)
                                     (codex-emash--live-p))))
                            (buffer-list)))))
      (progn
        (pop-to-buffer existing)
        (unless emash-transcript--title
          (emash-transcript-set-title (codex-emash--title title))))
    (pop-to-buffer (generate-new-buffer "codex: connecting"))
    (setq default-directory cwd)
    (codex-emash-mode)
    (setq codex-emash--session-id session-id
          emash-transcript--busy t
          emash-transcript--replaying (and session-id t))
    (emash-transcript-set-title (codex-emash--title title))
    (let ((fail (lambda (text)
                  (setq emash-transcript--replaying nil)
                  (codex-emash--stop)
                  (emash-transcript-error text))))
      (codex-emash--connect
       (lambda ()
         (codex-emash--open-thread
          session-id cwd
          (lambda (result)
            (let-alist result
              (if (not (stringp .thread.id))
                  (funcall fail "Codex returned no thread ID")
                (setq codex-emash--session-id .thread.id
                      codex-emash--model .model
                      codex-emash--effort .reasoningEffort
                      default-directory (file-name-as-directory (or .thread.cwd cwd)))
                (if session-id
                    (progn
                      (emash-topics-attach-buffer 'codex .thread.id default-directory
                                                  emash-transcript--title)
                      (codex-emash--read-history #'codex-emash--render-history fail))
                  (emash-transcript-set-title (codex-emash--title .thread.name))
                  (codex-emash--update-buffer-title emash-transcript--title)
                  (when (functionp on-created)
                    (funcall on-created .thread.id default-directory
                             emash-transcript--title))
                  (emash-topics-attach-buffer 'codex .thread.id default-directory
                                              emash-transcript--title)
                  (emash-transcript-finish-turn)))))
          fail))
       fail))))

;;;###autoload
(defun codex-emash-new-session (&optional cwd on-created)
  "Start a Codex session in CWD or the current project.
When ON-CREATED is non-nil, calls (ON-CREATED SESSION-ID CWD TITLE)."
  (interactive (list (when current-prefix-arg (read-directory-name "Codex directory: "))))
  (codex-emash--chat (or cwd (emash-chat-default-cwd)) nil nil on-created))

;;;###autoload
(defun codex-emash-open-session (session-id &optional cwd title)
  "Open Codex SESSION-ID and replay its history."
  (interactive (list (read-string "Codex session ID: ")
                     (read-directory-name "Session directory: ")))
  (when (string-empty-p session-id) (user-error "Enter a Codex session ID"))
  (codex-emash--chat (or cwd (emash-chat-default-cwd)) session-id title))

(defun codex-emash--session-list-help ()
  (concat "   [RET: open  c: new  t: topic  u: usage  g: refresh"
          (when codex-emash--next-cursor "  m: more")
          "  q: quit]\n"))

(defun codex-emash--list-page (&optional more)
  (unless codex-emash--list-loading
    (setq codex-emash--list-loading t)
    (let* ((cursor (and more codex-emash--next-cursor))
           (fail (lambda (text)
                   (setq codex-emash--list-loading nil)
                   (unless emash-session--items
                     (emash-session-render nil :backend 'codex
                                           :heading "Codex Sessions"
                                           :help (codex-emash--session-list-help)
                                           :empty-message (format "  %s\n" text)))
                   (message "Codex: %s" text))))
      (codex-emash--connect
       (lambda ()
         (codex-emash--request
          "thread/list" (when cursor `((cursor . ,cursor)))
          (lambda (result)
            (let-alist result
              (setq codex-emash--list-loading nil
                    codex-emash--next-cursor .nextCursor)
              (emash-session-render
               (append (and cursor emash-session--items)
                       (seq-map (lambda (item)
                                  (let-alist item
                                    (list :id .id :cwd .cwd
                                          :title (or (codex-emash--title .name)
                                                     (codex-emash--title .preview) .id)
                                          :updated (and .updatedAt (* 1000 .updatedAt)))))
                                .data))
               :backend 'codex
               :heading "Codex Sessions"
               :help (codex-emash--session-list-help))
              (when emash-session--items (forward-line 1))))
          fail))
       fail))))

(defun codex-emash--more ()
  (interactive)
  (when codex-emash--next-cursor (codex-emash--list-page t)))

;;;###autoload
(defun codex-emash ()
  "Browse Codex sessions using the emash session list."
  (interactive)
  (let ((cwd (if (file-remote-p default-directory) (expand-file-name "~")
               (emash-chat-default-cwd))))
    (pop-to-buffer (get-buffer-create "*codex-emash-sessions*"))
    (unless (derived-mode-p 'emash-session-list-mode)
      (emash-session-list-mode)
      (setq-local emash-session--backend 'codex
                  emash-session--open-fn #'codex-emash-open-session
                  emash-session--new-fn #'codex-emash-new-session
                  emash-session--refresh-fn #'codex-emash--list-page)
      (let ((map (make-sparse-keymap)))
        (set-keymap-parent map emash-session-list-mode-map)
        (define-key map (kbd "m") #'codex-emash--more)
        (define-key map (kbd "u") #'codex-emash-usage)
        (use-local-map map))
      (add-hook 'kill-buffer-hook #'codex-emash--stop nil t)
      (emash-session-render nil :backend 'codex
                            :heading "Codex Sessions"
                            :help (codex-emash--session-list-help)
                            :empty-message "  Loading sessions…\n"))
    (setq default-directory (file-name-as-directory cwd)
          emash-session--cwd default-directory)
    (codex-emash--list-page)))

;;;###autoload
(defun codex-emash-disconnect ()
  "Disconnect the current Codex buffer while keeping its transcript."
  (interactive)
  (unless codex-emash--client (user-error "No Codex connection in this buffer"))
  (when (derived-mode-p 'codex-emash-mode)
    (emash-composer-cancel-pending-for-buffer (current-buffer))
    (setq emash-transcript--replaying nil)
    (emash-transcript-finish-turn nil nil "disconnected"))
  (setq codex-emash--list-loading nil)
  (codex-emash--stop))

(defun codex-emash--usage-bar (remaining)
  "Render a 20-cell terminal progress bar for REMAINING percent."
  (let* ((percent (max 0 (min 100 remaining)))
         (filled (round (/ percent 5.0)))
         (face (cond
                ((>= percent 50) 'emash-tool-success-face)
                ((>= percent 20) 'emash-tool-pending-face)
                (t 'emash-tool-error-face))))
    (concat (propertize (make-string filled ?█) 'face face 'font-lock-face face)
            (propertize (make-string (- 20 filled) ?░)
                        'face 'emash-meta-face 'font-lock-face 'emash-meta-face)
            (propertize (format " %3d%%" (round percent)) 'face face 'font-lock-face face))))

(defun codex-emash--usage-window (window label)
  (let-alist window
    (when (numberp .usedPercent)
      (insert
       (format "  %-26s %s\n"
               (cond
                ((not (natnump .windowDurationMins)) label)
                ((zerop (% .windowDurationMins 1440))
                 (format "%dd" (/ .windowDurationMins 1440)))
                ((zerop (% .windowDurationMins 60))
                 (format "%dh" (/ .windowDurationMins 60)))
                (t (format "%dm" .windowDurationMins)))
               (codex-emash--usage-bar (- 100 .usedPercent))))
      (when (and (numberp .resetsAt) (> .resetsAt 0))
        (insert (propertize (format-time-string "    Resets: %Y-%m-%d %H:%M %Z\n" .resetsAt)
                            'face 'emash-meta-face 'font-lock-face 'emash-meta-face))))))

(defun codex-emash--usage-render (result &optional status)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "Codex Account Quota" 'face 'bold 'font-lock-face 'bold)
            (propertize "   [g: refresh  q: quit]\n"
                        'face 'emash-meta-face 'font-lock-face 'emash-meta-face)
            (propertize "────────────────────────────────────────────────────────\n\n"
                        'face 'emash-divider-face 'font-lock-face 'emash-divider-face))
    (if status
        (insert status "\n")
      (let ((start (point))
            (snapshots (or (alist-get 'rateLimitsByLimitId result)
                           (when-let* ((limit (alist-get 'rateLimits result)))
                             (list (cons 'codex limit))))))
        (dolist (entry snapshots)
          (let-alist (cdr entry)
            (let ((heading-start (point)))
              (insert (propertize (or .limitName .limitId (symbol-name (car entry)))
                                  'face 'emash-prompt-face 'font-lock-face 'emash-prompt-face)
                      "\n")
              (let ((section-start (point)))
                (codex-emash--usage-window .primary "Primary")
                (codex-emash--usage-window .secondary "Secondary")
                (cond
                 ((eq .credits.unlimited t) (insert (format "  %-26s unlimited\n" "Credits")))
                 (.credits.balance (insert (format "  %-26s %s\n" "Credits" .credits.balance))))
                (if (= (point) section-start)
                    (delete-region heading-start section-start)
                  (insert "\n"))))))
        (when (= (point) start)
          (insert "Codex returned no account quota data.\n"))))
    (goto-char (point-min))))

(define-derived-mode codex-emash-usage-mode special-mode "Codex-Usage"
  "Display the Codex account's usage limits."
  (setq-local truncate-lines nil
              word-wrap t)
  (add-hook 'kill-buffer-hook #'codex-emash--stop nil t)
  (add-hook 'change-major-mode-hook #'codex-emash--stop nil t))

;;;###autoload
(defun codex-emash-usage ()
  "Display Codex account quotas and reset times."
  (interactive)
  (pop-to-buffer (get-buffer-create "*codex-emash-usage*"))
  (unless (derived-mode-p 'codex-emash-usage-mode)
    (codex-emash-usage-mode))
  (codex-emash--stop)
  (codex-emash--usage-render nil "Fetching account usage…")
  (setq default-directory (expand-file-name "~/"))
  (let ((fail (lambda (text)
                (codex-emash--stop)
                (codex-emash--usage-render nil text))))
    (codex-emash--connect
     (lambda ()
       (codex-emash--request
        "account/rateLimits/read" nil
        (lambda (result)
          (codex-emash--stop)
          (codex-emash--usage-render result))
        fail))
     fail codex-emash-usage-command)))

(keymap-set codex-emash-usage-mode-map "g" #'codex-emash-usage)

(defun codex-emash-reload-session (&optional load-all)
  "Reload the current session history while preserving the draft.
With prefix argument LOAD-ALL (`C-u C-c C-r'), load all turns ignoring
`emash-max-replay-turns'."
  (interactive "P")
  (when emash-agent-current (user-error "This review is managed by Emash delegation"))
  (unless (and codex-emash--session-id (codex-emash--live-p))
    (user-error "No connected Codex session"))
  (when emash-transcript--busy
    (user-error "Wait for the current Codex operation to finish"))
  (setq emash-transcript--busy t
        emash-transcript--replaying t
        codex-emash--load-all (and load-all t))
  (let* ((fail (lambda (text)
                 (setq emash-transcript--replaying nil
                       codex-emash--load-all nil)
                 (emash-transcript-error text)))
         (refresh (lambda ()
                    (codex-emash--read-history
                     (lambda (thread turns)
                       (codex-emash--render-history thread turns)
                       (message "Codex session history reloaded"))
                     fail))))
    (if codex-emash--read-only
        (codex-emash--open-thread
         codex-emash--session-id default-directory
         (lambda (result)
           (let-alist result
             (setq codex-emash--model .model codex-emash--effort .reasoningEffort))
           (funcall refresh))
         fail)
      (funcall refresh))))

;;;###autoload
(defun codex-emash-reload ()
  "Reload emash-core, codex-emash, and the current session history."
  (interactive)
  (let ((source (or (locate-library "codex-emash.el")
                    (user-error "Cannot locate codex-emash source"))))
    (emash-core-reload)
    (load source nil t t)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'codex-emash-mode)
          (setq-local emash-transcript-title-fn #'codex-emash--update-buffer-title
                      emash-transcript-mode-line-fn #'codex-emash--mode-line-items)
          (codex-emash--update-buffer-title emash-transcript--title)
          (force-mode-line-update))))
    (when (and (derived-mode-p 'codex-emash-mode) (not emash-agent-current)
               codex-emash--session-id (codex-emash--live-p))
      (setq-local emash-chat--reload-fn #'codex-emash-reload-session)
      (codex-emash-reload-session))
    (message "Reloaded codex-emash from %s%s" source
             (if emash-transcript--busy "; reloading session history…" ""))))

(provide 'codex-emash)
;;; codex-emash.el ends here
