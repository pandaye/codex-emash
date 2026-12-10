;;; codex-emash.el --- Codex ACP backend for emash -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (emash-core "0.1.0") (acp "0.18.2"))
;; Keywords: tools, ai, acp
;; URL: https://github.com/pandaye/codex-emash
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; TUI-first Codex client using the shared `emash-core' interface and `acp'
;; for JSON-RPC transport.  Chat uses codex-acp; account usage is queried
;; through Codex App Server.

;;; Code:

(require 'acp)
(require 'emash-core)
(require 'map)
(require 'seq)
(require 'subr-x)

(defcustom codex-emash-command '("codex-acp")
  "Command and arguments for the Codex ACP adapter."
  :type '(cons string (repeat string))
  :group 'emash)

(defcustom codex-emash-usage-command '("codex" "app-server" "--listen" "stdio://")
  "Command and arguments for querying account usage from Codex App Server."
  :type '(cons string (repeat string))
  :group 'emash)

(defvar-local codex-emash--client nil)
(defvar-local codex-emash--ready nil)
(defvar-local codex-emash--session-id nil)
(defvar-local codex-emash--commands nil)
(defvar-local codex-emash--config-options nil)
(defvar-local codex-emash--list-loading nil)
(defvar-local codex-emash--next-cursor nil)
(defvar-local codex-emash--replay-events nil)
(defvar-local codex-emash--rendering-replay nil)

(defun codex-emash--live-p ()
  (process-live-p (map-elt codex-emash--client :process)))

(defun codex-emash--error (data)
  (let ((text (alist-get 'message data)))
    (if (equal text "Authentication required")
        "Codex authentication required. Run `codex login' and retry."
      (or text "Codex ACP request failed"))))

(defun codex-emash--request (request success failure)
  "Send REQUEST and run SUCCESS or FAILURE in the owning buffer."
  (let ((buffer (current-buffer))
        (client codex-emash--client))
    (condition-case err
        (acp-send-request
         :client client :request request
         :on-success (lambda (result)
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (when (eq client codex-emash--client)
                             (funcall success result)))))
         :on-failure (lambda (data)
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (when (eq client codex-emash--client)
                             (funcall failure (codex-emash--error data)))))))
      (error (funcall failure (error-message-string err))))))

(defun codex-emash--stop ()
  (when codex-emash--client
    (let ((client codex-emash--client))
      (setq codex-emash--client nil codex-emash--ready nil)
      (acp-shutdown :client client))))

(defun codex-emash--connect (success failure)
  "Run SUCCESS after the buffer's ACP handshake or call FAILURE."
  (unless (codex-emash--live-p)
    (codex-emash--stop)
    (setq codex-emash--client
          (acp-make-client :command (car codex-emash-command)
                           :command-params (cdr codex-emash-command)))
    (when (derived-mode-p 'codex-emash-mode)
      (let ((client codex-emash--client)
            (buffer (current-buffer)))
        (acp-subscribe-to-notifications
         :client client :buffer buffer
         :on-notification #'codex-emash--notification)
        (acp-subscribe-to-requests
         :client client :buffer buffer
         :on-request (lambda (request)
                       (codex-emash--server-request client buffer request))))))
  (if codex-emash--ready
      (funcall success)
    (codex-emash--request
     (acp-make-initialize-request :protocol-version 1
                                  :client-info '((name . "codex-emash") (version . "0.1.0")))
     (lambda (result)
       (if (equal (alist-get 'protocolVersion result) 1)
           (progn (setq codex-emash--ready t) (funcall success))
         (funcall failure "Codex adapter did not negotiate ACP v1")))
     failure)))

(defun codex-emash--notification (notification)
  (when (equal (alist-get 'method notification) "session/update")
    (let-alist (alist-get 'params notification)
      ;; A new session can publish slash commands before its response arrives.
      (when (or (null codex-emash--session-id)
                (equal .sessionId codex-emash--session-id))
        (if (and emash-transcript--replaying
                 (not codex-emash--rendering-replay)
                 (member .update.sessionUpdate
                         '("user_message_chunk" "agent_message_chunk"
                           "agent_thought_chunk" "tool_call" "tool_call_update")))
            (push notification codex-emash--replay-events)
          (pcase .update.sessionUpdate
          ("user_message_chunk"
           (let ((text (alist-get 'text (alist-get 'content .update))))
             (when (and (stringp text)
                        (or emash-transcript--replaying
                            (not emash-transcript--busy)))
               (emash-transcript-user-message text))))
          ("agent_message_chunk"
           (emash-transcript-assistant-chunk (alist-get 'text (alist-get 'content .update))))
          ("agent_thought_chunk"
           (emash-transcript-thought-chunk (alist-get 'text (alist-get 'content .update))))
          ((or "tool_call" "tool_call_update")
           (codex-emash--tool-update .update))
          ("available_commands_update"
           (setq codex-emash--commands .update.availableCommands))
          ("session_info_update"
           (emash-transcript-set-title .update.title))
          ("config_option_update"
           (setq codex-emash--config-options .update.configOptions)
           (force-mode-line-update))
          ("usage_update"
           (setq emash-transcript--ctx-used .update.used
                 emash-transcript--ctx-size .update.size)
           (force-mode-line-update))))))))

(defun codex-emash--finish-replay ()
  "Render buffered history in a single redisplay."
  (let ((events (nreverse codex-emash--replay-events))
        (inhibit-redisplay t)
        (codex-emash--rendering-replay t))
    (setq codex-emash--replay-events nil)
    (dolist (event events)
      (codex-emash--notification event))
    (setq emash-transcript--replaying nil)
    (emash-transcript-flush-stream t)))

(defun codex-emash--tool-content (item)
  (let-alist item
    (pcase .type
      ("content" .content.text)
      ("diff"
       (emash-transcript-format-diff-hunks
        (list (list .path (or .oldText "") (or .newText ""))))))))

(defun codex-emash--tool-update (update)
  (let-alist update
    (when .toolCallId
      (let* ((previous (gethash .toolCallId emash-transcript--tools))
             (title (or .title (plist-get previous :title) "Tool"))
             (status (or .status (plist-get previous :status) "pending"))
             (kind (or .kind (plist-get previous :kind)))
             (input (or (and (consp .rawInput) (map-into .rawInput 'hash-table))
                        (plist-get previous :input)))
             (location (or (seq-some (lambda (item) (alist-get 'path item)) .locations)
                           (plist-get previous :location)))
             (output (or (delq nil (seq-map #'codex-emash--tool-content .content))
                         (and (stringp .rawOutput) (list .rawOutput))
                         (plist-get previous :output)))
             (details (or (emash-transcript-format-tool-body
                           :kind kind :raw-in input :cmd (and input (gethash 'command input)))
                          location)))
        (puthash .toolCallId (list :title title :status status :kind kind :input input
                                  :location location :output output)
                 emash-transcript--tools)
        (emash-transcript-upsert-tool-card
         .toolCallId :title title :status status
         :body (string-join (if details (cons details output) output) "\n"))))))

(defun codex-emash--permission-reply (client id &optional option)
  (when (process-live-p (map-elt client :process))
    (acp-send-response
     :client client
     :response (acp-make-session-request-permission-response
                :request-id id :option-id option :cancelled (null option)))))

(defun codex-emash--server-request (client buffer request)
  (let-alist request
    (cond
     ((not (equal .method "session/request_permission"))
      (acp-send-response :client client
                         :response `((:request-id . ,.id)
                                     (:error . ,(acp-make-error :code -32601
                                                                :message "Method not supported")))))
     ((not (and (buffer-live-p buffer) codex-emash--session-id
                (equal .params.sessionId codex-emash--session-id)))
      (codex-emash--permission-reply client .id))
     (t
      (let* ((id .id)
             (title (or .params.toolCall.title "Codex tool call"))
             (choices (seq-map (lambda (option)
                                 (cons (alist-get 'name option) (alist-get 'optionId option)))
                               .params.options)))
        (emash-composer-enqueue-or-prompt
         (list :buffer buffer :title title
               :cancel-fn (lambda (_) (codex-emash--permission-reply client id))
               :prompt-fn
               (lambda (_)
                 (when (buffer-live-p buffer)
                   (let ((option nil))
                     (unwind-protect
                         (when (and choices (process-live-p (map-elt client :process)))
                           (let ((prompt (format "Codex permission [%s]: " title)))
                             (setq option
                                   (cdr (assoc (if emash-composer-permission-reader
                                                   (funcall emash-composer-permission-reader
                                                            prompt (mapcar #'car choices))
                                                 (completing-read prompt choices nil t))
                                               choices)))))
                       (codex-emash--permission-reply client id option))))))))))))

(defun codex-emash--command-alist ()
  (seq-map (lambda (command)
             (cons (concat "/" (alist-get 'name command))
                   (alist-get 'description command)))
           codex-emash--commands))

(defun codex-emash--config-for-category (category)
  (seq-find (lambda (option) (equal (alist-get 'category option) category))
            codex-emash--config-options))

(defun codex-emash--config-values (options)
  (seq-mapcat (lambda (option)
                (if (alist-get 'group option)
                    (append (alist-get 'options option) nil)
                  (list option)))
              options))

(defun codex-emash--mode-line-items ()
  "Return the model and reasoning effort reported by the current session."
  (let* ((model (codex-emash--config-for-category "model"))
         (model-id (alist-get 'currentValue model))
         (selected (and model-id
                        (seq-find (lambda (option) (equal (alist-get 'value option) model-id))
                                  (codex-emash--config-values (alist-get 'options model)))))
         (model-name (or (alist-get 'name selected) model-id))
         (effort (alist-get 'currentValue (codex-emash--config-for-category "thought_level"))))
    (list (when (stringp model-name)
            (propertize model-name 'face 'emash-prompt-face))
          (when (stringp effort) effort))))

(defun codex-emash--select-config (category)
  (unless (and codex-emash--session-id (codex-emash--live-p))
    (user-error "No connected Codex session"))
  (let-alist (codex-emash--config-for-category category)
    (unless .id (user-error "Codex did not offer a %s setting" category))
    (let* ((options (codex-emash--config-values .options))
           (choices (mapcar (lambda (option)
                              (cons (alist-get 'name option) (alist-get 'value option)))
                            options))
           (value (cdr (assoc (completing-read (format "Codex %s: " category) choices nil t)
                              choices))))
      (unless value (user-error "Select a Codex %s setting" category))
      (codex-emash--request
       (acp-make-session-set-config-option-request
        :session-id codex-emash--session-id :config-id .id :value value)
       (lambda (result)
         (setq codex-emash--config-options (alist-get 'configOptions result))
         (force-mode-line-update))
       (lambda (text) (message "Codex: %s" text))))))

(defun codex-emash--update-buffer-title (title)
  "Name the chat buffer after TITLE, falling back to the short session ID."
  (when (or codex-emash--session-id title)
    (let* ((target (format "codex: %s"
                           (emash-chat-short-title (or codex-emash--session-id "session")
                                                   title)))
           (name (generate-new-buffer-name target (buffer-name))))
      (unless (equal name (buffer-name))
        (rename-buffer name)))))

(define-derived-mode codex-emash-mode emash-mode "Codex"
  "Chat with Codex through ACP."
  (setq-local emash-transcript-title-fn #'codex-emash--update-buffer-title
              emash-transcript-mode-line-fn #'codex-emash--mode-line-items
              emash-chat--send-fn #'codex-emash-send-or-cancel
              emash-chat--cancel-fn #'codex-emash-cancel
              emash-chat--reload-fn #'codex-emash-reload-session
              emash-chat--sessions-fn #'codex-emash
              emash-chat--kill-fn #'codex-emash--stop
              emash-chat--select-model-fn (lambda () (codex-emash--select-config "model"))
              emash-chat--select-effort-fn (lambda () (codex-emash--select-config "thought_level"))
              emash-chat--select-mode-fn (lambda () (codex-emash--select-config "mode"))
              emash-composer-command-alist-fn #'codex-emash--command-alist))

(keymap-set codex-emash-mode-map "C-c C-t" #'undefined)
(keymap-set codex-emash-mode-map "C-c C-u" #'codex-emash-usage)

(defun codex-emash-cancel ()
  "Ask Codex to cancel the active turn."
  (interactive)
  (unless (and codex-emash--session-id (codex-emash--live-p))
    (user-error "No connected Codex session"))
  (acp-send-notification
   :client codex-emash--client
   :notification (acp-make-session-cancel-notification :session-id codex-emash--session-id)))

(defun codex-emash-send-or-cancel (&optional _arg)
  "Send the composer text or cancel an active turn when the composer is empty."
  (interactive)
  (unless (and codex-emash--session-id (codex-emash--live-p))
    (user-error "No connected Codex session"))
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
      (setq emash-transcript--busy t)
      (force-mode-line-update)
      (codex-emash--request
       (acp-make-session-prompt-request
        :session-id codex-emash--session-id :prompt `[((type . "text") (text . ,text))])
       (lambda (result)
         (emash-composer-cancel-pending-for-buffer (current-buffer))
         (let-alist result
           (emash-transcript-finish-turn .usage.totalTokens .usage.outputTokens .stopReason)))
       (lambda (error-text)
         (emash-composer-cancel-pending-for-buffer (current-buffer))
         (emash-transcript-error error-text)
         (when (string-empty-p (emash-composer-text))
           (emash-composer-replace draft))))))))

(defun codex-emash--chat (cwd &optional session-id title)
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
      (pop-to-buffer existing)
    (pop-to-buffer (generate-new-buffer "codex: connecting"))
    (setq default-directory cwd)
    (codex-emash-mode)
    (setq codex-emash--session-id session-id
          emash-transcript--busy t
          emash-transcript--replaying (and session-id t))
    (emash-transcript-set-title title)
    (let ((fail (lambda (text)
                  (when emash-transcript--replaying
                    (codex-emash--finish-replay))
                  (codex-emash--stop)
                  (emash-transcript-error text))))
      (codex-emash--connect
       (lambda ()
         (codex-emash--request
          (if session-id (acp-make-session-load-request :session-id session-id :cwd cwd)
            (acp-make-session-new-request :cwd cwd))
          (lambda (result)
            (if-let* ((id (or session-id (alist-get 'sessionId result)))
                      ((and (stringp id) (not (string-empty-p id)))))
                (progn
                  (setq codex-emash--session-id id)
                  (when emash-transcript--replaying
                    (codex-emash--finish-replay))
                  (when-let* ((options (alist-get 'configOptions result)))
                    (setq codex-emash--config-options options))
                  (codex-emash--update-buffer-title emash-transcript--title)
                  (emash-transcript-finish-turn))
              (funcall fail "Codex returned no session ID")))
          fail))
       fail))))

;;;###autoload
(defun codex-emash-new-session (&optional cwd)
  "Start a Codex session in CWD or the current project."
  (interactive (list (when current-prefix-arg (read-directory-name "Codex directory: "))))
  (codex-emash--chat (or cwd (emash-chat-default-cwd))))

;;;###autoload
(defun codex-emash-open-session (session-id &optional cwd title)
  "Open Codex SESSION-ID and replay its history."
  (interactive (list (read-string "Codex session ID: ")
                     (read-directory-name "Session directory: ")))
  (when (string-empty-p session-id) (user-error "Enter a Codex session ID"))
  (codex-emash--chat (or cwd (emash-chat-default-cwd)) session-id title))

(defun codex-emash--session-list-help ()
  (concat "   [RET: open  c: new  u: usage  g: refresh"
          (when codex-emash--next-cursor "  m: more")
          "  q: quit]\n"))

(defun codex-emash--list-page (&optional more)
  (unless codex-emash--list-loading
    (setq codex-emash--list-loading t)
    (let* ((cursor (and more codex-emash--next-cursor))
           (fail (lambda (text)
                   (setq codex-emash--list-loading nil)
                   (unless emash-session--items
                     (emash-session-render nil :heading "Codex Sessions"
                                           :help (codex-emash--session-list-help)
                                           :empty-message (format "  %s\n" text)))
                   (message "Codex: %s" text))))
      (codex-emash--connect
       (lambda ()
         (codex-emash--request
          (acp-make-session-list-request :cursor cursor)
          (lambda (result)
            (let-alist result
              (setq codex-emash--list-loading nil
                    codex-emash--next-cursor .nextCursor)
              (emash-session-render
               (append (and cursor emash-session--items)
                       (seq-map (lambda (item)
                                  (let-alist item
                                    (list :id .sessionId :cwd .cwd
                                          :title (or .title .sessionId) :updated .updatedAt)))
                                .sessions))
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
      (setq-local emash-session--open-fn #'codex-emash-open-session
                  emash-session--new-fn #'codex-emash-new-session
                  emash-session--refresh-fn #'codex-emash--list-page)
      (use-local-map (copy-keymap emash-session-list-mode-map))
      (local-set-key (kbd "m") #'codex-emash--more)
      (local-set-key (kbd "u") #'codex-emash-usage)
      (add-hook 'kill-buffer-hook #'codex-emash--stop nil t)
      (emash-session-render nil :heading "Codex Sessions"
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
    (when emash-transcript--replaying
      (codex-emash--finish-replay))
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
                 (.credits.unlimited (insert (format "  %-26s unlimited\n" "Credits")))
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
  (setq default-directory (expand-file-name "~/")
        codex-emash--client (acp-make-client
                             :command (car codex-emash-usage-command)
                             :command-params (cdr codex-emash-usage-command)))
  (let ((fail (lambda (text)
                (codex-emash--stop)
                (codex-emash--usage-render nil text))))
    (codex-emash--request
     '((:method . "initialize")
       (:params . ((clientInfo . ((name . "codex-emash") (version . "0.1.0"))))))
     (lambda (_)
       (acp-send-notification :client codex-emash--client
                              :notification '((:method . "initialized")))
       (codex-emash--request
        '((:method . "account/rateLimits/read"))
        (lambda (result)
          (codex-emash--stop)
          (codex-emash--usage-render result))
        fail))
     fail)))

(keymap-set codex-emash-usage-mode-map "g" #'codex-emash-usage)

(defun codex-emash-reload-session (&optional _load-all)
  "Reload the current session history while preserving the draft."
  (interactive "P")
  (unless (and codex-emash--session-id (codex-emash--live-p))
    (user-error "No connected Codex session"))
  (when emash-transcript--busy
    (user-error "Wait for the current Codex operation to finish"))
  (let ((session-id codex-emash--session-id)
        (draft (emash-composer-text))
        (cwd default-directory)
        (fail (lambda (error-text)
                (setq emash-transcript--replaying nil
                      codex-emash--replay-events nil)
                (emash-transcript-error error-text))))
    (setq emash-transcript--busy t)
    (codex-emash--request
     `((:method . "session/close") (:params . ((sessionId . ,session-id))))
     (lambda (_)
       (setq emash-transcript--replaying t
             codex-emash--replay-events nil)
       (codex-emash--request
        (acp-make-session-load-request :session-id session-id :cwd cwd)
        (lambda (result)
          (let ((events codex-emash--replay-events)
                (inhibit-read-only t)
                (inhibit-redisplay t))
            (erase-buffer)
            (emash-transcript-reset-state)
            (emash-composer-setup)
            (emash-composer-replace draft)
            (setq codex-emash--replay-events events
                  emash-transcript--replaying t)
            (codex-emash--finish-replay)
            (when-let* ((options (alist-get 'configOptions result)))
              (setq codex-emash--config-options options))
            (emash-transcript-finish-turn)
            (message "Codex session history reloaded")))
        fail))
     fail)))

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
    (when (and (derived-mode-p 'codex-emash-mode)
               codex-emash--session-id (codex-emash--live-p))
      (setq-local emash-chat--reload-fn #'codex-emash-reload-session)
      (codex-emash-reload-session))
    (message "Reloaded codex-emash from %s%s" source
             (if emash-transcript--busy "; reloading session history…" ""))))

(provide 'codex-emash)
;;; codex-emash.el ends here
