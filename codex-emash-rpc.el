;;; codex-emash-rpc.el --- Codex App Server JSON-RPC transport -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(cl-defstruct (codex-emash-rpc (:constructor codex-emash-rpc--create))
  process stderr buffer
  partial ; Incomplete line, newest chunk first.
  (next-id 0)
  (pending (make-hash-table :test 'eql))
  notification-handler request-handler disconnect-handler)

(defun codex-emash-rpc-live-p (connection)
  "Return non-nil when CONNECTION is running."
  (and (codex-emash-rpc-p connection)
       (process-live-p (codex-emash-rpc-process connection))))

(defun codex-emash-rpc--send (connection object)
  "Send OBJECT to CONNECTION as a JSON line."
  (unless (codex-emash-rpc-live-p connection)
    (error "Codex App Server is not running"))
  (process-send-string (codex-emash-rpc-process connection)
                       (concat (json-serialize object) "\n")))

(defun codex-emash-rpc-request (connection method params callback)
  "Send METHOD and PARAMS; call CALLBACK with success flag and result."
  (unless (codex-emash-rpc-live-p connection)
    (error "Codex App Server is not running"))
  (let ((id (cl-incf (codex-emash-rpc-next-id connection))))
    (puthash id callback (codex-emash-rpc-pending connection))
    (condition-case error-data
        (codex-emash-rpc--send connection
                               `((id . ,id) (method . ,method)
                                 (params . ,(or params (make-hash-table)))))
      (error
       (remhash id (codex-emash-rpc-pending connection))
       (signal (car error-data) (cdr error-data))))))

(defun codex-emash-rpc-notify (connection method params)
  "Send notification METHOD with PARAMS on CONNECTION."
  (codex-emash-rpc--send connection
                         `((method . ,method) (params . ,(or params (make-hash-table))))))

(defun codex-emash-rpc-respond (connection id result)
  "Send RESULT for server request ID on CONNECTION."
  (codex-emash-rpc--send connection `((id . ,id) (result . ,result))))

(defun codex-emash-rpc-error (connection id code message)
  "Send a response with error CODE and MESSAGE for request ID."
  (codex-emash-rpc--send connection
                        `((id . ,id) (error . ((code . ,code) (message . ,message))))))

(defun codex-emash-rpc--dispatch (connection message)
  "Dispatch decoded server MESSAGE for CONNECTION."
  (let ((id (alist-get 'id message))
        (method (alist-get 'method message)))
    (cond
     ((and method id)
      (if-let* ((handler (codex-emash-rpc-request-handler connection)))
          (funcall handler connection message)
        (codex-emash-rpc-error connection id -32601 "Method not supported")))
     (method
      (when-let* ((handler (codex-emash-rpc-notification-handler connection)))
        (funcall handler message)))
     (id
      (when-let* ((callback (gethash id (codex-emash-rpc-pending connection))))
        (remhash id (codex-emash-rpc-pending connection))
        (let ((failure (alist-get 'error message)))
          (funcall callback (null failure) (or failure (alist-get 'result message)))))))))

(defun codex-emash-rpc--filter (connection _process chunk)
  "Accumulate CHUNK and dispatch complete JSON lines for CONNECTION."
  (if (not (string-search "\n" chunk))
      (push chunk (codex-emash-rpc-partial connection))
    (let* ((lines (split-string chunk "\n"))
           (tail (car (last lines)))
           (parts (codex-emash-rpc-partial connection)))
      (setf (codex-emash-rpc-partial connection)
            (unless (string-empty-p tail) (list tail)))
      (when parts
        (setcar lines (mapconcat #'identity (nreverse (cons (car lines) parts)) "")))
      (dolist (line (delete "" (nbutlast lines)))
        (condition-case error-data
            (codex-emash-rpc--dispatch
             connection (json-parse-string line :object-type 'alist :null-object nil))
          (error (message "Codex RPC: %s" (error-message-string error-data))))))))

(defun codex-emash-rpc--sentinel (connection process event)
  "Fail outstanding requests when PROCESS ends with EVENT."
  (when (memq (process-status process) '(exit signal))
    (let ((pending (codex-emash-rpc-pending connection)))
      (maphash (lambda (_id callback)
                 (condition-case nil
                     (funcall callback nil `((message . ,(string-trim event))))
                   (error nil)))
               pending)
      (clrhash pending))
    (when-let* ((handler (codex-emash-rpc-disconnect-handler connection))
                (buffer (codex-emash-rpc-buffer connection))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (funcall handler connection (string-trim event))))
    (when (buffer-live-p (codex-emash-rpc-stderr connection))
      (kill-buffer (codex-emash-rpc-stderr connection)))))

(defun codex-emash-rpc-start (command buffer notification-handler request-handler &optional disconnect-handler)
  "Start COMMAND in BUFFER with handlers for incoming RPC and disconnects."
  (unless (executable-find (car command))
    (user-error "Cannot find %s in PATH" (car command)))
  (let* ((stderr (generate-new-buffer " *codex-emash-rpc-stderr*"))
         (connection (codex-emash-rpc--create
                      :stderr stderr :buffer buffer
                      :notification-handler notification-handler
                      :request-handler request-handler :disconnect-handler disconnect-handler)))
    (condition-case error-data
        (setf (codex-emash-rpc-process connection)
              (make-process :name "codex-emash-rpc" :command command
                            :connection-type 'pipe :coding 'utf-8-unix :noquery t
                            :stderr stderr
                            :filter (lambda (process chunk)
                                      (when (buffer-live-p buffer)
                                        (with-current-buffer buffer
                                          (codex-emash-rpc--filter connection process chunk))))
                            :sentinel (lambda (process event)
                                        (codex-emash-rpc--sentinel connection process event))))
      (error (kill-buffer stderr) (signal (car error-data) (cdr error-data))))
    connection))

(defun codex-emash-rpc-stop (connection)
  "Close CONNECTION and give App Server time to release its thread."
  (when (codex-emash-rpc-live-p connection)
    (let ((process (codex-emash-rpc-process connection))
          (deadline (+ (float-time) 0.25)))
      (set-process-filter process #'ignore)
      (unwind-protect
          (progn
            (process-send-eof process)
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process (max 0 (- deadline (float-time))))))
        (when (process-live-p process)
          (delete-process process))))))

(provide 'codex-emash-rpc)
;;; codex-emash-rpc.el ends here
