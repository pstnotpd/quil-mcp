;;; quil-gptel.el --- gptel tools backed by the quil-mcp server  -*- lexical-binding: t; -*-

;; Requires: Emacs 29.1+ (native JSON), gptel

;;; Commentary:

;; A small, dependency-free MCP client (JSON-RPC 2.0 over stdio) that
;; starts the quil-mcp executable, asks it for its tools and registers
;; each one as an asynchronous gptel tool in the category "quil".
;;
;;   (load "~/quicklisp/local-projects/quil-mcp/quil-gptel.el")
;;   M-x quil-gptel-connect      start the server, register + enable tools
;;   M-x quil-gptel-disconnect   disable tools and stop the server
;;   M-x quil-gptel-show-log     server stderr (startup, errors)
;;
;; The tool definitions come from the server's tools/list reply, so
;; rebuilding quil-mcp with new tools only needs another
;; `quil-gptel-connect'.  The server's usage instructions are appended
;; to each tool description, since gptel has no slot for them.

;;; Code:

(require 'cl-lib)
(require 'gptel)

(defgroup quil-gptel nil
  "gptel tools backed by the quil-mcp server."
  :group 'gptel)

(defcustom quil-gptel-server-command
  (list (expand-file-name "~/quicklisp/local-projects/quil-mcp/quil-mcp"))
  "Command (program and arguments) that starts the quil-mcp server."
  :type '(repeat string))

(defcustom quil-gptel-call-timeout 90
  "Seconds to wait for a tool call before reporting a timeout.
The server enforces its own 60 s limit; this only catches a hung process."
  :type 'number)

(defcustom quil-gptel-confirm nil
  "If non-nil, gptel asks before running any quil tool.
If nil, it asks only for tools the server marks as needing approval,
that is `submit_circuit', which sends jobs to a provider.  Setting
`gptel-confirm-tool-calls' to nil turns off both."
  :type 'boolean)

(defconst quil-gptel--category "quil")
(defconst quil-gptel--protocol-version "2025-06-18")

(defvar quil-gptel--process nil "The running quil-mcp process.")
(defvar quil-gptel--next-id 0)
(defvar quil-gptel--pending (make-hash-table :test #'eql)
  "Request id -> (CALLBACK . TIMER).  CALLBACK receives (RESULT ERROR).")
(defvar quil-gptel--instructions nil "Server instructions from initialize.")
(defvar quil-gptel--tool-names nil "Names of the gptel tools we registered.")

;;;; Transport

(defun quil-gptel--log-buffer ()
  (get-buffer-create " *quil-mcp stderr*"))

(defun quil-gptel--filter (proc chunk)
  "Split CHUNK into lines and dispatch each JSON-RPC message from PROC."
  (let ((buf (concat (or (process-get proc :partial) "") chunk))
        (start 0) nl)
    (while (setq nl (string-search "\n" buf start))
      (let ((line (string-trim (substring buf start nl))))
        (unless (string-empty-p line)
          (quil-gptel--handle-message line)))
      (setq start (1+ nl)))
    (process-put proc :partial (substring buf start))))

(defun quil-gptel--handle-message (line)
  (let ((msg (condition-case err
                 (json-parse-string line :object-type 'plist :array-type 'list
                                    :null-object nil :false-object nil)
               (error (quil-gptel--log "unparsable line %S: %S" line err) nil))))
    (when-let* ((msg)
                ((not (plist-get msg :method))) ; ignore server requests/notifications
                (id (plist-get msg :id))
                (entry (gethash id quil-gptel--pending)))
      (remhash id quil-gptel--pending)
      (when (cdr entry) (cancel-timer (cdr entry)))
      (let ((err (plist-get msg :error)))
        (funcall (car entry)
                 (plist-get msg :result)
                 (and err (format "JSON-RPC error %s: %s"
                                  (plist-get err :code) (plist-get err :message))))))))

(defun quil-gptel--log (fmt &rest args)
  (with-current-buffer (quil-gptel--log-buffer)
    (goto-char (point-max))
    (insert "[quil-gptel] " (apply #'format fmt args) "\n")))

(defun quil-gptel--fail-all (reason)
  (let ((entries (hash-table-values quil-gptel--pending)))
    (clrhash quil-gptel--pending)
    (dolist (e entries)
      (when (cdr e) (cancel-timer (cdr e)))
      (funcall (car e) nil reason))))

(defun quil-gptel--sentinel (proc event)
  (unless (process-live-p proc)
    (when (eq proc quil-gptel--process) (setq quil-gptel--process nil))
    (quil-gptel--fail-all (format "quil-mcp server exited: %s" (string-trim event)))))

(defun quil-gptel--send (method params &optional callback timeout)
  "Send METHOD with PARAMS.  With CALLBACK it is a request, else a notification."
  (let ((msg (list :jsonrpc "2.0" :method method
                   :params (or params (make-hash-table)))))
    (when callback
      (let ((id (cl-incf quil-gptel--next-id)))
        (setq msg (plist-put msg :id id))
        (puthash id
                 (cons callback
                       (run-at-time
                        (or timeout quil-gptel-call-timeout) nil
                        (lambda ()
                          (when-let* ((e (gethash id quil-gptel--pending)))
                            (remhash id quil-gptel--pending)
                            (funcall (car e) nil
                                     (format "no reply to %s within %ss"
                                             method (or timeout quil-gptel-call-timeout)))))))
                 quil-gptel--pending)))
    (process-send-string quil-gptel--process
                         (concat (json-serialize msg) "\n"))))

(defun quil-gptel--request-sync (method params &optional timeout)
  "Send METHOD synchronously and return its result, or signal an error."
  (let ((timeout (or timeout 15)) done result error)
    (quil-gptel--send method params
                      (lambda (r e) (setq result r error e done t))
                      timeout)
    (while (not done)
      (accept-process-output quil-gptel--process 0.05))
    (when error (error "quil-mcp %s: %s" method error))
    result))

(defun quil-gptel--start ()
  "Start the server and perform the MCP handshake, unless already running."
  (unless (process-live-p quil-gptel--process)
    (unless (file-executable-p (car quil-gptel-server-command))
      (user-error "quil-mcp not found or not executable: %s"
                  (car quil-gptel-server-command)))
    (setq quil-gptel--process
          (make-process :name "quil-mcp"
                        :command quil-gptel-server-command
                        :connection-type 'pipe
                        :coding 'utf-8-unix
                        :noquery t
                        :stderr (quil-gptel--log-buffer)
                        :filter #'quil-gptel--filter
                        :sentinel #'quil-gptel--sentinel))
    (let ((init (quil-gptel--request-sync
                 "initialize"
                 (list :protocolVersion quil-gptel--protocol-version
                       :capabilities (make-hash-table)
                       :clientInfo (list :name "quil-gptel" :version "0.1")))))
      (setq quil-gptel--instructions (plist-get init :instructions))
      (quil-gptel--send "notifications/initialized" nil)
      (quil-gptel--log "connected to %s %s"
                       (plist-get (plist-get init :serverInfo) :name)
                       (plist-get (plist-get init :serverInfo) :version))))
  quil-gptel--process)

;;;; Tool calls

(defun quil-gptel--result-text (result)
  "Join the text parts of an MCP tool RESULT, prefixing errors."
  (let ((text (mapconcat (lambda (c) (or (plist-get c :text) ""))
                         (plist-get result :content) "\n")))
    (if (and (plist-get result :isError) (not (string-prefix-p "Error" text)))
        (concat "Error: " text)
      text)))

(defun quil-gptel-call (name arguments callback)
  "Call MCP tool NAME with ARGUMENTS (a plist) and pass its text to CALLBACK."
  (condition-case err
      (progn
        (quil-gptel--start)
        (quil-gptel--send "tools/call"
                          (list :name name
                                :arguments (or arguments (make-hash-table)))
                          (lambda (result error)
                            (funcall callback
                                     (if error
                                         (format "Error: %s" error)
                                       (quil-gptel--result-text result))))))
    (error (funcall callback (format "Error: %s" (error-message-string err))))))

;;;; Registering tools with gptel

(defun quil-gptel--schema-to-args (schema)
  "Convert a JSON SCHEMA (as a plist) into gptel :args plists."
  (let ((required (plist-get schema :required))
        (props (plist-get schema :properties))
        args)
    (while props
      (let* ((name (substring (symbol-name (pop props)) 1))
             (spec (pop props))
             (desc (or (plist-get spec :description) name))
             (lo (plist-get spec :minimum))
             (hi (plist-get spec :maximum)))
        (when (or lo hi)
          (setq desc (format "%s (%s to %s)" desc (or lo "-inf") (or hi "inf"))))
        (push (append (list :name name
                            :type (intern (or (plist-get spec :type) "string"))
                            :description desc)
                      (and (plist-get spec :enum)
                           (list :enum (vconcat (plist-get spec :enum))))
                      (unless (member name required) (list :optional t)))
              args)))
    (nreverse args)))

(defun quil-gptel--needs-approval-p (tool)
  "Non-nil if the server marks TOOL as needing the user's approval."
  (eq t (plist-get (plist-get tool :_meta)
                   :anthropic/requiresUserInteraction)))

(defun quil-gptel--make-tool (tool)
  "Register MCP TOOL (a plist from tools/list) with gptel; return its name."
  (let* ((name (plist-get tool :name))
         (args (quil-gptel--schema-to-args (plist-get tool :inputSchema)))
         (arg-names (mapcar (lambda (a) (plist-get a :name)) args)))
    (gptel-make-tool
     :name name
     :category quil-gptel--category
     :async t
     :confirm (or quil-gptel-confirm (quil-gptel--needs-approval-p tool))
     :include t
     :description (concat (plist-get tool :description)
                          (and quil-gptel--instructions
                               (concat "\n\n" quil-gptel--instructions)))
     :args args
     :function
     (lambda (callback &rest values)
       ;; gptel passes the arguments in :args order; drop omitted optionals.
       (let (arguments)
         (cl-loop for n in arg-names for v in values
                  ;; gptel passes a JSON false as :json-false
                  unless (memq v '(nil :json-false :false :null))
                  do (setq arguments
                                  (plist-put arguments (intern (concat ":" n)) v)))
         (quil-gptel-call name arguments callback))))
    name))

;;;###autoload
(defun quil-gptel-connect (&optional no-enable)
  "Start quil-mcp, register its tools with gptel and enable them.
With prefix argument NO-ENABLE, register the tools without adding them
to `gptel-tools'."
  (interactive "P")
  (quil-gptel--start)
  (let* ((tools (plist-get (quil-gptel--request-sync "tools/list" nil) :tools))
         (names (mapcar #'quil-gptel--make-tool tools)))
    (setq quil-gptel--tool-names names)
    (unless no-enable
      (dolist (n names)
        (let ((tool (gptel-get-tool (list quil-gptel--category n))))
          (setq-default gptel-tools
                        (cons tool (cl-remove n (default-value 'gptel-tools)
                                              :key #'gptel-tool-name
                                              :test #'equal))))))
    (message "quil-gptel: %s %s" (if no-enable "registered" "enabled")
             (string-join names ", "))
    names))

(defun quil-gptel-disconnect ()
  "Remove the quil tools from `gptel-tools' and stop the server."
  (interactive)
  (setq-default gptel-tools
                (cl-remove-if (lambda (tl) (equal (gptel-tool-category tl)
                                                  quil-gptel--category))
                              (default-value 'gptel-tools)))
  (when (process-live-p quil-gptel--process)
    (process-send-eof quil-gptel--process)   ; server exits on stdin EOF
    (sleep-for 0.2)
    (when (process-live-p quil-gptel--process)
      (delete-process quil-gptel--process)))
  (setq quil-gptel--process nil)
  (message "quil-gptel: disconnected"))

(defun quil-gptel-show-log ()
  "Show the quil-mcp server's stderr and client log."
  (interactive)
  (display-buffer (quil-gptel--log-buffer)))

(provide 'quil-gptel)
;;; quil-gptel.el ends here
