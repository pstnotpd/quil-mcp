;;;; quil-mcp.lisp
;;;;
;;;; A Model Context Protocol (MCP) server over stdio that exposes
;;;; Rigetti's quilc compiler (cl-quil) and the QVM simulator as tools.
;;;;
;;;; Transport: one JSON-RPC 2.0 message per line on stdin/stdout.
;;;; stdout carries protocol messages only; everything else goes to stderr.
;;;;
;;;; This file holds the protocol and the local tools. The run targets
;;;; (QVM sampling, IBM Quantum, Quantum Inspire) are in the files after it
;;;; in quil-mcp.asd.

(defpackage #:quil-mcp
  (:use #:cl)
  (:local-nicknames (#:jzon #:com.inuoe.jzon))
  (:export #:main))

(in-package #:quil-mcp)

(defparameter *server-version* "0.4.0")
(defparameter *default-protocol-version* "2025-06-18")

;;; ---------- JSON helpers ----------

(defun obj (&rest kvs)
  "Build a JSON object (an EQUAL hash table) from a plist of string keys."
  (let ((h (make-hash-table :test #'equal)))
    (loop :for (k v) :on kvs :by #'cddr :do (setf (gethash k h) v))
    h))

(defvar *rpc-out* nil
  "The real stdout stream, reserved for JSON-RPC messages.")

(defun send (msg)
  (write-string (jzon:stringify msg) *rpc-out*)
  (terpri *rpc-out*)
  (force-output *rpc-out*))

(defun log-line (fmt &rest args)
  (format *error-output* "~&[quil-mcp] ~?~%" fmt args)
  (force-output *error-output*))

(defun rpc-result (id result)
  (obj "jsonrpc" "2.0" "id" id "result" result))

(defun rpc-error (id code message)
  (obj "jsonrpc" "2.0" "id" id "error" (obj "code" code "message" message)))

(defun text-result (text &key error)
  (obj "content" (vector (obj "type" "text" "text" text))
       "isError" (if error t nil)))

;;; ---------- Quantum tools ----------

(defparameter *max-sim-qubits* 24
  "State-vector simulation needs 16 * 2^n bytes; 24 qubits is 256 MiB.")
(defparameter *max-compile-qubits* 64)
(defparameter *timeout-seconds* 60)

(defun check-inputs (quil n max)
  (unless (stringp quil)
    (error "quil must be a string containing a Quil program"))
  (unless (and (integerp n) (<= 1 n max))
    (error "n_qubits must be an integer between 1 and ~D" max)))

(defun compile-quil (quil n)
  "Compile QUIL for an N-qubit linear-chain chip and return compiled Quil text."
  (check-inputs quil n *max-compile-qubits*)
  (let* ((prog (cl-quil:parse-quil quil))
         ;; BUILD-NQ-LINEAR-CHIP is internal to cl-quil (checked against quilc 2026-12-10)
         (chip (cl-quil::build-nq-linear-chip n))
         (out  (cl-quil:compiler-hook prog chip)))
    (with-output-to-string (s)
      (cl-quil:print-parsed-program out s))))

(defun gate-stats (compiled-text)
  "Count gate lines in compiled Quil text, split into 1- and 2-qubit gates."
  (let ((one 0) (two 0))
    (with-input-from-string (in compiled-text)
      (loop :for line := (read-line in nil)
            :while line
            :do (let* ((code (string-trim " " (subseq line 0 (or (position #\# line) (length line)))))
                       (words (length (remove "" (uiop:split-string code :separator " ") :test #'string=))))
                  (cond ((or (string= code "") (string= code "HALT")
                             (uiop:string-prefix-p "DECLARE" code)
                             (uiop:string-prefix-p "MEASURE" code)
                             (uiop:string-prefix-p "PRAGMA" code)))
                        ((= words 2) (incf one))
                        ((= words 3) (incf two))))))
    (values one two)))

(defun tool-compile-quil (quil n)
  (let ((compiled (compile-quil quil n)))
    (multiple-value-bind (one two) (gate-stats compiled)
      (format nil "~A~%# Native gate count: ~D single-qubit, ~D two-qubit"
              (string-right-trim '(#\Newline) compiled) one two))))

(defun tool-simulate-quil (quil n)
  "Run QUIL on an N-qubit QVM and report basis states with non-negligible probability."
  (check-inputs quil n *max-sim-qubits*)
  (let ((q (qvm:make-qvm n)))
    (qvm:load-program q (cl-quil:parse-quil quil))
    (qvm:run q)
    (with-output-to-string (s)
      (format s "Basis states with probability > 1e-6 (qubit ~D is the leftmost bit):~%" (1- n))
      ;; AMPLITUDES is internal to qvm (checked against qvm 2026-12-09)
      (loop :for amp :across (qvm::amplitudes q)
            :for i :from 0
            :for p := (expt (abs amp) 2)
            :when (> p 1d-6)
              :do (format s "|~v,'0B>  p=~,6F  amplitude=~,6F~:[+~;-~]~,6Fi~%"
                          n i p (realpart amp) (minusp (imagpart amp)) (abs (imagpart amp)))))))

(defun input-schema (max-qubits)
  (obj "type" "object"
       "properties" (obj "quil" (obj "type" "string"
                                     "description" "A Quil program, one instruction per line, e.g. \"H 0\\nCNOT 0 1\"")
                         "n_qubits" (obj "type" "integer"
                                         "minimum" 1
                                         "maximum" max-qubits
                                         "description" "Number of qubits (indices 0..n_qubits-1)"))
       "required" #("quil" "n_qubits")
       "additionalProperties" nil))

(defvar *tools* '()
  "Registered tools, in order: a list of (name definition handler timeout).")

(defun register-tool (name description schema handler
                      &key (read-only t) (open-world nil) (destructive nil)
                        (timeout *timeout-seconds*) (needs-approval nil))
  "Add or replace the MCP tool NAME. HANDLER gets the argument table and returns text.
With NEEDS-APPROVAL, clients that know the marker (Claude Code, quil-gptel.el) ask
the user before every call. The server itself cannot tell whether they did."
  (let* ((definition (obj "name" name
                          "description" description
                          "inputSchema" schema
                          "annotations" (obj "readOnlyHint" read-only
                                             "destructiveHint" destructive
                                             "openWorldHint" open-world)))
         (entry (list name definition handler timeout))
         (old (member name *tools* :key #'first :test #'equal)))
    (when needs-approval
      (setf (gethash "_meta" definition) (obj "anthropic/requiresUserInteraction" t)))
    (if old
        (setf (first old) entry)
        (setf *tools* (append *tools* (list entry))))
    name))

(register-tool "compile_quil"
  "Compile a Quil program with Rigetti's quilc for an N-qubit linear-chain chip (neighbouring qubits only), using native gates RX(±pi/2), RZ(theta) and CZ. Returns the compiled Quil plus single- and two-qubit gate counts. Use it to see how a circuit maps to hardware and to compare circuit costs."
  (input-schema *max-compile-qubits*)
  (lambda (args) (tool-compile-quil (gethash "quil" args) (gethash "n_qubits" args))))

(register-tool "simulate_quil"
  "Run a Quil program on Rigetti's QVM noiseless state-vector simulator, starting from |0...0>. Returns each basis state with its probability and amplitude. Maximum 24 qubits. Use it to verify that a circuit produces the intended state."
  (input-schema *max-sim-qubits*)
  (lambda (args) (tool-simulate-quil (gethash "quil" args) (gethash "n_qubits" args))))

;;; ---------- MCP methods ----------

(define-condition unknown-method (error)
  ((name :initarg :name :reader unknown-method-name)))

(defun initialize-result (params)
  (obj "protocolVersion" (or (gethash "protocolVersion" params) *default-protocol-version*)
       "capabilities" (obj "tools" (obj))
       "serverInfo" (obj "name" "quil-mcp" "version" *server-version*)
       "instructions" "Quantum computing tools backed by Rigetti's quilc compiler and QVM simulator. Programs are written in Quil (e.g. H 0, CNOT 0 1, RX(pi/2) 0, CPHASE(pi/4) 0 1). Verify a circuit with simulate_quil before presenting it as correct, and use compile_quil to report hardware cost. run_circuit samples a circuit on a chosen target: qvm (ideal), qvm-noisy, ibm or quantum-inspire. For ibm and quantum-inspire it only previews. submit_circuit sends a job to them; use it only when the user has asked for that run, because it uses their account and quota. start_training trains layers of two-qubit gates with the separate quil-ml program."))

(defun call-tool (params)
  (let* ((name (gethash "name" params))
         (args (let ((a (gethash "arguments" params)))
                 (if (hash-table-p a) a (obj))))
         (tool (assoc name *tools* :test #'equal))
         (timeout (or (fourth tool) *timeout-seconds*)))
    (log-line "tools/call ~A" name)
    ;; Tool failures are returned as isError results, so the model can read
    ;; the message (e.g. a Quil parse error) and correct itself.
    (handler-case
        (sb-ext:with-timeout timeout
          (unless tool (error "Unknown tool: ~A" name))
          (text-result (funcall (third tool) args)))
      (sb-ext:timeout ()
        (text-result (format nil "Timed out after ~D seconds" timeout) :error t))
      (serious-condition (e)            ; parse errors, type errors, heap exhaustion
        (text-result (format nil "Error: ~A" e) :error t)))))

(defun dispatch (method params)
  (cond ((equal method "initialize") (initialize-result params))
        ((equal method "ping")       (obj))
        ((equal method "tools/list") (obj "tools" (map 'vector #'second *tools*)))
        ((equal method "tools/call") (call-tool params))
        (t (error 'unknown-method :name method))))

(defun handle-line (line)
  (let ((msg (handler-case (jzon:parse line) (error () nil))))
    (cond
      ((not (hash-table-p msg))
       (send (rpc-error 'null -32700 "Parse error")))
      (t
       (let ((id (gethash "id" msg))
             (method (gethash "method" msg))
             (params (let ((p (gethash "params" msg)))
                       (if (hash-table-p p) p (obj)))))
         ;; Notifications (no id) and responses (no method) get no reply.
         (when (and id (not (eq id 'null)) method)
           (send (handler-case (rpc-result id (dispatch method params))
                   (unknown-method (e)
                     (rpc-error id -32601 (format nil "Method not found: ~A"
                                                  (unknown-method-name e))))
                   (serious-condition (e)
                     (rpc-error id -32603 (format nil "Internal error: ~A" e)))))))))))

;;; ---------- Entry point ----------

(defun rpc-output-stream ()
  "The stream for JSON-RPC output: stdout, or the file descriptor named by
QUIL_MCP_RPC_FD. quil-mcp.sh start --source uses that to keep subprocess output from
CFFI's groveller (which writes straight to fd 1 while loading) off the protocol."
  (let ((fd (ignore-errors (parse-integer (uiop:getenv "QUIL_MCP_RPC_FD")))))
    (if fd
        (sb-sys:make-fd-stream fd :output t :external-format :utf-8 :buffering :full)
        *standard-output*)))

(defun main ()
  (sb-ext:disable-debugger)             ; never wait at an invisible debugger prompt
  ;; A saved image restarts with the same random state every time.
  (setf *random-state* (make-random-state t))
  (when (equal (second sb-ext:*posix-argv*) "login")
    (sb-ext:exit :code (login-command (third sb-ext:*posix-argv*))))
  (let ((*rpc-out* (rpc-output-stream))
        ;; Library output (warnings, prints) goes to stderr so it cannot
        ;; corrupt the JSON-RPC stream on stdout.
        (*standard-output* *error-output*))
    (log-line "started (version ~A)" *server-version*)
    (handler-case
        (loop :for line := (read-line *standard-input* nil)
              :while line
              :unless (string= (string-trim '(#\Space #\Tab #\Return) line) "")
                :do (handle-line line))
      (sb-sys:interactive-interrupt () nil))
    (log-line "stdin closed, exiting")
    (sb-ext:exit :code 0)))
