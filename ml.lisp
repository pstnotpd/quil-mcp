;;;; ml.lisp -- tools that train quantum layers with quil-ml
;;;;
;;;; quil-ml (https://github.com/pstnotpd/quil-ml) is a separate program. It
;;;; needs MLX and an Apple GPU, so it is not loaded here: these tools run its
;;;; quil-ml.sh, and training goes on in a process of its own.

(in-package #:quil-mcp)

(defun quil-ml-script ()
  "Pathname of quil-ml.sh: in $QUIL_ML_DIR, next to this project, or in Quicklisp."
  (let ((dir (uiop:getenv "QUIL_ML_DIR")))
    (or (loop :for base :in (if (plusp (length dir))
                                (list (uiop:ensure-directory-pathname dir))
                                (list (merge-pathnames "../quil-ml/" (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*))
                                      (merge-pathnames "quicklisp/local-projects/quil-ml/" (user-homedir-pathname))))
              :thereis (probe-file (merge-pathnames "quil-ml.sh" base)))
        (error "quil-ml is not installed~@[ in ~A~]. Clone https://github.com/pstnotpd/quil-ml into ~~/quicklisp/local-projects, or set QUIL_ML_DIR" dir))))

(defun quil-ml (&rest args)
  "Run quil-ml.sh with ARGS (no shell parses them). Returns its output and exit code."
  (let ((process (sb-ext:run-program (quil-ml-script) args :input nil :output :stream :error :output
                                                           :external-format :utf-8 :wait nil)))
    (unwind-protect
         (let ((text (uiop:slurp-stream-string (sb-ext:process-output process))))
           (sb-ext:process-wait process)
           (values (string-trim '(#\Newline #\Space) text) (sb-ext:process-exit-code process)))
      (when (sb-ext:process-alive-p process) ; the call timed out
        (sb-ext:process-kill process 15))
      (sb-ext:process-close process))))

(defun quil-ml-or-error (&rest args)
  (multiple-value-bind (text code) (apply #'quil-ml args)
    (if (eql code 0) text (error "~A" text))))

(defun run-id (args)
  (let ((id (gethash "run_id" args)))
    (unless (and (stringp id) (plusp (length id)) (alphanumericp (char id 0))
                 (every (lambda (c) (or (alphanumericp c) (char= c #\-))) id))
      (error "run_id must be an id returned by start_training"))
    id))

;;; ---------- Descriptions ----------

(defun small (number) (if (realp number) (format nil "~,2,,,,,'eE" (float number 1d0)) "unknown"))

(defun describe-training (status)
  (flet ((field (name) (jget status name)))
    (with-output-to-string (s)
      (format s "Run ~A: ~A~@[, step ~D~]~@[ of ~D~]~@[, ~,1F s~].~%" (field "id") (field "state")
              (field "step") (field "steps") (field "seconds"))
      (when (field "error") (format s "Error: ~A~%" (field "error")))
      (when (equal (field "state") "died") (format s "The training process ended without saving a layer.~%"))
      (when (field "blocks")
        (format s "~D two-qubit gates, ~D parameters. Data: ~A.~%" (field "blocks") (field "parameters")
                (if (equal (field "data") "teacher") "outputs of a hidden random layer (a test of training)" (field "data"))))
      (when (field "loss")
        (format s "Validation loss: ~A, from ~A at the start.~%" (small (field "loss")) (small (field "initial_loss"))))
      (when (field "qvm_difference")
        (format s "QVM check: ~:[FAILED~;passed~], largest difference in an amplitude ~A.~%"
                (eq t (field "qvm_ok")) (small (field "qvm_difference")))))))

;;; ---------- Tools ----------

(defun tool-start-training (args)
  (let ((rate (gethash "learning_rate" args))
        (data (optional-string (gethash "data" args)))
        (options '()))
    (flet ((option (name value) (setf options (list* value name options))))
      (loop :for (name flag min max) :in '(("blocks" "--blocks" 1 65536) ("steps" "--steps" 1 1000000)
                                           ("batch_size" "--batch-size" 1 65536) ("seed" "--seed" 0 1000000000))
            :for value := (gethash name args)
            :when value :do (option flag (princ-to-string (check-integer value name min max nil))))
      (when rate
        (unless (and (realp rate) (< 0 rate 10)) (error "learning_rate must be a number between 0 and 10"))
        (option "--learning-rate" (format nil "~F" (float rate 1d0))))
      (when data
        (when (gethash "blocks" args) (error "Give blocks or data, not both: the data determines the number of blocks"))
        (unless (uiop:absolute-pathname-p data) (error "data must be an absolute path"))
        (option "--data" data)))
    (let* ((output (apply #'quil-ml-or-error "start" (reverse options)))
           (id (first (last (uiop:split-string output :separator '(#\Newline)))))) ; after any build messages
      (format nil "Started run ~A. Use get_training to follow it." id))))

(defun tool-get-training (args)
  (if (gethash "run_id" args)
      (describe-training (jzon:parse (quil-ml-or-error "status" (run-id args))))
      (let ((lines (remove "" (uiop:split-string (quil-ml-or-error "status") :separator '(#\Newline)) :test #'string=)))
        (if (null lines)
            "There are no training runs on this computer."
            (format nil "Training runs, newest first:~%~{~A~%~}"
                    (loop :for line :in (reverse lines) :repeat 20
                          :for run := (jzon:parse line)
                          :collect (format nil "~A  ~A~@[  loss ~A~]" (jget run "id") (jget run "state")
                                           (and (jget run "loss") (small (jget run "loss"))))))))))

(defun tool-verify-layer (args)
  (multiple-value-bind (text code) (quil-ml "verify" (run-id args))
    (let ((result (parse-json-or-nil text))) ; a failed comparison is a result, with exit code 1
      (unless (hash-table-p result) (error "~A (exit code ~A)" text code))
      (format nil "~:[FAILED~;Passed~]: ~D gates run in QVM and compared with MLX. Largest difference in an amplitude: ~A (gate ~D)."
              (eq t (jget result "qvm_ok")) (jget result "blocks") (small (jget result "qvm_difference"))
              (jget result "worst_block")))))

(defun tool-export-gate (args)
  (let ((block (gethash "block" args)))
    (check-integer block "block" 0 65535 nil)
    (unless block (error "block is required"))
    (quil-ml-or-error "quil" (run-id args) (princ-to-string block))))

;;; ---------- Registration ----------

(defun run-id-schema (&optional (required #("run_id")) (more '()))
  (obj "type" "object"
       "properties" (apply #'obj "run_id" (obj "type" "string" "description" "The id returned by start_training") more)
       "required" required "additionalProperties" nil))

(register-tool "start_training"
  "Train a layer of independent two-qubit gates (Cayley transforms, 6 parameters each) on this Mac's GPU, in the background. Returns a run id at once; follow it with get_training. A layer of N blocks maps 4N numbers to 4N numbers. Without data it learns to imitate a hidden random layer, which only tests the training. When training ends, every gate is checked in QVM. Needs quil-ml and an Apple Silicon Mac; the first call may take a minute to build it."
  (obj "type" "object"
       "properties"
       (obj "blocks" (obj "type" "integer" "minimum" 1 "maximum" 65536 "description" "Number of two-qubit gates, default 1024. Not with data")
            "steps" (obj "type" "integer" "minimum" 1 "maximum" 1000000 "description" "Training steps, default 500")
            "learning_rate" (obj "type" "number" "description" "Initial learning rate, default 0.02")
            "batch_size" (obj "type" "integer" "minimum" 1 "maximum" 65536 "description" "Rows per step, default 64")
            "seed" (obj "type" "integer" "minimum" 0 "description" "Random seed, default 0")
            "data" (obj "type" "string" "description" "Absolute path of a safetensors file with float arrays x and y, both of shape (rows, 4*blocks)"))
       "required" #() "additionalProperties" nil)
  #'tool-start-training
  :read-only nil :timeout 85)

(register-tool "get_training"
  "Get the state, loss and QVM check of a training run. Without run_id, list the runs on this computer."
  (run-id-schema #())
  #'tool-get-training)

(register-tool "stop_training"
  "End a training run early, at its next progress report. The layer trained so far is saved and checked."
  (run-id-schema)
  (lambda (args) (quil-ml-or-error "stop" (run-id args)))
  :read-only nil)

(register-tool "verify_layer"
  "Run every gate of a trained layer in QVM on new random inputs and compare the results with MLX."
  (run-id-schema)
  #'tool-verify-layer :timeout 85)

(register-tool "export_gate"
  "Get one gate of a trained layer as a Quil program on qubits 0 and 1, for use with simulate_quil, compile_quil or run_circuit."
  (run-id-schema #("run_id" "block")
                 (list "block" (obj "type" "integer" "minimum" 0 "description" "Number of the gate, from 0")))
  #'tool-export-gate :timeout 85)
