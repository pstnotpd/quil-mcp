;;;; targets.lisp -- run_circuit, submit_circuit and the job tools
;;;;
;;;; To add a provider, write methods for the generic functions below on a new
;;;; keyword (see ibm.lisp), and add it to *REMOTE-TARGETS*.

(in-package #:quil-mcp)

(defparameter *remote-targets*
  '(("ibm" . :ibm) ("quantum-inspire" . :quantum-inspire)))

(defparameter *local-shot-limit* 100000)
(defparameter *noisy-shot-limit* 20000)
(defparameter *preview-lines* 120)

(defun remote-target (name)
  (or (cdr (assoc name *remote-targets* :test #'equal))
      (error "target must be one of ~{~A~^, ~}" (mapcar #'car *remote-targets*))))

(defun check-integer (value name low high default)
  (cond ((member value '(nil null)) default)
        ((and (integerp value) (<= low value high)) value)
        (t (error "~A must be an integer between ~D and ~D" name low high))))

(defun optional-string (value)
  (and (stringp value) (string/= value "") value))

;;; ---------- Job records ----------
;;; One small file per job, so results can be read with the names of the
;;; program's own classical bits, also after a restart.

(defun split-job-id (job-id)
  "The target keyword and the provider's id in \"ibm:abc\"."
  (let* ((text (or (optional-string job-id) (error "job_id must be a string")))
         (colon (or (position #\: text) (error "job_id must look like ibm:... or quantum-inspire:...")))
         (id (subseq text (1+ colon))))
    (unless (and (string/= id "")
                 (every (lambda (c) (and (< (char-code c) 128) (or (alphanumericp c) (find c "-_")))) id))
      (error "Not a valid job id: ~A" text))
    (values (remote-target (subseq text 0 colon)) id)))

(defun record-name (job-id) (format nil "jobs/~A.json" (substitute #\_ #\: job-id)))

(defun list-records ()
  (let ((records (loop :for path :in (directory (merge-pathnames "jobs/*.json" (state-directory)))
                       :for json := (parse-json-or-nil (uiop:read-file-string path))
                       :when json :collect json)))
    (sort records #'> :key (lambda (r) (or (jget r "submitted_at") 0)))))

(defun time-text (unix)
  (multiple-value-bind (s m h day month year)
      (decode-universal-time (+ unix #.(encode-universal-time 0 0 0 1 1 1970 0)))
    (declare (ignore s))
    (format nil "~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" year month day h m)))

;;; ---------- run_circuit ----------

(defun first-lines (text n)
  (let ((lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline))))
    (if (<= (length lines) n)
        (format nil "~{~A~%~}" lines)
        (format nil "~{~A~%~}... (~D more lines)~%" (subseq lines 0 n) (- (length lines) n)))))

(defun describe-native (native device)
  "What the compiled circuit costs on DEVICE and how well it may work."
  (with-output-to-string (s)
    (format s "Compiled for ~A: ~D single-qubit gates (SX, X), ~D CZ, ~D RZ, ~D measurements, on qubits ~{~D~^, ~}.~%"
            (device-name device) (count-ops native :sx :x) (count-ops native :cz)
            (count-ops native :rz) (count-ops native :measure) (used-qubits native))
    (when (device-calibration device)
      (let ((p (estimated-success native (device-calibration device))))
        (if p
            (format s "Estimated chance of a shot without any gate or readout error: ~,1F% (decay of idle qubits not included).~%"
                    (* 100 p))
            (format s "No success estimate: calibration data is missing for some gates.~%"))))
    (when (device-angle-step device)
      (let ((off (worst-rounding native (device-angle-step device))))
        (when (> off 1d-6)
          (format s "Note: this chip rounds angles to 5 degrees; the largest change here is ~,2F degrees.~%"
                  (* off (/ 180 pi))))))
    (dolist (note (device-notes device)) (format s "~A~%" note))))

(defun run-remote (target-name quil backend shots max-seconds &key submit)
  "Preview QUIL on a remote target or, only with SUBMIT, send it there."
  (let* ((target (remote-target target-name))
         (device (find-device target backend))
         (shots (check-integer shots "shots" 1 (device-max-shots device) (device-default-shots device)))
         (seconds (check-integer max-seconds "max_seconds" 1 600 30))
         (native (compile-native quil device))
         (circuit (write-circuit target native))
         (summary (describe-native native device)))
    (if (not submit)
        (format nil "PREVIEW: nothing was submitted.~%~A~D shots~@[, QPU time limited to ~D s~].~:[~; Quantum Inspire's terms allow QuTech to reuse uploaded circuits for non-commercial purposes.~]~%To run it, call submit_circuit with backend ~A and ~D shots, if the user has asked for this run.~2%~A"
                summary shots (and (eq target :ibm) seconds) (eq target :quantum-inspire)
                (device-name device) shots (first-lines circuit *preview-lines*))
        (progn
          (unless (device-online device)
            (error "~A is offline; nothing was submitted" (device-name device)))
          (let* ((id (submit target device circuit shots seconds))
                 (job-id (format nil "~A:~A" target-name id))
                 (saved (handler-case
                            (write-state (record-name job-id)
                                         (obj "job_id" job-id "backend" (device-name device)
                                              "shots" shots "submitted_at" (unix-time)
                                              "labels" (coerce (native-labels native) 'vector)
                                              "measured_qubits" (measured-qubits native)
                                              "quil" quil "circuit" circuit))
                          (error (e) (log-line "could not save the job record: ~A" e) nil))))
            (format nil "Submitted to ~A, ~D shots. Job id: ~A~%~A~:[Warning: the job record could not be saved; keep the job id.~%~;~]Use get_job with this id for the status and the result. Hardware queues can take minutes to hours."
                    (device-name device) shots job-id summary saved))))))

(defun tool-run-circuit (args)
  (let* ((quil (gethash "quil" args))
         (target (gethash "target" args))
         (backend (optional-string (gethash "backend" args)))
         (shots (gethash "shots" args)))
    (when (gethash "submit" args)       ; an argument of version 0.3.0
      (error "run_circuit never submits; use submit_circuit to send a job"))
    (cond
      ((equal target "qvm")
       (multiple-value-bind (counts labels)
           (sample-ideal quil (check-integer shots "shots" 1 *local-shot-limit* 1024))
         (format nil "Ideal simulation on QVM.~%~A" (format-counts counts labels))))
      ((equal target "qvm-noisy")
       (let* ((shots (check-integer shots "shots" 1 *noisy-shot-limit* 1024))
              (device (find-device :ibm backend))
              (native (compile-native quil device)))
         (multiple-value-bind (counts labels)
             (sample-noisy native (device-calibration device) shots)
           (format nil "Local simulation with the error rates of ~A~@[ (calibration of ~A)~]. Nothing was submitted.~%~A~A"
                   (device-name device) (calibration-date (device-calibration device))
                   (describe-native native device) (format-counts counts labels)))))
      ((assoc target *remote-targets* :test #'equal)
       (run-remote target quil backend shots (gethash "max_seconds" args)))
      (t (error "target must be one of qvm, qvm-noisy, ~{~A~^, ~}" (mapcar #'car *remote-targets*))))))

(defun tool-submit-circuit (args)
  ;; The user approves the arguments they see, so nothing may be left to a default.
  (let ((backend (or (optional-string (gethash "backend" args))
                     (error "backend is required; use the name shown in the preview")))
        (shots (or (gethash "shots" args) (error "shots is required")))
        (target (gethash "target" args)))
    (remote-target target)
    (run-remote target (gethash "quil" args) backend shots (gethash "max_seconds" args) :submit t)))

;;; ---------- Jobs ----------

(defun tool-get-job (args)
  (let ((job-id (optional-string (gethash "job_id" args))))
    (if (null job-id)
        (let ((records (list-records)))
          (if (null records)
              "No jobs have been submitted from this computer."
              (format nil "Jobs submitted from this computer, newest first:~%~{~A~%~}"
                      (loop :for r :in records :repeat 20
                            :collect (format nil "~A  ~A  ~A  ~D shots" (jget r "job_id")
                                             (time-text (jget r "submitted_at"))
                                             (jget r "backend") (jget r "shots"))))))
        (multiple-value-bind (target id) (split-job-id job-id)
          (multiple-value-bind (state message) (job-state target id)
            (if (not (eq state :done))
                (format nil "Job ~A: ~(~A~)~@[. ~A~]" job-id state message)
                (let* ((record (read-state (record-name job-id)))
                       (labels (jlist (jget record "labels"))))
                  (unless labels
                    (error "Job ~A is done, but it was not submitted from this computer, so its classical bits are unknown here" job-id))
                  (format nil "Job ~A on ~A: done.~%~A" job-id (jget record "backend")
                          (format-counts (job-counts target id record) labels)))))))))

(defun tool-cancel-job (args)
  (multiple-value-bind (target id) (split-job-id (gethash "job_id" args))
    (cancel target id)
    (format nil "Asked ~A to cancel job ~A. Use get_job to see whether it stopped in time."
            (car (rassoc target *remote-targets*)) id)))

;;; ---------- Registration ----------

(register-tool "list_backends"
  "List the quantum computers and emulators of IBM Quantum or Quantum Inspire that are available now, with status and size. For IBM it also shows the queue and the remaining quota."
  (obj "type" "object"
       "properties" (obj "target" (obj "type" "string" "enum" #("ibm" "quantum-inspire")
                                       "description" "The provider"))
       "required" #("target") "additionalProperties" nil)
  (lambda (args) (describe-backends (remote-target (gethash "target" args))))
  :open-world t)

(register-tool "run_circuit"
  "Sample a Quil circuit on a chosen target and return shot counts. Targets: 'qvm' (ideal local simulation), 'qvm-noisy' (local simulation with the current error rates of an IBM chip), 'ibm' (IBM Quantum hardware), 'quantum-inspire' (QuTech's emulator and chips). quilc maps the circuit to the chip. For ibm and quantum-inspire the call only returns a preview with the compiled circuit, gate counts and expected quality; it never submits. Use submit_circuit to send a job. The program may contain gates and MEASURE q ro[i] at the end; without MEASURE all used qubits are measured. No control flow, RESET or parameters from memory."
  (obj "type" "object"
       "properties"
       (obj "quil" (obj "type" "string"
                        "description" "A Quil program, one instruction per line, e.g. \"DECLARE ro BIT[2]\\nH 0\\nCNOT 0 1\\nMEASURE 0 ro[0]\\nMEASURE 1 ro[1]\"")
            "target" (obj "type" "string" "enum" #("qvm" "qvm-noisy" "ibm" "quantum-inspire")
                          "description" "Where to run")
            "backend" (obj "type" "string"
                           "description" "Backend name from list_backends, e.g. ibm_fez or Tuna-9. Default: the IBM backend with the shortest queue, or Quantum Inspire's QX emulator. For qvm-noisy: the IBM backend to imitate")
            "shots" (obj "type" "integer" "minimum" 1 "description" "Number of repetitions, default 1024")
            "max_seconds" (obj "type" "integer" "minimum" 1 "maximum" 600
                               "description" "ibm only: limit on QPU time in seconds, default 30"))
       "required" #("quil" "target") "additionalProperties" nil)
  #'tool-run-circuit
  :open-world t :timeout 85)

(register-tool "submit_circuit"
  "Send a Quil circuit as a job to IBM Quantum or Quantum Inspire. This uses the user's account and quota, so call it only when the user has asked for this run; the user is asked to approve each call. Preview it first with run_circuit. Returns a job id at once; fetch the result with get_job. The program follows the same rules as for run_circuit."
  (obj "type" "object"
       "properties"
       (obj "target" (obj "type" "string" "enum" #("ibm" "quantum-inspire") "description" "The provider")
            "backend" (obj "type" "string"
                           "description" "Backend name from the preview or list_backends, e.g. ibm_fez, Tuna-9 or QX emulator")
            "shots" (obj "type" "integer" "minimum" 1 "description" "Number of repetitions")
            "quil" (obj "type" "string" "description" "The Quil program, as for run_circuit")
            "max_seconds" (obj "type" "integer" "minimum" 1 "maximum" 600
                               "description" "ibm only: limit on QPU time in seconds, default 30"))
       "required" #("target" "backend" "shots" "quil") "additionalProperties" nil)
  #'tool-submit-circuit
  :read-only nil :open-world t :timeout 85 :needs-approval t)

(register-tool "get_job"
  "Get the status of a job submitted with submit_circuit, and its shot counts when it is done. Without job_id, list the jobs submitted from this computer. Do not poll in a tight loop: hardware queues can take minutes to hours."
  (obj "type" "object"
       "properties" (obj "job_id" (obj "type" "string" "description" "The id returned by submit_circuit, e.g. ibm:abc123"))
       "required" #() "additionalProperties" nil)
  #'tool-get-job
  :open-world t)

(register-tool "cancel_job"
  "Cancel a job submitted with submit_circuit."
  (obj "type" "object"
       "properties" (obj "job_id" (obj "type" "string" "description" "The id returned by submit_circuit"))
       "required" #("job_id") "additionalProperties" nil)
  #'tool-cancel-job
  :read-only nil :destructive t :open-world t)

;;; ---------- "quil-mcp login" ----------

(defun login-command (name)
  "Sign in to provider NAME from a terminal. Returns the exit code."
  (handler-case
      (let ((*query-io* (make-two-way-stream *standard-input* *standard-output*)))
        (login (remote-target name))
        (finish-output *standard-output*)
        0)
    (sb-sys:interactive-interrupt () (format *error-output* "~&Cancelled.~%") 130)
    (error (e) (format *error-output* "~&~A~%" e) 1)))
