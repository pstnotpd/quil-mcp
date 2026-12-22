;;;; ibm.lisp -- IBM Quantum through its REST API
;;;;
;;;; API version 2026-04-15; schema: https://quantum.cloud.ibm.com/api/openapi.json
;;;;
;;;; Jobs use the server-side "sampler" program, which takes OpenQASM 3 and
;;;; returns plain JSON. IBM's Python client moved to the "executor" program in
;;;; November 2026; if "sampler" is withdrawn, IBM-JOB-BODY and IBM-COUNTS are
;;;; the two functions to change.

(in-package #:quil-mcp)

(defparameter *ibm-iam-url* "https://iam.cloud.ibm.com/identity/token")
(defparameter *ibm-api-version* "2026-04-15")
(defparameter *cache-seconds* 600 "How long backend data is reused.")

;;; ---------- Sign-in ----------

(defun ibm-credentials ()
  "The API key and instance CRN, from the environment or ~/.quil-mcp/ibm.json."
  (let* ((file (read-state "ibm.json"))
         (key (or (uiop:getenvp "IBM_QUANTUM_API_KEY") (jget file "api_key")))
         (crn (or (uiop:getenvp "IBM_QUANTUM_CRN") (jget file "crn"))))
    (unless (and key crn)
      (error "Not signed in to IBM Quantum. The user must run this in a terminal: ./quil-mcp.sh login ibm"))
    (values key crn)))

(defun ibm-base-url (crn)
  (let* ((parts (uiop:split-string crn :separator ":"))
         (region (nth 5 parts)))
    (unless (and (equal (first parts) "crn") region
                 (plusp (length region))
                 (every (lambda (c) (or (alphanumericp c) (char= c #\-))) region))
      (error "The IBM instance CRN is not valid; it should look like crn:v1:bluemix:public:quantum-computing:us-east:..."))
    (format nil "https://~:[~A.~;~*~]quantum.cloud.ibm.com/api/v1"
            (string= region "us-east") region)))

(defvar *ibm-token* nil "(api-key token expiry), renewed when it runs out.")

(defun ibm-token (key)
  (let ((now (get-universal-time)))
    (if (and *ibm-token* (string= key (first *ibm-token*)) (< (+ now 120) (third *ibm-token*)))
        (second *ibm-token*)
        (let* ((answer (http "POST" *ibm-iam-url* :what "IBM sign-in"
                             :form `(("grant_type" . "urn:ibm:params:oauth:grant-type:apikey")
                                     ("apikey" . ,key))))
               (token (or (jget answer "access_token") (error "IBM sign-in returned no token"))))
          (setf *ibm-token* (list key token (+ now (or (jget answer "expires_in") 3600))))
          token))))

(defun ibm (method path &key json (what (format nil "IBM ~A ~A" method path)))
  (multiple-value-bind (key crn) (ibm-credentials)
    (http method (concatenate 'string (ibm-base-url crn) path)
          :headers `(("Authorization" . ,(format nil "Bearer ~A" (ibm-token key)))
                     ("Service-CRN" . ,crn)
                     ("IBM-API-Version" . ,*ibm-api-version*))
          :json json :what what)))

;;; ---------- Backends ----------

(defvar *cache* (make-hash-table :test #'equal))

(defmacro cached (key &body body)
  "The value of BODY, reused for *CACHE-SECONDS*."
  (let ((k (gensym)) (hit (gensym)))
    `(let* ((,k ,key) (,hit (gethash ,k *cache*)))
       (if (and ,hit (< (get-universal-time) (+ (car ,hit) *cache-seconds*)))
           (cdr ,hit)
           (cdr (setf (gethash ,k *cache*) (cons (get-universal-time) (progn ,@body))))))))

(defun ibm-backends () (jlist (jget (ibm "GET" "/backends") "devices")))

(defun named-value (entries name)
  (jget (find name (jlist entries) :key (lambda (e) (jget e "name")) :test #'equal) "value"))

(defun ibm-calibration (properties)
  (let ((cal (make-calibration :date (jget properties "last_update_date"))))
    (loop :for q :from 0
          :for entries :in (jlist (jget properties "qubits"))
          :for any := (named-value entries "readout_error")
          :do (setf (gethash q (calibration-read-1-as-0 cal))
                    (or (named-value entries "prob_meas0_prep1") any)
                    (gethash q (calibration-read-0-as-1 cal))
                    (or (named-value entries "prob_meas1_prep0") any)))
    (dolist (gate (jlist (jget properties "gates")) cal)
      (let ((name (jget gate "gate"))
            (qubits (jlist (jget gate "qubits")))
            (err (named-value (jget gate "parameters") "gate_error")))
        (when err
          (cond ((equal name "sx") (setf (gethash (first qubits) (calibration-gate-1q cal)) err))
                ((equal name "cz")
                 (setf (gethash (edge (first qubits) (second qubits)) (calibration-gate-2q cal))
                       err))))))))

(defun ibm-device (name)
  (let* ((path (format nil "/backends/~A" (url-encode name)))
         (config (cached (list :ibm-configuration name)
                   (ibm "GET" (concatenate 'string path "/configuration"))))
         (properties (cached (list :ibm-properties name)
                       (ibm "GET" (concatenate 'string path "/properties")))))
    (unless (find "cz" (jlist (jget config "basis_gates")) :test #'equal)
      (error "~A has no CZ gate; only IBM's Heron processors are supported" name))
    (make-device :target :ibm :name name :id name
                 :qubits (jget config "n_qubits")
                 :edges (remove-duplicates
                         (mapcar (lambda (e) (edge (jget e 0) (jget e 1)))
                                 (jlist (jget config "coupling_map")))
                         :test #'equal)
                 :calibration (ibm-calibration properties)
                 :default-shots 1024 :max-shots 100000)))

(defmethod find-device ((target (eql :ibm)) name)
  (ibm-device
   (or name
       (let ((online (remove-if-not (lambda (b) (equal (jget b "status" "name") "online"))
                                    (ibm-backends))))
         (unless online (error "No IBM backend is online for this account"))
         (jget (first (sort online #'< :key (lambda (b) (or (jget b "queue_length") 0)))) "name")))))

(defmethod describe-backends ((target (eql :ibm)))
  (with-output-to-string (s)
    (dolist (b (ibm-backends))
      (format s "~A: ~A~@[ (~A)~], ~@[~D qubits, ~]~@[~A ~]~@[r~A, ~]~D jobs queued~%"
              (jget b "name") (jget b "status" "name")
              (let ((r (jget b "status" "reason"))) (and (stringp r) (string/= r "") r))
              (jget b "qubits") (jget b "processor_type" "family")
              (jget b "processor_type" "revision") (or (jget b "queue_length") 0)))
    (let* ((usage (ibm "GET" "/instances/usage"))
           (used (jget usage "usage_consumed_ru"))
           (limit (or (jget usage "usage_limit_ru") (jget usage "usage_allocation_ru"))))
      (format s "Quota this period: ~:[unknown~;~:*~,2F~] used~@[ of ~,2F~] resource units (1 unit = 1 QPU minute).~%"
              used limit))))

;;; ---------- Jobs ----------

(defmethod write-circuit ((target (eql :ibm)) native) (write-openqasm native))

(defun ibm-job-body (device circuit shots max-seconds)
  (obj "program_id" "sampler"
       "backend" (device-id device)
       "cost" max-seconds               ; the API's name for the QPU time limit
       "tags" (vector "quil-mcp")
       "params" (obj "pubs" (vector (vector circuit 'null shots))
                     "options" (obj)
                     "version" 2
                     "support_qiskit" nil)))

(defmethod submit ((target (eql :ibm)) device circuit shots max-seconds)
  (or (jget (ibm "POST" "/jobs" :json (ibm-job-body device circuit shots max-seconds)
                                :what "Submitting the job to IBM")
            "id")
      (error "IBM accepted the job but returned no id")))

(defun ibm-counts (result width)
  "Counts from a sampler RESULT: one hexadecimal string per shot, c[0] lowest."
  (when (stringp result) (setf result (parse-json-or-nil result)))
  (let ((samples (jget result "results" 0 "data" "c" "samples"))
        (counts (make-hash-table :test #'equal)))
    (unless samples
      (error "Unexpected result format from IBM: ~A"
             (let ((text (jzon:stringify result))) (subseq text 0 (min 400 (length text))))))
    (dolist (x (jlist samples) counts)
      (incf (gethash (bits-string (parse-integer x :start 2 :radix 16) width) counts 0)))))

(defmethod job-state ((target (eql :ibm)) id)
  (let* ((job (ibm "GET" (format nil "/jobs/~A?exclude_params=true" id)))
         (state (or (jget job "state" "status") (jget job "status") "unknown")))
    (values (cond ((string-equal state "Completed") :done)
                  ((string-equal state "Queued") :queued)
                  ((string-equal state "Running") :running)
                  ((uiop:string-prefix-p "Cancelled" state) :cancelled)
                  ((string-equal state "Failed") :failed)
                  (t :unknown))
            (jget job "state" "reason"))))

(defmethod job-counts ((target (eql :ibm)) id record)
  (ibm-counts (or (ibm "GET" (format nil "/jobs/~A/results" id))
                  (error "IBM has no result for this job yet; try again shortly"))
              (length (jget record "labels"))))

(defmethod cancel ((target (eql :ibm)) id)
  (ibm "POST" (format nil "/jobs/~A/cancel" id)))

;;; ---------- Terminal login ----------

(defun prompt (label &key secret)
  "Ask on the terminal. With SECRET the answer is not shown."
  (flet ((stty (arg) (sb-ext:run-program "stty" (list arg) :search t :input t :output nil :error nil)))
    (format *query-io* "~A: " label)
    (finish-output *query-io*)
    (when secret (stty "-echo"))
    (unwind-protect (string-trim '(#\Space #\Tab #\Return) (or (read-line *query-io* nil) ""))
      (when secret (stty "echo") (terpri *query-io*)))))

(defmethod login ((target (eql :ibm)))
  (format *query-io* "Create an API key and copy the instance CRN at https://quantum.cloud.ibm.com/~%~
                      The key is stored in ~A, readable only by you.~2%"
          (uiop:native-namestring (state-file "ibm.json")))
  (let ((key (prompt "API key (not shown)" :secret t))
        (crn (prompt "Instance CRN")))
    (when (or (string= key "") (string= crn "")) (error "Both values are needed; nothing was saved"))
    ;; Check them before saving.
    (let ((devices (http "GET" (concatenate 'string (ibm-base-url crn) "/backends")
                         :what "Listing IBM backends"
                         :headers `(("Authorization" . ,(format nil "Bearer ~A" (ibm-token key)))
                                    ("Service-CRN" . ,crn)
                                    ("IBM-API-Version" . ,*ibm-api-version*)))))
      (write-state "ibm.json" (obj "api_key" key "crn" crn))
      (format *query-io* "Signed in. Backends: ~{~A~^, ~}~%"
              (mapcar (lambda (b) (jget b "name")) (jlist (jget devices "devices")))))))
