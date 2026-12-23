;;;; tests.lisp -- offline tests: (asdf:test-system :quil-mcp)
;;;;
;;;; HTTP is replaced by a fake server, so nothing here signs in, uses quota
;;;; or touches ~/.quil-mcp.

(in-package #:quil-mcp)

(defvar *failures* 0)

(defmacro check (form &optional (label (prin1-to-string form)))
  `(let ((ok (handler-case ,form (error (e) (format t "  ~A~%" e) nil))))
     (unless ok (incf *failures*))
     (format t "~:[FAIL~;ok  ~] ~A~%" ok ,label)))

(defmacro check-error (text form)
  `(check (handler-case (progn ,form nil)
            (error (e) (or (search ,text (princ-to-string e))
                           (progn (format t "  other error: ~A~%" e) nil))))
          ,(format nil "error \"~A\"" text)))

;;; ---------- Exact distributions ----------

(defun distribution (amplitudes wiring width)
  (let ((d (make-array (ash 1 width) :initial-element 0d0)))
    (loop :for a :across amplitudes :for state :from 0
          :do (let ((v 0))
                (loop :for (q . bit) :in wiring
                      :do (setf (ldb (byte 1 bit) v) (ldb (byte 1 q) state)))
                (incf (aref d v) (expt (abs a) 2))))
    d))

(defun source-distribution (quil)
  (multiple-value-bind (program text labels) (prepare-program quil)
    (declare (ignore text))
    (let* ((all (instructions program))
           (measures (remove-if-not (lambda (i) (typep i 'cl-quil::measure)) all))
           (n (cl-quil::qubits-needed program)))
      (setf (cl-quil::parsed-program-executable-code program)
            (coerce (remove-if (lambda (i) (member i measures)) all) 'vector))
      (distribution (final-amplitudes program n)
                    (loop :for m :in measures
                          :collect (cons (measured-qubit m)
                                         (position (address-label m) labels :test #'string=)))
                    (length labels)))))

(defun native-distribution (native)
  (let* ((qubits (used-qubits native)) (wiring '()) (gates '()))
    (flet ((index (q) (position q qubits)))
      (dolist (op (native-ops native))
        (ecase (first op)
          (:rz (push (cl-quil::build-gate "RZ" (list (second op)) (index (third op))) gates))
          (:rx (push (cl-quil::build-gate "RX" (list (second op)) (index (third op))) gates))
          (:sx (push (cl-quil::build-gate "RX" (list (/ pi 2)) (index (second op))) gates))
          (:x (push (cl-quil::build-gate "X" '() (index (second op))) gates))
          (:cz (push (cl-quil::build-gate "CZ" '() (index (second op)) (index (third op))) gates))
          (:measure (push (cons (index (second op)) (third op)) wiring)))))
    (distribution (final-amplitudes (gates-program (nreverse gates)) (length qubits))
                  wiring (length (native-labels native)))))

(defun same-distribution-p (quil device chip)
  (let ((native (compile-native quil device chip)))
    (every (lambda (a b) (< (abs (- a b)) 1d-6))
           (source-distribution quil) (native-distribution native))))

(defun random-program (n gates)
  (with-output-to-string (s)
    (dotimes (k gates)
      (let* ((a (random n)) (b (mod (+ a 1 (random (1- n))) n)))
        (ecase (random 6)
          (0 (format s "H ~D~%" a))
          (1 (format s "RX(~F) ~D~%" (random 6d0) a))
          (2 (format s "RZ(~F) ~D~%" (random 6d0) a))
          (3 (format s "CNOT ~D ~D~%" a b))
          (4 (format s "CPHASE(~F) ~D ~D~%" (random 6d0) a b))
          (5 (format s "T ~D~%" a)))))
    (dotimes (q n) (format s "RY(0.7) ~D~%" q))))   ; makes phase errors visible

;; Tests MERGE-ROTATIONS alone, on circuits that start in a superposition and
;; end with SX on every qubit, so that phase errors change the result.
(defun merge-is-equivalent-p ()
  (let* ((prefix (loop :for q :below 3 :when (zerop (random 2)) :collect (list :rx (/ pi 2) q)))
         (middle (loop :repeat 14
                       :for a := (random 3)
                       :collect (ecase (random 3)
                                  (0 (list :rz (random 6d0) a))
                                  (1 (list :rx (elt (list pi (/ pi 2) (/ pi -2) 0d0) (random 4)) a))
                                  (2 (list :cz a (mod (1+ a) 3))))))
         (ops (append prefix middle
                      (loop :for q :below 3 :collect (list :rx (/ pi 2) q))
                      (loop :for q :below 3 :collect (list :measure q q)))))
    (flet ((dist (ops) (native-distribution (make-native :ops ops :labels '("a" "b" "c") :qubits 3))))
      (every (lambda (a b) (< (abs (- a b)) 1d-6)) (dist ops) (dist (merge-rotations ops))))))

;;; ---------- Fake providers ----------

(defparameter *tuna-9-edges*
  '((0 1) (0 2) (1 3) (1 4) (2 4) (2 5) (3 6) (4 6) (4 7) (5 7) (6 8) (7 8)))

(defun both-ways (edges)
  (coerce (loop :for (a b) :in edges :collect (vector a b) :collect (vector b a)) 'vector))

(defun heavy-hex-edges ()
  "156 qubits, 176 connections, in the style of IBM's Heron r2."
  (loop :for r :below 8
        :for base := (* 20 r)
        :append (loop :for i :below 15 :collect (list (+ base i) (+ base i 1)))
        :when (< r 7)
          :append (loop :for k :below 4
                        :for bridge := (+ base 16 k)
                        :for column := (+ (if (evenp r) 3 1) (* 4 k))
                        :collect (list (+ base column) bridge)
                        :collect (list bridge (+ base 20 column)))))

(defvar *requests* '() "What the fake server received: (method url headers body), newest first.")
(defvar *qi-results* (obj))
(defparameter *bad-qubits* '(0 1 2 3 4))

(defun entry (name value) (obj "name" name "value" value "unit" "" "date" ""))

(defun fake-server (method url headers body)
  (push (list method url headers body) *requests*)
  (flet ((has (x) (search x url))
         (is (x) (uiop:string-suffix-p url x))
         (reply (json &optional (status 200)) (return-from fake-server
                                                (values status (jzon:stringify json)))))
    (cond
      ((has "iam.cloud") (reply (obj "access_token" "ibm-token" "expires_in" 3600)))
      ((is "/backends")
       (reply (obj "devices" (vector (obj "name" "ibm_busy" "status" (obj "name" "online") "queue_length" 99)
                                     (obj "name" "ibm_off" "status" (obj "name" "offline") "queue_length" 0)
                                     (obj "name" "ibm_fake" "status" (obj "name" "online") "qubits" 156 "queue_length" 3)))))
      ((is "/instances/usage") (reply (obj "usage_consumed_ru" 1.5d0 "usage_limit_ru" 10)))
      ((is "ibm_fake/configuration")
       (reply (obj "n_qubits" 156 "basis_gates" #("cz" "id" "rz" "sx" "x")
                   "coupling_map" (both-ways (heavy-hex-edges)))))
      ((is "ibm_fake/properties")
       (reply (obj "last_update_date" "2026-12-22"
                   "qubits" (coerce (loop :for q :below 156
                                          :for e := (if (member q *bad-qubits*) 0.3d0 0.01d0)
                                          :collect (vector (entry "prob_meas0_prep1" e)
                                                           (entry "prob_meas1_prep0" e)))
                                    'vector)
                   "gates" (coerce (append (loop :for q :below 156
                                                 :collect (obj "gate" "sx" "qubits" (vector q)
                                                               "parameters" (vector (entry "gate_error" 0.0003d0))))
                                           (loop :for (a b) :in (heavy-hex-edges)
                                                 :collect (obj "gate" "cz" "qubits" (vector a b)
                                                               "parameters"
                                                               (vector (entry "gate_error"
                                                                              (if (member a *bad-qubits*) 0.2d0 0.003d0))))))
                                   'vector))))
      ((and (is "/api/v1/jobs") (equal method "POST")) (reply (obj "id" "job1" "backend" "ibm_fake")))
      ((has "/jobs/job1?") (reply (obj "id" "job1" "state" (obj "status" "Completed"))))
      ((has "/jobs/slow?") (reply (obj "id" "slow" "state" (obj "status" "Queued"))))
      ((is "/jobs/job1/results")
       (reply (obj "results" (vector (obj "data" (obj "c" (obj "samples" #("0x1" "0x1" "0x3"))))))))
      ((is "/cancel") (values 204 ""))
      ((is "/backend_types/")
       (let ((gates #("X90" "X" "Rz" "CZ" "measure")))
         (reply (obj "items"
                     (vector (obj "id" 6 "name" "Tuna-9" "nqubits" 9 "status" "idle" "gateset" gates
                                  "is_hardware" t "max_number_of_shots" 131072
                                  "messages" (obj "Tuna-9" (obj "content" "Q7 is noisy."))
                                  "topology" (both-ways *tuna-9-edges*))
                             (obj "id" 4 "name" "Tuna-5" "nqubits" 5 "status" "offline" "gateset" gates
                                  "is_hardware" t "max_number_of_shots" 131072
                                  "topology" (both-ways '((0 2) (1 2) (3 2) (4 2))))
                             (obj "id" 5 "name" "Ry emulator" "nqubits" 9 "status" "idle"
                                  "gateset" #("X" "CNOT") "max_number_of_shots" 1024
                                  "topology" (both-ways '((0 1)))))))))
      ((is "/oauth/token") (reply (obj "access_token" "new" "refresh_token" "r2" "expires_in" 3600)))
      ((is "/languages") (reply (obj "items" (vector (obj "id" 1 "name" "cQasm" "version" "1.0")
                                                     (obj "id" 2 "name" "cQasm" "version" "3.0")))))
      ((is "/projects") (reply (obj "id" 11) 201))
      ((is "/algorithms") (reply (obj "id" 12) 201))
      ((is "/commits") (reply (obj "id" 13) 201))
      ((is "/files") (reply (obj "id" 14) 201))
      ((is "/batch_jobs") (reply (obj "id" 15) 201))
      ((and (is ".com/jobs") (equal method "POST")) (reply (obj "id" 16) 201))
      ((is "/batch_jobs/15/enqueue") (reply (obj "id" 15 "status" "queued")))
      ((is ".com/jobs/16") (reply (obj "id" 16 "status" "completed" "message" "")))
      ((is "/results/job/16")
       (reply (obj "items" (vector (obj "results" *qi-results*)))))
      (t (reply (obj "detail" (format nil "no fake for ~A ~A" method url)) 404)))))

(defun call (name &rest arguments)
  "Call a tool through the MCP layer. Returns its text and whether it is an error."
  (let ((result (call-tool (obj "name" name "arguments" (apply #'obj arguments)))))
    (values (jget result "content" 0 "text") (jget result "isError"))))

(defun posts () (count "POST" *requests* :key #'first :test #'equal))

;;; ---------- The tests ----------

(defun hex-digest (string)
  (format nil "~(~{~2,'0X~}~)" (coerce (sha-256 (utf-8 string)) 'list)))

(defun test-helpers ()
  (check (string= (hex-digest "abc") "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
  (check (string= (hex-digest "") "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))
  (check (string= (hex-digest "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
                  "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"))
  ;; RFC 7636, appendix B
  (check (string= (base64url (sha-256 (utf-8 "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")))
                  "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"))
  (check (string= (url-encode "a b+é") "a%20b%2B%C3%A9"))
  (check (string= (ibm-base-url "crn:v1:bluemix:public:quantum-computing:us-east:a/1:2::")
                  "https://quantum.cloud.ibm.com/api/v1"))
  (check (string= (ibm-base-url "crn:v1:bluemix:public:quantum-computing:eu-de:a/1:2::")
                  "https://eu-de.quantum.cloud.ibm.com/api/v1"))
  (check-error "not valid" (ibm-base-url "crn:v1:bluemix:public:quantum-computing:evil.com/:a"))
  (check-error "Unexpected sign-in" (trusted-url "https://quantum-inspire.com.evil.org/token"))
  (check-error "Unexpected sign-in" (trusted-url "http://auth.quantum-inspire.com/token"))
  (check (string= (angle-text (/ pi -2)) "-1*pi/2")))

(defun test-compiler ()
  (let* ((tuna (make-device :name "Tuna-9" :qubits 9 :edges *tuna-9-edges*))
         (chip (build-chip tuna)))
    (dolist (quil '("H 0
CNOT 0 1" "X 0
I 1" "H 0
CNOT 0 1
CNOT 0 2
CNOT 0 3" "RX(-pi/2) 0
RZ(0.3) 0
RX(pi) 0
RZ(0.4) 0
RX(pi/2) 0" "H 0
H 1
H 2
CCNOT 0 1 2
H 2" "DECLARE ro BIT[2]
X 1
MEASURE 0 ro[1]
MEASURE 1 ro[0]"))
      (check (same-distribution-p quil tuna chip) (format nil "same result: ~A" (substitute #\; #\Newline quil))))
    (check (loop :repeat 300 :always (merge-is-equivalent-p)) "merging rotations: 300 random circuits")
    (check (loop :repeat 25 :always (same-distribution-p (random-program 4 15) tuna chip))
           "same result: 25 random 4-qubit circuits")
    ;; Clifford circuits need no odd angles once rotations are merged.
    (check (< (worst-rounding (compile-native (format nil "H 0~%CNOT 0 1~%CNOT 1 2") tuna chip) (/ pi 36)) 1d-6)
           "GHZ survives rounding to 5 degrees"))
  (check-error "after it was measured" (prepare-program (format nil "DECLARE ro BIT[1]~%MEASURE 0 ro[0]~%X 0")))
  (check-error "only accepts gates" (prepare-program (format nil "RESET~%X 0")))
  (check-error "must be numbers" (prepare-program (format nil "DECLARE t REAL[1]~%RX(t) 0"))))

(defun test-approval ()
  (let ((marked (loop :for tool :across (jget (dispatch "tools/list" (obj)) "tools")
                      :when (eq t (jget tool "_meta" "anthropic/requiresUserInteraction"))
                        :collect (jget tool "name"))))
    (check (equal marked '("submit_circuit")) "only submit_circuit asks for approval")))

(defun test-local ()
  (check (search "11    1000  100.0%" (call "run_circuit" "quil" (format nil "X 0~%X 1") "target" "qvm" "shots" 1000)))
  (check (search "ro[1] ro[0]" (call "run_circuit" "quil" (format nil "X 0~%X 1") "target" "qvm")))
  (check (search "|10>" (call "simulate_quil" "quil" "X 1" "n_qubits" 2)))
  (check (nth-value 1 (call "run_circuit" "quil" "X 0" "target" "nowhere")) "unknown target is an error"))

(defun test-ibm ()
  (let ((bell (format nil "H 0~%CNOT 0 1")))
    (check (search "1.50 used of 10.00" (call "list_backends" "target" "ibm")))
    (let* ((*requests* '()) (text (call "run_circuit" "quil" bell "target" "ibm")))
      (check (search "PREVIEW" text))
      (check (search "Compiled for ibm_fake" text) "picks the online backend with the shortest queue")
      (check (notany (lambda (r) (uiop:string-suffix-p (second r) "/jobs")) *requests*) "a preview submits nothing"))
    (let ((*requests* '()))
      (check (search "use submit_circuit" (call "run_circuit" "quil" bell "target" "ibm" "submit" t)))
      (check (search "backend is required" (call "submit_circuit" "quil" bell "target" "ibm" "shots" 3)))
      (check (search "shots is required" (call "submit_circuit" "quil" bell "target" "ibm" "backend" "ibm_fake")))
      (check (nth-value 1 (call "submit_circuit" "quil" bell "target" "qvm" "backend" "x" "shots" 3)))
      (check (zerop (posts)) "none of these submits anything"))
    (let* ((native (compile-native bell (find-device :ibm "ibm_fake"))))
      (check (null (intersection (used-qubits native) *bad-qubits*)) "quilc avoids qubits with high error rates"))
    (let* ((*requests* '())
           (text (call "submit_circuit" "quil" bell "target" "ibm" "backend" "ibm_fake" "shots" 3 "max_seconds" 7))
           (request (find "/api/v1/jobs" *requests* :key #'second :test (lambda (a b) (search a b))))
           (body (jzon:parse (fourth request))))
      (check (search "ibm:job1" text))
      (check (equal (jget body "cost") 7))
      (check (equal (jget body "params" "pubs" 0 2) 3))
      (check (eq (gethash "support_qiskit" (jget body "params")) nil))
      (check (uiop:string-prefix-p "OPENQASM 3.0;" (jget body "params" "pubs" 0 0)))
      (check (equal (cdr (assoc "IBM-API-Version" (third request) :test #'equal)) "2026-04-15")))
    (let ((text (call "get_job" "job_id" "ibm:job1")))
      (check (search "01       2   66.7%" text))
      (check (search "11       1   33.3%" text)))
    (check (search "queued" (call "get_job" "job_id" "ibm:slow")))
    (check (search "ibm:job1" (call "get_job")) "get_job without id lists the job")
    (check (search "Asked ibm" (call "cancel_job" "job_id" "ibm:job1")))
    (check (nth-value 1 (call "get_job" "job_id" "ibm:../../x")) "a job id cannot contain a path")
    ;; Noise: about 1% readout error per qubit must show, and not dominate.
    (let* ((device (find-device :ibm "ibm_fake"))
           (counts (sample-noisy (compile-native (format nil "X 0~%X 1") device)
                                 (device-calibration device) 5000)))
      (check (< 0.96 (/ (gethash "11" counts 0) 5000d0) 0.99) "noise level matches the calibration"))
    (check (search "Nothing was submitted" (call "run_circuit" "quil" bell "target" "qvm-noisy")))))

(defun test-quantum-inspire ()
  (let ((ghz (format nil "H 0~%CNOT 0 1")))
    (check (search "Q7 is noisy" (call "list_backends" "target" "quantum-inspire")))
    (check (search "qubit[9] q" (call "run_circuit" "quil" ghz "target" "quantum-inspire" "backend" "tuna-9")))
    (check (search "not signed in" (string-downcase (call "submit_circuit" "quil" ghz "target" "quantum-inspire"
                                                          "backend" "Tuna-9" "shots" 1024))))
    (write-state *qi-state* (obj "client_id" "c" "token_endpoint" "https://auth.quantum-inspire.com/oauth/token"
                                 "refresh_token" "r1" "access_token" "old" "expires_at" 0 "member_id" 5))
    (let* ((*requests* '())
           (text (call "submit_circuit" "quil" ghz "target" "quantum-inspire" "backend" "Tuna-9" "shots" 1024)))
      (check (search "quantum-inspire:16" text))
      (check (equal (jget (read-state *qi-state*) "refresh_token") "r2") "the new refresh token is kept")
      (check (equal (jget (read-state *qi-state*) "algorithm_id") 12))
      (check (search "/batch_jobs/15/enqueue" (second (first *requests*))) "queued last")
      (let ((file (jzon:parse (fourth (find "/files" *requests* :key #'second :test (lambda (a b) (search a b)))))))
        (check (equal (jget file "language_id") 2))
        (check (uiop:string-prefix-p "version 3.0" (jget file "content")))))
    (let ((*requests* '()))
      (call "submit_circuit" "quil" ghz "target" "quantum-inspire" "backend" "Tuna-9" "shots" 1024)
      (check (notany (lambda (r) (uiop:string-suffix-p (second r) "/projects")) *requests*) "the project is reused"))
    ;; Results have one bit per qubit of the chip; put the two bits where
    ;; the circuit measured them.
    (let* ((qubits (jlist (jget (read-state "jobs/quantum-inspire_16.json") "measured_qubits")))
           (*qi-results* (obj (bits-string (ash 1 (first qubits)) 9) 700
                              (bits-string (logior (ash 1 (first qubits)) (ash 1 (second qubits))) 9) 324)))
      (check (search "01     700   68.4%" (call "get_job" "job_id" "quantum-inspire:16")))
      (check (search "11     324   31.6%" (call "get_job" "job_id" "quantum-inspire:16"))))
    ;; The real answer to job 1903783: a Bell pair measured on qubits 8 and 7,
    ;; and an idle qubit on 9.
    (let ((*qi-results* (obj "0000000000" 49 "0110000000" 51)))
      (write-state "jobs/quantum-inspire_16.json" (obj "labels" #("a" "b" "c") "measured_qubits" #(8 7 9)))
      (check (search "011      51   51.0%" (call "get_job" "job_id" "quantum-inspire:16")) "a real QX emulator result"))
    (check (search "offline" (call "submit_circuit" "quil" ghz "target" "quantum-inspire" "backend" "Tuna-5" "shots" 10)))
    (check (search "not supported" (call "run_circuit" "quil" ghz "target" "quantum-inspire" "backend" "Ry emulator")))
    (check (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring (state-file *qi-state*))))))
           "credentials are readable by the user only")))

(defun test-ml ()
  "Uses a stand-in for quil-ml.sh that prints canned answers and logs its arguments."
  (let* ((dir (merge-pathnames "fake quil-ml/" (state-directory)))
         (script (merge-pathnames "quil-ml.sh" dir))
         (log (merge-pathnames "args" dir)))
    (flet ((arguments () (uiop:read-file-lines log)))
      (sb-posix:setenv "QUIL_ML_DIR" (uiop:native-namestring dir) 1)
      (check (search "not installed" (call "get_training")))
      (ensure-directories-exist script)
      (with-open-file (s script :direction :output)
        (format s "#!/bin/bash
cd \"$(dirname \"$0\")\"; printf '%s\\n' \"$@\" > args
case \"$1 $2\" in
  start*) echo 'Building ...' >&2; echo 2026-1 ;;
  'status ') echo '{\"id\":\"2026-1\",\"state\":\"done\",\"loss\":1e-8}'; echo '{\"id\":\"2026-2\",\"state\":\"starting\"}' ;;
  'status 2026-1') echo '{\"id\":\"2026-1\",\"state\":\"done\",\"step\":500,\"steps\":500,\"seconds\":0.5,\"blocks\":8,\"parameters\":48,\"data\":\"teacher\",\"initial_loss\":1.39,\"loss\":1.09e-8,\"qvm_difference\":3.9e-7,\"qvm_ok\":true}' ;;
  'verify 2026-1') echo '{\"blocks\":8,\"qvm_difference\":0.5,\"qvm_ok\":false,\"worst_block\":3}'; exit 1 ;;
  quil*) echo 'X 0' ;;
  *) echo \"quil-ml.sh: no run $2\" >&2; exit 1 ;;
esac
"))
      (sb-posix:chmod (uiop:native-namestring script) #o755)
      (check (search "Started run 2026-1." (call "start_training" "blocks" 8 "learning_rate" 0.001d0 "seed" 0)))
      (check (equal (arguments) '("start" "--blocks" "8" "--seed" "0" "--learning-rate" "0.001")))
      (call "start_training" "data" "/tmp/a b;$(date).safetensors")
      (check (equal (arguments) '("start" "--data" "/tmp/a b;$(date).safetensors")) "no shell parses the arguments")
      (check (search "absolute path" (call "start_training" "data" "x.safetensors")))
      (check (search "not both" (call "start_training" "data" "/x" "blocks" 8)))
      (check (nth-value 1 (call "start_training" "steps" 0)))
      (check (nth-value 1 (call "start_training" "learning_rate" "fast")))
      (let ((text (call "get_training" "run_id" "2026-1")))
        (check (search "done, step 500 of 500" text))
        (check (search "1.09e-8, from 1.39e+0" text))
        (check (search "QVM check: passed" text)))
      (let ((text (call "get_training")))
        (check (< (search "2026-2  starting" text) (search "2026-1  done  loss 1.00e-8" text)) "runs are listed newest first"))
      (check (search "FAILED: 8 gates" (call "verify_layer" "run_id" "2026-1")) "a failed comparison is reported")
      (check (equal "X 0" (call "export_gate" "run_id" "2026-1" "block" 0)))
      (check (search "block is required" (call "export_gate" "run_id" "2026-1")))
      (check (search "no run 2026-9" (call "stop_training" "run_id" "2026-9")))
      (check (search "run_id must be" (call "stop_training" "run_id" "../x")))
      (check (search "run_id must be" (call "stop_training" "run_id" "--help"))))))

(defun run-tests ()
  (let* ((*failures* 0) (*http* 'fake-server) (*requests* '()) (*ibm-token* nil)
         (*cache* (make-hash-table :test #'equal))
         (home (format nil "~Aquil-mcp-tests-~36R/" (uiop:native-namestring (uiop:temporary-directory))
                       (random (expt 36 8) (make-random-state t))))
         (variables '("QUIL_MCP_HOME" "QUIL_ML_DIR" "IBM_QUANTUM_API_KEY" "IBM_QUANTUM_CRN"))
         (saved (mapcar #'uiop:getenv variables)))
    (unwind-protect
         (progn
           (sb-posix:setenv "QUIL_MCP_HOME" home 1)
           (sb-posix:setenv "IBM_QUANTUM_API_KEY" "test-key" 1)
           (sb-posix:setenv "IBM_QUANTUM_CRN" "crn:v1:bluemix:public:quantum-computing:us-east:a/1:2::" 1)
           (test-helpers) (test-compiler) (test-approval) (test-local) (test-ibm) (test-quantum-inspire) (test-ml))
      (loop :for name :in variables :for value :in saved
            :do (if value (sb-posix:setenv name value 1) (sb-posix:unsetenv name)))
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname home)
                                  :validate (lambda (p) (search "quil-mcp-tests-" (namestring p)))
                                  :if-does-not-exist :ignore))
    (format t "~:[~D failed~;All passed~]~%" (zerop *failures*) *failures*)
    (when (plusp *failures*) (error "~D test~:P failed" *failures*))
    t))
