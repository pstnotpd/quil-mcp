;;;; quantum-inspire.lisp -- QuTech's Quantum Inspire through its REST API
;;;;
;;;; Schema: https://api.quantum-inspire.com/openapi.json
;;;;
;;;; The platform turns gates into the chip's own, but does not move qubits:
;;;; two-qubit gates must already be on connected pairs, so quilc maps first.
;;;; This client keeps its own login. It does not share the file of the
;;;; "qi" command, because each would invalidate the other's refresh token
;;;; if the service replaces those on use.

(in-package #:quil-mcp)

(defparameter *qi-url* "https://api.quantum-inspire.com")
(defparameter *qi-state* "quantum-inspire.json")

;;; ---------- Sign-in ----------

(defun unix-time () (- (get-universal-time) #.(encode-universal-time 0 0 0 1 1 1970 0)))

(defun qi-save-tokens (state answer)
  (setf (gethash "access_token" state) (or (jget answer "access_token")
                                           (error "Quantum Inspire sign-in returned no token"))
        (gethash "expires_at" state) (+ (unix-time) (or (jget answer "expires_in") 300)))
  (when (jget answer "refresh_token")
    (setf (gethash "refresh_token" state) (jget answer "refresh_token")))
  (write-state *qi-state* state))

(defun qi-login-needed ()
  (error "Not signed in to Quantum Inspire. The user must run this in a terminal: ./quil-mcp.sh login quantum-inspire"))

(defun qi-session ()
  "The saved login, with a fresh access token."
  (flet ((fresh (state) (and state (> (or (jget state "expires_at") 0) (+ (unix-time) 30)) state)))
    (let ((state (read-state *qi-state*)))
      (cond
        ((null (jget state "refresh_token")) (qi-login-needed))
        ((fresh state))
        (t
         (handler-case
             (progn
               (qi-save-tokens state (http "POST" (jget state "token_endpoint")
                                           :what "Renewing the Quantum Inspire login"
                                           :form `(("grant_type" . "refresh_token")
                                                   ("client_id" . ,(jget state "client_id"))
                                                   ("refresh_token" . ,(jget state "refresh_token")))))
               state)
           (http-error (e)
             ;; Another quil-mcp process may have renewed it at the same moment.
             (or (fresh (read-state *qi-state*))
                 (if (< (http-error-status e) 500) (qi-login-needed) (error e))))))))))

(defun qi (method path &key json (what (format nil "Quantum Inspire ~A ~A" method path)))
  (http method (concatenate 'string *qi-url* path) :json json :what what
        :headers `(("Authorization" . ,(format nil "Bearer ~A" (jget (qi-session) "access_token"))))))

(defun trusted-url (url)
  "URL, if it is HTTPS on quantum-inspire.com."
  (let* ((start (and (stringp url) (uiop:string-prefix-p "https://" url) 8))
         (host (and start (subseq url start (position #\/ url :start start)))))
    (if (and host (or (string= host "quantum-inspire.com")
                      (uiop:string-suffix-p host ".quantum-inspire.com")))
        url
        (error "Unexpected sign-in address: ~A" url))))

(defmethod login ((target (eql :quantum-inspire)))
  "OAuth device flow (RFC 8628) with PKCE: the user approves it in a browser."
  (let* ((config (http "GET" (concatenate 'string *qi-url* "/auth_config")))
         (client (jget config "client_id"))
         (known (http "GET" (trusted-url (jget config "well_known_endpoint"))))
         (token-url (trusted-url (jget known "token_endpoint")))
         (verifier (base64url (random-octets 48)))
         (device (http "POST" (trusted-url (jget known "device_authorization_endpoint"))
                       :what "Starting the Quantum Inspire login"
                       :form `(("client_id" . ,client)
                               ("audience" . ,(jget config "audience"))
                               ("scope" . "api-access openid profile email offline_access")
                               ("code_challenge_method" . "S256")
                               ("code_challenge" . ,(base64url (sha-256 (utf-8 verifier)))))))
         (interval (or (jget device "interval") 5))
         (deadline (+ (unix-time) (or (jget device "expires_in") 600))))
    (format *query-io* "Open this page in your browser and confirm the code ~A:~2%  ~A~2%Waiting ...~%"
            (jget device "user_code")
            (or (jget device "verification_uri_complete") (jget device "verification_uri")))
    (finish-output *query-io*)
    (loop
      (sleep interval)
      (when (> (unix-time) deadline) (error "The code has expired; start again"))
      (handler-case
          (let ((state (obj "client_id" client "token_endpoint" token-url)))
            (let ((answer (http "POST" token-url
                                :what "Quantum Inspire login"
                                :form `(("grant_type" . "urn:ietf:params:oauth:grant-type:device_code")
                                        ("client_id" . ,client)
                                        ("device_code" . ,(jget device "device_code"))
                                        ("code_verifier" . ,verifier)))))
              (setf (gethash "member_id" state) (qi-choose-member (jget answer "access_token")))
              (qi-save-tokens state answer)
              (format *query-io* "Signed in. The login is stored in ~A, readable only by you.~%"
                      (uiop:native-namestring (state-file *qi-state*)))
              (return)))
        (http-error (e)
          (let ((code (jget (parse-json-or-nil (http-error-body e)) "error")))
            (cond ((equal code "authorization_pending"))
                  ((equal code "slow_down") (incf interval 5))
                  (t (error e)))))))))

(defun qi-choose-member (token)
  "The member id that will own the projects; asks when there are several."
  (sleep 1)                             ; the service rejects tokens from "the future"
  (let ((ids (mapcar (lambda (m) (jget m "id"))
                     (jlist (jget (http "GET" (concatenate 'string *qi-url* "/members")
                                        :headers `(("Authorization" . ,(format nil "Bearer ~A" token))))
                                  "items")))))
    (cond ((null ids) (error "This Quantum Inspire account has no member id"))
          ((null (rest ids)) (first ids))
          (t (loop :for answer := (prompt (format nil "Your account has several member ids (~{~A~^, ~}). Which one" ids))
                   :for id := (parse-integer answer :junk-allowed t)
                   :when (member id ids) :return id)))))

;;; ---------- Backends ----------

(defun qi-backends ()
  "All backend types. This call needs no login."
  (jlist (jget (http "GET" (concatenate 'string *qi-url* "/backend_types/")) "items")))

(defun qi-supported-p (backend)
  (let ((gates (jlist (jget backend "gateset"))))
    (every (lambda (g) (member g gates :test #'equal)) '("CZ" "Rz" "X90" "X" "measure"))))

(defun qi-message (backend)
  (let* ((messages (jget backend "messages"))
         (text (and (hash-table-p messages)
                    (loop :for m :being :the :hash-values :of messages
                          :thereis (jget m "content")))))
    (and (stringp text) (string/= text "") text)))

(defun qi-device (backend)
  (unless (qi-supported-p backend)
    (error "~A is not supported: it lacks the gates CZ, Rz, X90 and X" (jget backend "name")))
  (make-device :target :quantum-inspire
               :name (jget backend "name") :id (jget backend "id")
               :qubits (jget backend "nqubits")
               :edges (remove-duplicates
                       (mapcar (lambda (e) (edge (jget e 0) (jget e 1)))
                               (jlist (jget backend "topology")))
                       :test #'equal)
               :default-shots (min 1024 (jget backend "max_number_of_shots"))
               :max-shots (jget backend "max_number_of_shots")
               :online (not (equal (jget backend "status") "offline"))
               :angle-step (and (uiop:string-prefix-p "Tuna" (jget backend "name")) (/ pi 36))
               :notes (remove nil (list (format nil "Backend status: ~A." (jget backend "status"))
                                        (qi-message backend)))))

(defmethod find-device ((target (eql :quantum-inspire)) name)
  (let* ((backends (qi-backends))
         (wanted (or name "QX emulator")))
    (qi-device (or (find wanted backends :key (lambda (b) (jget b "name")) :test #'string-equal)
                   (error "No Quantum Inspire backend is called ~A. There are: ~{~A~^, ~}"
                          wanted (mapcar (lambda (b) (jget b "name")) backends))))))

(defmethod describe-backends ((target (eql :quantum-inspire)))
  (with-output-to-string (s)
    (dolist (b (qi-backends))
      (format s "~A: ~A, ~D qubits, ~:[emulator~;hardware~], at most ~D shots~:[ (not supported here: no CZ gate)~;~]~@[. ~A~]~%"
              (jget b "name") (jget b "status") (jget b "nqubits")
              ;; The API marks the Rydberg emulator as hardware.
              (and (jget b "is_hardware") (not (search "emulator" (jget b "name"))))
              (jget b "max_number_of_shots") (qi-supported-p b) (qi-message b)))))

;;; ---------- Jobs ----------

(defmethod write-circuit ((target (eql :quantum-inspire)) native) (write-cqasm native))

(defun qi-create (path what &rest fields)
  (or (jget (qi "POST" path :json (apply #'obj fields)
                            :what (format nil "Quantum Inspire: creating the ~A" what))
            "id")
      (error "Quantum Inspire returned no id for the ~A" what)))

(defun qi-algorithm (&key fresh)
  "The algorithm that holds our circuits, in a project called quil-mcp; created once."
  (let ((state (qi-session)))
    (or (and (not fresh) (jget state "algorithm_id"))
        (let* ((project (qi-create "/projects" "project" "owner_id" (jget state "member_id")
                                   "name" "quil-mcp" "description" "Circuits sent by quil-mcp"
                                   "starred" nil))
               (algorithm (qi-create "/algorithms" "algorithm" "project_id" project
                                     "type" "quantum" "shared" "private" "name" "quil-mcp"))
               (state (qi-session)))    ; re-read: the token may have been renewed
          (setf (gethash "algorithm_id" state) algorithm)
          (write-state *qi-state* state)
          algorithm))))

(defun qi-language ()
  (or (jget (find-if (lambda (l) (and (string-equal (jget l "name") "cqasm")
                                      (uiop:string-prefix-p "3" (jget l "version"))))
                     (jlist (jget (qi "GET" "/languages") "items")))
            "id")
      (error "Quantum Inspire no longer lists cQASM 3")))

(defmethod submit ((target (eql :quantum-inspire)) device circuit shots max-seconds)
  (declare (ignore max-seconds))
  (flet ((commit (algorithm)
           (qi-create "/commits" "commit" "description" "quil-mcp" "algorithm_id" algorithm)))
    (let* ((language (qi-language))
           (commit (handler-case (commit (qi-algorithm))
                     (http-error (e)    ; the user may have deleted the project
                       (if (member (http-error-status e) '(400 404 422))
                           (commit (qi-algorithm :fresh t))
                           (error e)))))
           (file (qi-create "/files" "file" "commit_id" commit "content" circuit
                            "language_id" language "compile_stage" "none"
                            "compile_properties" (obj) "name" "circuit"))
           (batch (qi-create "/batch_jobs" "batch job" "backend_type_id" (device-id device)))
           (job (qi-create "/jobs" "job" "file_id" file "batch_job_id" batch
                           "number_of_shots" shots "raw_data_enabled" nil)))
      ;; Nothing runs before this call.
      (qi "PATCH" (format nil "/batch_jobs/~D/enqueue" batch) :what "Quantum Inspire: queueing the job")
      (princ-to-string job))))

(defmethod job-state ((target (eql :quantum-inspire)) id)
  (let* ((job (qi "GET" (format nil "/jobs/~A" id)))
         (state (jget job "status")))
    (values (cond ((equal state "completed") :done)
                  ((equal state "planned") :queued)
                  ((equal state "running") :running)
                  ((equal state "cancelled") :cancelled)
                  ((equal state "failed") :failed)
                  (t :unknown))
            (let ((text (jget job "message")) (trace (jget job "trace_id")))
              (and (stringp text) (string/= text "")
                   (format nil "~A~@[ (trace id ~A)~]" text trace))))))

(defmethod job-counts ((target (eql :quantum-inspire)) id record)
  (let ((results (jget (qi "GET" (format nil "/results/job/~A" id)) "items" 0 "results"))
        (qubits (or (jlist (jget record "measured_qubits"))
                    (error "The record of this job is from an older version and lacks the qubit numbers")))
        (counts (make-hash-table :test #'equal)))
    (unless (hash-table-p results) (error "Quantum Inspire has no result for this job"))
    (loop :for bits :being :the :hash-keys :of results :using (hash-value n)
          :do (let ((chip (parse-integer bits :radix 2)) (value 0))
                (loop :for q :in qubits :for bit :from 0
                      :do (setf (ldb (byte 1 bit) value) (ldb (byte 1 q) chip)))
                (incf (gethash (bits-string value (length qubits)) counts 0) n)))
    counts))

(defmethod cancel ((target (eql :quantum-inspire)) id)
  (qi "PATCH" (format nil "/jobs/~A" id)
      :json (obj "status" "cancelled" "message" "Cancelled from quil-mcp")))
