;;;; http.lisp -- HTTPS through curl, private files, encodings
;;;;
;;;; curl is part of macOS and uses the system's certificates, so the server
;;;; needs no TLS library. Requests go to curl as a config file on its stdin:
;;;; tokens and API keys never appear on a command line, where "ps" shows them.

(in-package #:quil-mcp)

;;; ---------- Reading JSON ----------

(defun jget (json &rest path)
  "Follow PATH (strings and indices) into JSON; NIL when missing or null."
  (dolist (key path (if (eq json 'null) nil json))
    (setf json (cond ((and (stringp key) (hash-table-p json)) (gethash key json))
                     ((and (integerp key) (vectorp json) (not (stringp json))
                           (< -1 key (length json)))
                      (aref json key))
                     (t (return nil))))))

(defun jlist (json)
  "A JSON array as a list; anything else as NIL."
  (if (and (vectorp json) (not (stringp json))) (coerce json 'list) '()))

(defun parse-json-or-nil (text)
  (ignore-errors (jzon:parse text)))

;;; ---------- Encodings ----------

(defun utf-8 (string) (sb-ext:string-to-octets string :external-format :utf-8))

(defun url-encode (string)
  (with-output-to-string (s)
    (loop :for b :across (utf-8 string)
          :for c := (code-char b)
          :do (if (and (< b 128) (or (alphanumericp c) (find c "-._~")))
                  (write-char c s)
                  (format s "%~2,'0X" b)))))

(defun base64url (octets)
  "Unpadded base64url (RFC 4648 section 5)."
  (let ((abc "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"))
    (with-output-to-string (s)
      (loop :for i :from 0 :below (length octets) :by 3
            :for left := (- (length octets) i)
            :for word := (logior (ash (aref octets i) 16)
                                 (if (> left 1) (ash (aref octets (+ i 1)) 8) 0)
                                 (if (> left 2) (aref octets (+ i 2)) 0))
            :do (loop :for k :from 0 :to (min left 3)
                      :do (write-char (char abc (ldb (byte 6 (- 18 (* 6 k))) word)) s))))))

(defun sha-256-constants (count power)
  "The first 32 fraction bits of the POWERth root of the first COUNT primes."
  (flet ((primep (n) (loop :for d :from 2 :to (isqrt n) :never (zerop (mod n d))))
         (root (n)                      ; floor(n^(1/power) * 2^32), exactly
           (let ((target (* n (expt 2 (* 32 power)))) (lo 0) (hi (ash 1 48)))
             (loop :while (> (- hi lo) 1)
                   :do (let ((mid (ash (+ lo hi) -1)))
                         (if (<= (expt mid power) target) (setf lo mid) (setf hi mid))))
             lo)))
    (coerce (loop :with found := 0
                  :for n :from 2
                  :while (< found count)
                  :when (primep n) :collect (ldb (byte 32 0) (root n)) :and :do (incf found))
            'vector)))

(defun sha-256 (octets)
  "SHA-256 digest of OCTETS (FIPS 180-4). Only used for the PKCE challenge."
  (let* ((k (sha-256-constants 64 3))
         (h (sha-256-constants 8 2))
         (len (length octets))
         (total (* 64 (ceiling (+ len 9) 64)))
         (msg (make-array total :initial-element 0))
         (w (make-array 64)))
    (replace msg octets)
    (setf (aref msg len) #x80)
    (dotimes (i 8)
      (setf (aref msg (- total 1 i)) (ldb (byte 8 (* 8 i)) (* 8 len))))
    (labels ((u32 (x) (ldb (byte 32 0) x))
             (rotr (x n) (u32 (logior (ash x (- n)) (ash x (- 32 n)))))
             (sigma (x a b c) (logxor (rotr x a) (rotr x b) (rotr x c)))
             (gamma (x a b c) (logxor (rotr x a) (rotr x b) (ash x (- c)))))
      (loop :for off :from 0 :below total :by 64
            :do (dotimes (i 16)
                  (setf (aref w i) (loop :with v := 0 :for j :below 4
                                         :do (setf v (+ (ash v 8) (aref msg (+ off (* 4 i) j))))
                                         :finally (return v))))
                (loop :for i :from 16 :below 64
                      :do (setf (aref w i)
                                (u32 (+ (gamma (aref w (- i 2)) 17 19 10) (aref w (- i 7))
                                        (gamma (aref w (- i 15)) 7 18 3) (aref w (- i 16))))))
                (let ((v (coerce h 'list)))
                  (dotimes (i 64)
                    (destructuring-bind (a b c d e f g hh) v
                      (let ((t1 (+ hh (sigma e 6 11 25)
                                   (logxor (logand e f) (logand (logxor e #xffffffff) g))
                                   (aref k i) (aref w i)))
                            (t2 (+ (sigma a 2 13 22)
                                   (logxor (logand a b) (logand a c) (logand b c)))))
                        (setf v (list (u32 (+ t1 t2)) a b c (u32 (+ d t1)) e f g)))))
                  (setf h (map 'vector (lambda (x y) (u32 (+ x y))) h v)))))
    (coerce (loop :for x :across h
                  :append (loop :for s :from 24 :downto 0 :by 8 :collect (ldb (byte 8 s) x)))
            'vector)))

(defun random-octets (n)
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (let ((v (make-array n :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      v)))

;;; ---------- HTTP ----------

(define-condition http-error (error)
  ((status :initarg :status :reader http-error-status)
   (body :initarg :body :reader http-error-body)
   (what :initarg :what :reader http-error-what))
  (:report (lambda (c s)
             (format s "~A failed: HTTP ~D~@[: ~A~]" (http-error-what c)
                     (http-error-status c) (server-message (http-error-body c))))))

(defun server-message (body)
  "The human-readable part of an error BODY from IBM or Quantum Inspire."
  (let* ((json (parse-json-or-nil body))
         (detail (jget json "detail"))
         (text (or (jget json "errors" 0 "message")
                   (and (stringp detail) detail)
                   (and detail (jzon:stringify detail))
                   (jget json "errorMessage")          ; IBM IAM
                   (jget json "error_description")     ; Auth0
                   (jget json "message")
                   body)))
    (when (and (stringp text) (string/= text ""))
      (subseq text 0 (min 500 (length text))))))

(defun curl-quote (string)
  "Quote STRING for a curl config file."
  (with-output-to-string (s)
    (write-char #\" s)
    (loop :for c :across string
          :do (case c
                ((#\" #\\) (write-char #\\ s) (write-char c s))
                (#\Newline (write-string "\\n" s))
                (#\Return (write-string "\\r" s))
                (#\Tab (write-string "\\t" s))
                (t (write-char c s))))
    (write-char #\" s)))

(defun curl (method url headers body)
  "Send one request. Returns the status code and the body text."
  (let ((process (sb-ext:run-program "curl" '("-q" "--config" "-")
                                     :search t :wait nil :external-format :utf-8
                                     :input :stream :output :stream :error nil)))
    (unwind-protect
         (progn
           (with-open-stream (in (sb-ext:process-input process))
             (format in "silent~%show-error~%stderr = \"-\"~%max-time = 40~%proto = \"=https\"~%")
             (format in "url = ~A~%request = ~A~%" (curl-quote url) (curl-quote method))
             (format in "write-out = \"\\n%{http_code}\"~%")
             (loop :for (name . value) :in headers
                   :do (when (find-if (lambda (c) (find c '(#\Newline #\Return))) value)
                         (error "Line break in the ~A header" name))
                       (format in "header = ~A~%" (curl-quote (format nil "~A: ~A" name value))))
             (when body (format in "data-raw = ~A~%" (curl-quote body))))
           (let* ((out (uiop:slurp-stream-string (sb-ext:process-output process)))
                  (code (progn (sb-ext:process-wait process)
                               (sb-ext:process-exit-code process)))
                  (cut (position #\Newline out :from-end t)))
             (unless (and (eql code 0) cut)
               (error "~A ~A: no answer (curl exit code ~A)~@[. The request may still have arrived, so check for a new job before sending it again~]"
                      method url code (string= method "POST")))
             (values (parse-integer out :start (1+ cut)) (subseq out 0 cut))))
      (when (sb-ext:process-alive-p process)
        (sb-ext:process-kill process 15))
      (sb-ext:process-close process))))

(defvar *http* 'curl
  "Function of (method url headers body) returning status and body; tests replace it.")

(defun http (method url &key headers json form (what (format nil "~A ~A" method url)))
  "Send a request with a JSON or FORM (alist) body.
Returns the parsed JSON (NIL when the body is empty) and the status code.
Signals HTTP-ERROR for a status of 400 or more."
  (multiple-value-bind (status body)
      (funcall *http* method url
               (append headers
                       '(("Accept" . "application/json"))
                       (cond (json '(("Content-Type" . "application/json")))
                             (form '(("Content-Type" . "application/x-www-form-urlencoded")))))
               (cond (json (jzon:stringify json))
                     (form (format nil "~{~A~^&~}"
                                   (loop :for (k . v) :in form
                                         :collect (format nil "~A=~A" k (url-encode v)))))))
    (when (>= status 400)
      (error 'http-error :status status :body body :what what))
    (values (if (string= (string-trim '(#\Space #\Newline #\Return) body) "")
                nil
                (or (parse-json-or-nil body)
                    (if (string= (string-trim " " body) "null") nil
                        (error "~A: the answer is not JSON" what))))
            status)))

;;; ---------- Private files ----------

(defun state-directory ()
  "Where credentials and job records live: $QUIL_MCP_HOME or ~/.quil-mcp/."
  (uiop:ensure-directory-pathname
   (or (uiop:getenvp "QUIL_MCP_HOME")
       (merge-pathnames ".quil-mcp/" (user-homedir-pathname)))))

(defun state-file (name) (merge-pathnames name (state-directory)))

(defun read-state (name)
  (let ((path (state-file name)))
    (when (probe-file path)
      (or (parse-json-or-nil (uiop:read-file-string path :external-format :utf-8))
          (error "~A is not valid JSON" (uiop:native-namestring path))))))

(defun write-state (name json)
  "Write JSON to the state file NAME, readable by this user only, atomically."
  (let* ((path (state-file name))
         (new (make-pathname :type "new" :defaults path))
         (old-mask (sb-posix:umask #o077)))
    (unwind-protect
         (progn
           (ensure-directories-exist path)
           (when (probe-file new) (delete-file new)) ; do not inherit its mode
           (with-open-file (out new :direction :output :external-format :utf-8)
             (write-string (jzon:stringify json :pretty t) out)
             (terpri out))
           (sb-posix:rename (uiop:native-namestring new) (uiop:native-namestring path)))
      (sb-posix:umask old-mask))
    path))
