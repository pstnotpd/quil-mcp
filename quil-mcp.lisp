;;;; quil-mcp.lisp
;;;;
;;;; A Model Context Protocol (MCP) server over stdio that exposes
;;;; Rigetti's quilc compiler (cl-quil) and the QVM simulator as tools.
;;;;
;;;; Transport: one JSON-RPC 2.0 message per line on stdin/stdout.
;;;; stdout carries protocol messages only; everything else goes to stderr.

(defpackage #:quil-mcp
  (:use #:cl)
  (:local-nicknames (#:jzon #:com.inuoe.jzon))
  (:export #:main))

(in-package #:quil-mcp)

(defparameter *server-version* "0.2.0")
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

;;; ---------- Resource estimates for quantum attacks on cryptography ----------
;;;
;;; Order-of-magnitude estimates, not predictions. The Shor model uses
;;; published cost formulas (logical qubits and Toffoli counts), assumes the
;;; run is limited by the classical reaction time per Toffoli, and sizes a
;;; rotated surface code so the whole run fails with probability <= 10%.
;;; With the default hardware it reproduces Gidney & Ekerå (2019):
;;; RSA-2048 with ~20 million physical qubits in ~8 hours.

(defparameter *surface-code-threshold* 1d-2)

(defun log2 (x) (/ (log (float x 1d0)) (log 2d0)))

(defun fmt-sci (x)
  (let ((x (float x 1d0)))
    (if (zerop x)
        "0"
        (let* ((e (floor (log (abs x) 10d0)))
               (m (/ x (expt 10d0 e))))
          (when (>= (abs m) 9.95d0) (setf m (/ m 10) e (1+ e)))
          (format nil "~,1Fe~D" m e)))))

(defun fmt-plain (x)
  "X without a d0 exponent marker: 10, 0.5."
  (if (= x (round x)) (format nil "~D" (round x)) (format nil "~F" x)))

(defun fmt-count (x)
  (let ((x (float x 1d0)))
    (cond ((>= x 1d12) (fmt-sci x))
          ((>= x 1d9) (format nil "~,1F billion" (/ x 1d9)))
          ((>= x 1d6) (format nil "~,1F million" (/ x 1d6)))
          (t (format nil "~:D" (round x))))))

(defun fmt-duration (seconds)
  (let ((s (float seconds 1d0)))
    (cond ((< s 120) (format nil "~D seconds" (round s)))
          ((< s 7200) (format nil "~D minutes" (round s 60)))
          ((< s (* 3 86400)) (format nil "~,1F hours" (/ s 3600)))
          ((< s (* 365.25d0 86400)) (format nil "~,1F days" (/ s 86400)))
          (t (let ((y (/ s 365.25d0 86400)))
               (if (< y 1d4)
                   (format nil "~,1F years" y)
                   (format nil "~A years" (fmt-sci y))))))))

(defun surface-code-size (logical-qubits runtime-s p cycle-us)
  "Smallest odd code distance keeping total failure <= 10%, and the physical
qubit count: 2(d+1)^2 per logical qubit, doubled for routing and magic-state
factories. Logical error per qubit per cycle: 0.1 * (p/p_th)^((d+1)/2).
Returns NIL when P is not below the threshold."
  (when (< p *surface-code-threshold*)
    (let* ((cycles (/ (* runtime-s 1d6) cycle-us))
           (budget (/ 0.1d0 (* logical-qubits cycles))))
      (loop :for d :from 3 :by 2 :to 301
            :when (<= (* 0.1d0 (expt (/ p *surface-code-threshold*) (/ (+ d 1) 2))) budget)
              :return (values d (* 2 logical-qubits 2 (expt (+ d 1) 2)))))))

(defun shor-model (kind n p cycle-us reaction-us)
  "Plist with :logical :toffoli :runtime :distance :physical for breaking an
N-bit RSA modulus (KIND :rsa) or N-bit prime-field elliptic curve (:ecc)."
  (let* ((lg (log2 n))
         (n3 (expt (float n 1d0) 3))
         (logical (ecase kind
                    ;; Gidney & Ekerå 2019
                    (:rsa (+ (* 3 n) (* 0.002d0 n lg)))
                    ;; Roetteler, Naehrig, Svore & Lauter 2017
                    (:ecc (+ (* 9 n) (* 2 (ceiling lg)) 10))))
         (toffoli (ecase kind
                    (:rsa (* n3 (+ 0.3d0 (* 0.0005d0 lg))))
                    (:ecc (* n3 (+ (* 448 lg) 4090)))))
         (runtime (* toffoli reaction-us 1d-6)))
    (multiple-value-bind (d physical) (surface-code-size logical runtime p cycle-us)
      (list :logical logical :toffoli toffoli :runtime runtime :distance d :physical physical))))

(defparameter *rsa-nist-strength*
  '((1024 . 80) (2048 . 112) (3072 . 128) (7680 . 192) (15360 . 256))
  "Classical security in bits, NIST SP 800-57 Part 1.")

(defun gnfs-raw-bits (n)
  "L[1/3, (64/9)^(1/3)] cost of the general number field sieve for an N-bit
modulus, in bits, without its o(1) term."
  (let* ((ln (* n (log 2d0))) (lnln (log ln)))
    (/ (* (expt (/ 64d0 9) (/ 1d0 3)) (expt ln (/ 1d0 3)) (expt lnln (/ 2d0 3)))
       (log 2d0))))

(defun gnfs-bits (n)
  "Classical security of an N-bit RSA modulus: the GNFS formula shifted so that
RSA-2048 comes out at NIST's 112 bits."
  (+ (gnfs-raw-bits n) (- 112 (gnfs-raw-bits 2048))))

(defparameter *aes-nist-cost*
  ;; key bits -> (log2 quantum gates * MAXDEPTH, log2 classical gates)
  ;; NIST, Call for Additional Digital Signature Schemes (2022), based on
  ;; Jaques, Naehrig, Roetteler & Virdia (EUROCRYPT 2020).
  '((128 157 143) (192 221 207) (256 285 272)))

(defparameter *maxdepth-meaning*
  '((40 . "about what envisioned quantum computers could do serially in a year (NIST)")
    (64 . "about what current classical computers can do serially in a decade (NIST)")
    (96 . "about what atomic-scale qubits at light-speed could do in a millennium (NIST)")))

(defun hardware-line (p cycle-us reaction-us)
  (format nil "Hardware assumptions: physical error rate ~A, surface-code cycle ~A µs, reaction time ~A µs."
          (fmt-sci p) (fmt-plain cycle-us) (fmt-plain reaction-us)))

(defparameter *pqc-asymmetric*
  "Post-quantum replacement: for key exchange and encryption use ML-KEM (FIPS 203; ML-KEM-768 for general use, in TLS as hybrid X25519MLKEM768); for signatures use ML-DSA (FIPS 204) or the hash-based SLH-DSA (FIPS 205). NIST IR 8547 (draft) plans to deprecate 112-bit RSA and ECC after 2030 and disallow them after 2035. Encrypted traffic recorded today can be decrypted later (\"harvest now, decrypt later\"), so key exchange is the most urgent part to migrate.")

(defparameter *hardware-today*
  "Today's hardware: the largest gate-based machines have roughly 100 to 1,000+ physical qubits with error rates around 1e-3, and experiments show only a handful of error-corrected logical qubits. No machine is close to these requirements.")

(defun format-shor (kind n p cycle-us reaction-us)
  (destructuring-bind (&key logical toffoli runtime distance physical)
      (shor-model kind n p cycle-us reaction-us)
    (with-output-to-string (s)
      (format s "Breaking ~:[a ~D-bit elliptic-curve key (ECDLP)~;RSA-~D~] with Shor's algorithm: estimate~%~A~%~%"
              (eq kind :rsa) n (hardware-line p cycle-us reaction-us))
      (format s "Model (~:[Roetteler et al. 2017~;Gidney & Ekerå 2019~] cost formulas; one Toffoli per reaction time; surface code sized for <=10% failure):~%"
              (eq kind :rsa))
      (format s "  Logical qubits:   ~A~%  Toffoli gates:    ~A~%" (fmt-count logical) (fmt-sci toffoli))
      (if distance
          (format s "  Code distance:    ~D~%  Physical qubits:  ~A~%" distance (fmt-count physical))
          (format s "  Physical qubits:  none: the error rate is not below the ~A surface-code threshold, so no fault-tolerant run is possible~%"
                  (fmt-sci *surface-code-threshold*)))
      (format s "  Runtime:          ~A~%" (fmt-duration runtime))
      (format s "  Simulating ~A logical qubits classically would need 2^~D bytes; this server simulates up to ~D qubits.~%~%"
              (fmt-count logical) (+ 4 (ceiling logical)) *max-sim-qubits*)
      (format s "Published estimates:~%")
      (if (eq kind :rsa)
          (format s "  - Gidney & Ekerå 2019, \"How to factor 2048 bit RSA integers in 8 hours using 20 million noisy qubits\" (arXiv:1905.09749): RSA-2048 in ~~8 hours with ~~20 million physical qubits (error 1e-3, 1 µs cycle, 10 µs reaction). The model above uses their formulas.~%  - Gidney 2025, \"How to factor 2048 bit RSA integers with less than a million noisy qubits\": RSA-2048 in under a week with fewer than 1 million physical qubits, same hardware assumptions. Fewer qubits, longer runtime.~%")
          (format s "  - Roetteler, Naehrig, Svore & Lauter 2017 (arXiv:1706.06752): 256-bit curve with 2,330 logical qubits and ~~1.3e11 Toffoli gates. The model above uses their formulas, so it is conservative.~%  - Litinski 2023, \"How to compute a 256-bit elliptic curve private key with only 50 million Toffoli gates\": about 2,500 times fewer Toffolis than the 2017 circuit.~%  - Webber et al. 2022 (AVS Quantum Science 4, 013801): 256-bit ECC (as in Bitcoin) within 1 day needs ~~13 million physical qubits, within 1 hour ~~317 million (error 1e-3, 1 µs cycle, 10 µs reaction).~%"))
      (format s "~%Classical security: ")
      (if (eq kind :rsa)
          (let ((nist (cdr (assoc n *rsa-nist-strength*))))
            (if nist
                (format s "~D bits (NIST SP 800-57); best classical attack: general number field sieve.~%" nist)
                (format s "about ~D bits by the general number field sieve formula, calibrated to NIST (NIST rates RSA-2048 at 112 bits, RSA-3072 at 128).~%"
                        (round (gnfs-bits n)))))
          (format s "about ~D bits (Pollard's rho needs ~~2^~D operations).~%" (floor n 2) (floor n 2)))
      (format s "~A~%~%~A~%" *hardware-today* *pqc-asymmetric*))))

(defun format-grover (k maxdepth-log2)
  (destructuring-bind (q-exp c-exp) (cdr (assoc k *aes-nist-cost*))
    (let* ((total (- q-exp maxdepth-log2))
           (width (- q-exp (* 2 maxdepth-log2)))
           (iters (+ (/ k 2) (log2 (/ pi 4))))
           (meaning (cdr (assoc maxdepth-log2 *maxdepth-meaning*))))
      (with-output-to-string (s)
        (format s "Grover key search on AES-~D: estimate~%~%" k)
        (format s "  One full Grover search needs about 2^~,1F AES evaluations in sequence (classically: 2^~D on average for exhaustive search).~%"
                iters (1- k))
        (format s "  NIST cost model: 2^~D / MAXDEPTH quantum gates, where MAXDEPTH caps how many gates can run one after another.~%" q-exp)
        (format s "  With MAXDEPTH = 2^~D~@[ (~A)~]:~%" maxdepth-log2 meaning)
        (format s "    Total quantum gates: 2^~D~%" total)
        (if (plusp width)
            (format s "    Gates per time step: about 2^~D, i.e. that many machines working in parallel. Grover parallelises badly: N machines only give a sqrt(N) speed-up.~%" width)
            (format s "    The depth limit is not binding: one machine can run the search serially, which still takes about 2^~,1F Grover iterations.~%" iters))
        (format s "  Classical attack: 2^~D classical gates.~%~%" c-exp)
        (format s "Verdict: Grover only halves the effective key length, and the parallelism penalty makes it far worse in practice. AES-128 is NIST's baseline post-quantum security level (category 1); AES-192 and AES-256 are categories 3 and 5.~%")
        (format s "Post-quantum guidance: no new algorithm is needed for symmetric encryption. AES-128 remains acceptable; use AES-256 for data that must stay confidential for decades.~%")
        (format s "~%Source: NIST, Call for Additional Digital Signature Schemes for the PQC Standardization Process (2022), based on Jaques, Naehrig, Roetteler & Virdia, EUROCRYPT 2020.~%")))))

(defun format-summary (p cycle-us reaction-us maxdepth-log2)
  (with-output-to-string (s)
    (format s "Quantum attack estimates for common key sizes~%~A~%~%" (hardware-line p cycle-us reaction-us))
    (format s "~&~12A ~15A ~11A ~16A ~14A ~A~%" "Key" "Logical qubits" "Toffolis" "Physical qubits" "Runtime" "Classical security")
    (flet ((row (kind n)
             (destructuring-bind (&key logical toffoli runtime physical &allow-other-keys)
                 (shor-model kind n p cycle-us reaction-us)
               (format s "~12A ~15A ~11A ~16A ~14A ~A~%"
                       (format nil "~:[ECC-~D~;RSA-~D~]" (eq kind :rsa) n)
                       (fmt-count logical) (fmt-sci toffoli)
                       (if physical (fmt-count physical) "above threshold")
                       (fmt-duration runtime)
                       (if (eq kind :rsa)
                           (let ((nist (cdr (assoc n *rsa-nist-strength*))))
                             (if nist (format nil "~D bits" nist) (format nil "~~~D bits" (round (gnfs-bits n)))))
                           (format nil "~D bits" (floor n 2)))))))
      (dolist (n '(2048 3072 4096)) (row :rsa n))
      (dolist (n '(256 384 521)) (row :ecc n)))
    (format s "~%~12A ~A~%" "Key" (format nil "Grover with MAXDEPTH = 2^~D" maxdepth-log2))
    (dolist (k '(128 192 256))
      (destructuring-bind (q-exp c-exp) (cdr (assoc k *aes-nist-cost*))
        (format s "~12A total 2^~D quantum gates (classical: 2^~D)~%"
                (format nil "AES-~D" k) (- q-exp maxdepth-log2) c-exp)))
    (format s "~%Shor rows: model with Gidney & Ekerå 2019 (RSA) and Roetteler et al. 2017 (ECC) formulas; recent work lowers these (RSA-2048 with <1 million qubits in <1 week, Gidney 2025; 256-bit ECC with ~~5e7 Toffolis, Litinski 2023). Grover rows: NIST 2022 cost model. Ask for a single key for details and sources.~%~%")
    (format s "~A~%~%~A~%" *hardware-today* *pqc-asymmetric*)))

(defun number-arg (args key default lo hi)
  (let ((v (gethash key args)))
    (cond ((or (null v) (eq v 'null)) default)
          ((and (realp v) (<= lo v hi)) (float v 1d0))
          (t (error "~A must be a number between ~A and ~A" key lo hi)))))

(defun tool-estimate (args)
  (let* ((target (gethash "target" args))
         (bits (gethash "key_bits" args))
         (p (number-arg args "physical_error_rate" 1d-3 1d-9 0.5d0))
         (cycle (number-arg args "cycle_time_us" 1d0 1d-3 1d6))
         (reaction (number-arg args "reaction_time_us" 10d0 1d-3 1d6))
         (depth (number-arg args "max_depth_log2" 40d0 10 120)))
    (setf depth (round depth))
    (flet ((need-bits (lo hi)
             (unless (and (integerp bits) (<= lo bits hi))
               (error "key_bits must be an integer between ~D and ~D for target ~A" lo hi target))))
      (cond ((equal target "rsa") (need-bits 512 16384) (format-shor :rsa bits p cycle reaction))
            ((equal target "ecc") (need-bits 160 1024) (format-shor :ecc bits p cycle reaction))
            ((equal target "aes")
             (unless (member bits '(128 192 256))
               (error "key_bits must be 128, 192 or 256 for target aes"))
             (format-grover bits depth))
            ((equal target "summary") (format-summary p cycle reaction depth))
            (t (error "target must be one of rsa, ecc, aes, summary"))))))

(defparameter *estimate-schema*
  (obj "type" "object"
       "properties"
       (obj "target" (obj "type" "string" "enum" #("rsa" "ecc" "aes" "summary")
                          "description" "rsa or ecc (Shor's algorithm), aes (Grover's algorithm), or summary for a table of common key sizes")
            "key_bits" (obj "type" "integer"
                            "description" "Key size in bits: RSA modulus 512-16384, elliptic-curve field 160-1024, AES 128/192/256. Not used for summary.")
            "physical_error_rate" (obj "type" "number"
                                       "description" "Physical gate error rate, default 0.001")
            "cycle_time_us" (obj "type" "number"
                                 "description" "Surface-code cycle time in microseconds, default 1")
            "reaction_time_us" (obj "type" "number"
                                    "description" "Classical reaction time per logical gate in microseconds, default 10")
            "max_depth_log2" (obj "type" "integer"
                                  "description" "For aes and summary: log2 of NIST's MAXDEPTH (sequential gate budget), 40, 64 or 96; default 40"))
       "required" #("target")
       "additionalProperties" nil))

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

(defparameter *tools*
  (vector
   (obj "name" "compile_quil"
        "description" "Compile a Quil program with Rigetti's quilc for an N-qubit linear-chain chip (neighbouring qubits only), using native gates RX(±pi/2), RZ(theta) and CZ. Returns the compiled Quil plus single- and two-qubit gate counts. Use it to see how a circuit maps to hardware and to compare circuit costs."
        "inputSchema" (input-schema *max-compile-qubits*)
        "annotations" (obj "readOnlyHint" t "openWorldHint" nil))
   (obj "name" "simulate_quil"
        "description" "Run a Quil program on Rigetti's QVM noiseless state-vector simulator, starting from |0...0>. Returns each basis state with its probability and amplitude. Maximum 24 qubits. Use it to verify that a circuit produces the intended state."
        "inputSchema" (input-schema *max-sim-qubits*)
        "annotations" (obj "readOnlyHint" t "openWorldHint" nil))
   (obj "name" "estimate_quantum_attack"
        "description" "Estimate the quantum resources needed to break RSA or elliptic-curve keys with Shor's algorithm (logical qubits, Toffoli gates, surface-code physical qubits, runtime) or AES keys with Grover's algorithm (NIST's depth-limited cost model). Returns the model estimate next to published estimates with sources, the classical security level and the post-quantum replacement (ML-KEM, ML-DSA, SLH-DSA). Use target \"summary\" for a table of common key sizes. Results are order-of-magnitude estimates under the stated hardware assumptions, which can be changed."
        "inputSchema" *estimate-schema*
        "annotations" (obj "readOnlyHint" t "openWorldHint" nil))))

;;; ---------- MCP methods ----------

(define-condition unknown-method (error)
  ((name :initarg :name :reader unknown-method-name)))

(defun initialize-result (params)
  (obj "protocolVersion" (or (gethash "protocolVersion" params) *default-protocol-version*)
       "capabilities" (obj "tools" (obj))
       "serverInfo" (obj "name" "quil-mcp" "version" *server-version*)
       "instructions" "Quantum computing tools backed by Rigetti's quilc compiler and QVM simulator. Programs are written in Quil (e.g. H 0, CNOT 0 1, RX(pi/2) 0, CPHASE(pi/4) 0 1). Verify a circuit with simulate_quil before presenting it as correct, and use compile_quil to report hardware cost. For questions about when quantum computers could break RSA, elliptic-curve or AES keys, use estimate_quantum_attack and cite the sources it returns."))

(defun call-tool (params)
  (let* ((name (gethash "name" params))
         (args (let ((a (gethash "arguments" params)))
                 (if (hash-table-p a) a (obj))))
         (quil (gethash "quil" args))
         (n    (gethash "n_qubits" args)))
    (if (equal name "estimate_quantum_attack")
        (log-line "tools/call ~A (target=~A key_bits=~A)" name
                  (gethash "target" args) (gethash "key_bits" args))
        (log-line "tools/call ~A (n_qubits=~A)" name n))
    ;; Tool failures are returned as isError results, so the model can read
    ;; the message (e.g. a Quil parse error) and correct itself.
    (handler-case
        (sb-ext:with-timeout *timeout-seconds*
          (text-result
           (cond ((equal name "compile_quil")  (tool-compile-quil quil n))
                 ((equal name "simulate_quil") (tool-simulate-quil quil n))
                 ((equal name "estimate_quantum_attack") (tool-estimate args))
                 (t (error "Unknown tool: ~A" name)))))
      (sb-ext:timeout ()
        (text-result (format nil "Timed out after ~D seconds" *timeout-seconds*) :error t))
      (serious-condition (e)            ; parse errors, type errors, heap exhaustion
        (text-result (format nil "Error: ~A" e) :error t)))))

(defun dispatch (method params)
  (cond ((equal method "initialize") (initialize-result params))
        ((equal method "ping")       (obj))
        ((equal method "tools/list") (obj "tools" *tools*))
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
