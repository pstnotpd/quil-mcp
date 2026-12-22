;;;; circuit.lisp -- from Quil to a native circuit for a given chip
;;;;
;;;; quilc maps the program onto the chip's connections. The result is reduced
;;;; to a list of operations every supported chip has, and written as
;;;; OpenQASM 3 (IBM) or cQASM 3.0 (Quantum Inspire):
;;;;
;;;;   (:rz angle q)  (:sx q)  (:x q)  (:cz q r)  (:measure q bit)
;;;;
;;;; quilc's API is used through "::" because the chip constructors are
;;;; internal (checked against quilc 2026-12-10).

(in-package #:quil-mcp)

;;; ---------- What a provider implements ----------

(defgeneric login (target)
  (:documentation "Sign in from a terminal and save the credentials."))
(defgeneric describe-backends (target)
  (:documentation "The backends as text."))
(defgeneric find-device (target name)
  (:documentation "The DEVICE called NAME, or a sensible default when NAME is NIL."))
(defgeneric write-circuit (target native)
  (:documentation "The NATIVE circuit in the provider's language."))
(defgeneric submit (target device circuit shots max-seconds)
  (:documentation "Send CIRCUIT as a job and return the provider's job id."))
(defgeneric job-state (target id)
  (:documentation "One of :queued :running :done :failed :cancelled :unknown, and a message."))
(defgeneric job-counts (target id record)
  (:documentation "Shot counts of a finished job, given its saved RECORD: a table from
bit strings, one bit per label and bit 0 rightmost, to counts."))
(defgeneric cancel (target id))

;;; ---------- The source program ----------

(defun instructions (program)
  (coerce (cl-quil::parsed-program-executable-code program) 'list))

(defun gate-qubits (instr)
  (mapcar #'cl-quil::qubit-index (cl-quil::application-arguments instr)))

(defun measured-qubit (instr)
  (cl-quil::qubit-index (cl-quil::measurement-qubit instr)))

(defun address-label (instr)
  (let ((ref (cl-quil::measure-address instr)))
    (format nil "~A[~D]" (cl-quil::memory-ref-name ref) (cl-quil::memory-ref-position ref))))

(defun check-instructions (program)
  "Reject what the run targets cannot do: control flow, feedback, resets,
free parameters and reuse of a qubit after its measurement."
  (let ((measured '()) (addresses '()))
    (dolist (instr (instructions program))
      (typecase instr
        (cl-quil::gate-application
         (unless (every #'cl-quil::is-constant (cl-quil::application-parameters instr))
           (error "Gate parameters must be numbers, not memory references (~A)"
                  (cl-quil::application-operator-root-name instr)))
         (let ((again (intersection (gate-qubits instr) measured)))
           (when again
             (error "Qubit ~D is used after it was measured; put all measurements at the end"
                    (first again)))))
        (cl-quil::measure
         (when (member (measured-qubit instr) measured)
           (error "Qubit ~D is measured twice" (measured-qubit instr)))
         (when (member (address-label instr) addresses :test #'string=)
           (error "Two measurements write to ~A" (address-label instr)))
         (push (address-label instr) addresses)
         (push (measured-qubit instr) measured))
        ((or cl-quil::pragma cl-quil::halt cl-quil::no-operation))
        (t (error "run_circuit only accepts gates and MEASURE q ro[i]; found ~A"
                  (with-output-to-string (s) (cl-quil::print-instruction instr s))))))
    program))

(defun memory-order (instr)
  (let ((ref (cl-quil::measure-address instr)))
    (list (cl-quil::memory-ref-name ref) (cl-quil::memory-ref-position ref))))

(defun prepare-program (quil)
  "Parse and check QUIL, adding a measurement of every used qubit if it has none.
Returns the program, its text and the labels of its classical bits, bit 0 first."
  (unless (stringp quil)
    (error "quil must be a string containing a Quil program"))
  (let* ((program (check-instructions (cl-quil:parse-quil quil)))
         (gates (remove-if-not (lambda (i) (typep i 'cl-quil::gate-application))
                               (instructions program)))
         (measures (remove-if-not (lambda (i) (typep i 'cl-quil::measure))
                                  (instructions program))))
    (cond
      (measures
       (values program quil
               (mapcar #'address-label
                       (sort (copy-list measures)
                             (lambda (a b)
                               (destructuring-bind ((na pa) (nb pb))
                                   (list (memory-order a) (memory-order b))
                                 (or (string< na nb) (and (string= na nb) (< pa pb)))))))))
      ((null gates) (error "The program has no gates and no measurements"))
      (t
       (let* ((qubits (sort (remove-duplicates (mapcan (lambda (g) (copy-list (gate-qubits g))) gates)) #'<))
              (name (if (search "DECLARE ro" quil) "quil_mcp_ro" "ro")))
         (prepare-program
          (format nil "DECLARE ~A BIT[~D]~%~A~%~{~A~%~}" name (1+ (reduce #'max qubits)) quil
                  (loop :for q :in qubits :collect (format nil "MEASURE ~D ~A[~D]" q name q)))))))))

;;; ---------- Chips ----------

(defstruct calibration
  "Error probabilities from the provider. Missing entries mean unknown."
  (gate-1q (make-hash-table))                 ; q -> error of SX and X
  (gate-2q (make-hash-table :test #'equal))   ; (low high) -> error of CZ
  (read-1-as-0 (make-hash-table))             ; q -> P(read 0 | was 1)
  (read-0-as-1 (make-hash-table))
  (date nil))

(defstruct device
  target name id qubits edges calibration max-shots default-shots
  (online t) (notes '()) (angle-step nil))

(defun edge (a b) (list (min a b) (max a b)))

(defun readout-error (cal q)
  (let ((a (gethash q (calibration-read-1-as-0 cal)))
        (b (gethash q (calibration-read-0-as-1 cal))))
    (and a b (/ (+ a b) 2))))

(defun set-fidelity (object error &key (if (constantly t)))
  "Give the gates of hardware OBJECT whose binding satisfies IF the fidelity 1-ERROR."
  (when error
    (let ((table (cl-quil::hardware-object-gate-information object)))
      (loop :for key :being :the :hash-keys :of table :using (hash-value record)
            :when (funcall if key)
              :collect (cons key (cl-quil::copy-gate-record
                                  record :fidelity (float (max 0.01d0 (- 1 error)) 1d0)))
                :into new
            :finally (loop :for (key . record) :in new
                           :do (setf (gethash key table) record))))))

(defun build-chip (device)
  "A quilc chip with DEVICE's connections, and its error rates when known, so
that quilc places the circuit on good qubits."
  (let ((chip (cl-quil::make-chip-specification
               :generic-rewriting-rules (coerce (cl-quil::global-rewriting-rules) 'vector)))
        (cal (device-calibration device)))
    (cl-quil::install-generic-compilers chip ':cz)
    (dotimes (q (device-qubits device))
      (let ((object (cl-quil::build-qubit q :type '(:rz :x/2 :measure))))
        (when cal
          (set-fidelity object (gethash q (calibration-gate-1q cal))
                        :if (lambda (key)
                              (and (typep key 'cl-quil::gate-binding)
                                   (let ((p (first (cl-quil::gate-binding-parameters key))))
                                     (and (realp p) (/= p 0))))))
          (set-fidelity object (readout-error cal q)
                        :if (lambda (key) (typep key 'cl-quil::measure-binding))))
        (cl-quil::adjoin-hardware-object object chip)))
    (loop :for (a b) :in (device-edges device)
          :for link := (cl-quil::install-link-onto-chip chip a b :architecture ':cz)
          :do (when cal (set-fidelity link (gethash (edge a b) (calibration-gate-2q cal)))))
    (cl-quil::warm-hardware-objects chip)))

;;; ---------- Native circuits ----------

(defstruct native
  ops        ; the operations, in order
  labels     ; classical bit i -> name in the Quil program, e.g. "ro[0]"
  qubits)    ; number of qubits on the chip

(defun wrap-angle (a)
  "A in (-pi, pi], with rounding noise around 0 and pi removed."
  (let ((r (- a (* 2 pi (round a (* 2 pi))))))
    (cond ((< (abs r) 1d-9) 0d0)
          ((< (- pi (abs r)) 1d-9) pi)
          (t r))))

(defun merge-rotations (ops)
  "Reduce ops (:rx angle q), (:rz angle q), (:cz q r), (:measure q bit) to the native set.

RZ is not applied where it stands but accumulated per qubit: it commutes with
CZ and measurement and has no effect on a qubit still in |0>. It is written out
only in front of an RX. This removes the pairs of arbitrary angles quilc leaves
on both sides of a CZ, which would suffer on chips that round angles."
  (let ((phase (make-hash-table)) (moved (make-hash-table)) (out '()))
    (flet ((add-phase (a q) (setf (gethash q phase) (wrap-angle (+ a (gethash q phase 0d0)))))
           (flush-phase (q)
             (let ((a (gethash q phase 0d0)))
               (when (and (gethash q moved) (/= a 0)) (push (list :rz a q) out))
               (setf (gethash q phase) 0d0
                     (gethash q moved) t))))
      (dolist (op ops (nreverse out))
        (ecase (first op)
          (:rz (add-phase (second op) (third op)))
          (:rx
           (destructuring-bind (angle q) (rest op)
             (let ((a (wrap-angle angle)))
               (flet ((is (x) (< (abs (- a x)) 1d-7)))
                 (cond ((is 0))
                       ((is pi)              ; X RZ(p) = RZ(-p) X
                        (let ((p (gethash q phase 0d0)))
                          (when (gethash q moved) (setf (gethash q phase) (wrap-angle (- p))))
                          (unless (gethash q moved) (setf (gethash q phase) 0d0))
                          (setf (gethash q moved) t)
                          (push (list :x q) out)))
                       ((is (/ pi 2)) (flush-phase q) (push (list :sx q) out))
                       ((is (/ pi -2))       ; RX(-t) = RZ(pi) RX(t) RZ(pi)
                        (add-phase pi q) (flush-phase q)
                        (push (list :sx q) out)
                        (add-phase pi q))
                       (t (error "quilc produced RX(~F), which is not a native gate" angle)))))))
          (:cz (push op out))
          (:measure (push op out)))))))

(defun compile-native (quil device &optional (chip (build-chip device)))
  "Compile QUIL for DEVICE. Returns a NATIVE circuit."
  (multiple-value-bind (program text labels) (prepare-program quil)
    (let ((needed (cl-quil::qubits-needed program)))
      (when (> needed (device-qubits device))
        (error "The program uses qubit ~D, but ~A has ~D qubits" (1- needed)
               (device-name device) (device-qubits device))))
    ;; PARTIAL lets quilc choose the qubits. Without it a program that happens
    ;; to fit stays on the qubits it names, however bad those are.
    (let* ((source (if (search "INITIAL_REWIRING" text) text
                       (format nil "PRAGMA INITIAL_REWIRING \"PARTIAL\"~%~A" text)))
           (ops (or (compile-with-measurements source labels chip)
                    (compile-without-measurements source labels chip)))
           (native (make-native :ops (measurements-last (merge-rotations ops))
                                :labels labels :qubits (device-qubits device))))
      (dolist (op (native-ops native) native)
        (when (and (eq (first op) :cz)
                   (not (member (edge (second op) (third op)) (device-edges device) :test #'equal)))
          (error "Internal error: CZ ~D ~D is not a connection of ~A"
                 (second op) (third op) (device-name device)))))))

(defun native-op (instr labels)
  "INSTR from quilc's output as an operation, or NIL if it does nothing."
  (typecase instr
    (cl-quil::gate-application
     (let ((name (cl-quil::application-operator-root-name instr))
           (args (gate-qubits instr))
           (angle (let ((p (first (cl-quil::application-parameters instr))))
                    (and p (float (realpart (cl-quil::constant-value p)) 1d0)))))
       (cond ((string= name "RZ") (list :rz angle (first args)))
             ((string= name "RX") (list :rx angle (first args)))
             ((string= name "CZ") (list :cz (first args) (second args)))
             (t (error "quilc left a non-native gate: ~A" name)))))
    (cl-quil::measure
     (list :measure (measured-qubit instr) (position (address-label instr) labels :test #'string=)))
    ((or cl-quil::pragma cl-quil::halt cl-quil::no-operation) nil)
    (t (error "quilc produced an unexpected instruction: ~A" instr))))

(defun compile-with-measurements (source labels chip)
  "The compiled operations, or NIL if quilc uses a qubit after measuring it.
It does that to route another qubit through it, which is correct but would be
a mid-circuit measurement. Including the measurements makes quilc prefer
qubits with good readout."
  (let ((ops (loop :for instr :in (instructions (cl-quil:compiler-hook (cl-quil:parse-quil source) chip))
                   :for op := (native-op instr labels)
                   :when op :collect op))
        (measured '()))
    (dolist (op ops ops)
      (when (intersection (op-qubits op) measured) (return nil))
      (when (eq (first op) :measure) (push (second op) measured)))))

(defun compile-without-measurements (source labels chip)
  "Compile the gates only, then measure each qubit where quilc left it."
  (let* ((program (cl-quil:parse-quil source))
         (measures (remove-if-not (lambda (i) (typep i 'cl-quil::measure)) (instructions program))))
    (setf (cl-quil::parsed-program-executable-code program)
          (coerce (remove-if (lambda (i) (typep i 'cl-quil::measure)) (instructions program)) 'vector))
    (let* ((compiled (cl-quil:compiler-hook program chip))
           (places (or (cl-quil::extract-final-exit-rewiring-vector compiled)
                       (error "quilc did not report where the qubits ended up"))))
      (append (loop :for instr :in (instructions compiled)
                    :for op := (native-op instr labels)
                    :when op :collect op)
              (loop :for m :in measures
                    :collect (list :measure (aref places (measured-qubit m))
                                   (position (address-label m) labels :test #'string=)))))))

(defun measurements-last (ops)
  "Move measurements to the end; valid because no measured qubit is used again."
  (flet ((measurep (op) (eq (first op) :measure)))
    (append (remove-if #'measurep ops) (remove-if-not #'measurep ops))))

(defun op-qubits (op)
  (ecase (first op)
    (:rz (list (third op)))
    ((:sx :x :measure) (list (second op)))
    (:rx (list (third op)))
    (:cz (rest op))))

(defun used-qubits (native)
  (sort (remove-duplicates (mapcan (lambda (op) (copy-list (op-qubits op))) (native-ops native))) #'<))

(defun measured-qubits (native)
  "The chip qubit behind each classical bit, bit 0 first."
  (let ((qubits (make-array (length (native-labels native)))))
    (dolist (op (native-ops native) qubits)
      (when (eq (first op) :measure)
        (setf (aref qubits (third op)) (second op))))))

(defun count-ops (native &rest kinds)
  (count-if (lambda (op) (member (first op) kinds)) (native-ops native)))

(defun estimated-success (native cal)
  "Probability that no gate or readout error happens, or NIL if data is missing."
  (let ((p 1d0))
    (dolist (op (native-ops native) p)
      (let ((e (ecase (first op)
                 (:rz 0)
                 ((:sx :x) (gethash (second op) (calibration-gate-1q cal)))
                 (:cz (gethash (edge (second op) (third op)) (calibration-gate-2q cal)))
                 (:measure (readout-error cal (second op))))))
        (if e (setf p (* p (- 1 e))) (return nil))))))

(defun worst-rounding (native step)
  "Largest change of an RZ angle when the chip rounds it to multiples of STEP."
  (loop :for op :in (native-ops native)
        :when (eq (first op) :rz)
          :maximize (abs (- (second op) (* step (round (second op) step))))))

;;; ---------- Writers ----------

(defun angle-text (a)
  "A as a decimal, or as a fraction of pi when it is one."
  (loop :for d :in '(1 2 3 4 6 8 16 32)
        :for n := (round (* a d) pi)
        :when (and (/= n 0) (< (abs (- a (/ (* n pi) d))) 1d-12))
          :return (format nil "~:[~D*~;~*~]pi~:[/~D~;~]" (= n 1) n (= d 1) d)
        :finally (return (format nil "~,15F" a))))

(defun write-openqasm (native)
  "OpenQASM 3 on hardware qubits, as IBM executes it."
  (with-output-to-string (s)
    (format s "OPENQASM 3.0;~%include \"stdgates.inc\";~%bit[~D] c;~%" (length (native-labels native)))
    (dolist (op (native-ops native))
      (ecase (first op)
        (:rz (format s "rz(~A) $~D;~%" (angle-text (second op)) (third op)))
        (:sx (format s "sx $~D;~%" (second op)))
        (:x (format s "x $~D;~%" (second op)))
        (:cz (format s "cz $~D, $~D;~%" (second op) (third op)))
        (:measure (format s "c[~D] = measure $~D;~%" (third op) (second op)))))))

(defun write-cqasm (native)
  "cQASM 3.0 with the full qubit register of the chip.

Every qubit is measured into the bit with its own number. The language
documentation says results are ordered by classical bit, but the QX emulator
returns one bit per qubit of the chip, whatever the bit register looks like
(seen 2026-12-22). With this layout both mean the same."
  (with-output-to-string (s)
    (format s "version 3.0~%~%qubit[~D] q~%bit[~D] b~%~%"
            (native-qubits native) (native-qubits native))
    (dolist (op (native-ops native))
      (ecase (first op)
        (:rz (format s "Rz(~A) q[~D]~%" (angle-text (second op)) (third op)))
        (:sx (format s "X90 q[~D]~%" (second op)))
        (:x (format s "X q[~D]~%" (second op)))
        (:cz (format s "CZ q[~D], q[~D]~%" (second op) (third op)))
        (:measure (format s "b[~D] = measure q[~:*~D]~%" (second op)))))))
