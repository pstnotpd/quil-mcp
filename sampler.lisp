;;;; sampler.lisp -- shot counts from QVM, ideal or with a device's error rates

(in-package #:quil-mcp)

(defparameter *max-noisy-qubits* 12)

(defun final-amplitudes (program n)
  "The state of an N-qubit QVM after PROGRAM, which must not measure."
  (let ((q (qvm:make-qvm n)))
    (qvm:load-program q program)
    (qvm:run q)
    (qvm::amplitudes q)))

(defun sample-states (amplitudes shots function)
  "Draw SHOTS basis states from AMPLITUDES and call FUNCTION on each index."
  (let* ((n (length amplitudes))
         (cumulative (make-array n :element-type 'double-float))
         (sum 0d0))
    (dotimes (i n)
      (incf sum (expt (abs (aref amplitudes i)) 2))
      (setf (aref cumulative i) (float sum 1d0)))
    (dotimes (k shots)
      (let ((r (random sum)) (lo 0) (hi (1- n)))
        ;; first index whose cumulative probability exceeds R
        (loop :while (< lo hi)
              :do (let ((mid (ash (+ lo hi) -1)))
                    (if (> (aref cumulative mid) r) (setf hi mid) (setf lo (1+ mid)))))
        (funcall function lo)))))

(defun bits-string (value width)
  "VALUE in binary, bit 0 rightmost, as IBM and Quantum Inspire write results."
  (format nil "~v,'0B" width value))

(defun sample-ideal (quil shots)
  "Shot counts without noise. Returns a table bitstring -> count and the labels."
  (multiple-value-bind (program text labels) (prepare-program quil)
    (declare (ignore text))
    (let* ((n (cl-quil::qubits-needed program))
           (measures (remove-if-not (lambda (i) (typep i 'cl-quil::measure)) (instructions program)))
           (wiring (loop :for m :in measures
                         :collect (cons (measured-qubit m)
                                        (position (address-label m) labels :test #'string=))))
           (counts (make-hash-table :test #'equal)))
      (when (> n *max-sim-qubits*)
        (error "The program uses ~D qubits; the simulator's limit is ~D" n *max-sim-qubits*))
      (setf (cl-quil::parsed-program-executable-code program)
            (coerce (remove-if (lambda (i) (typep i 'cl-quil::measure)) (instructions program)) 'vector))
      (sample-states (final-amplitudes program n) shots
                     (lambda (state)
                       (let ((value 0))
                         (loop :for (q . bit) :in wiring
                               :do (setf (ldb (byte 1 bit) value) (ldb (byte 1 q) state)))
                         (incf (gethash (bits-string value (length labels)) counts 0)))))
      (values counts labels))))

(defun gates-program (gates)
  (make-instance 'cl-quil:parsed-program
                 :gate-definitions nil :circuit-definitions nil :memory-definitions nil
                 :executable-code (coerce gates 'vector)))

(defun sample-noisy (native cal shots)
  "Shot counts with the gate and readout errors in CAL.

Each shot follows the circuit and, after each SX, X or CZ, applies a random
Pauli error with the probability that gives the calibrated average gate error
(depolarizing noise). Decay while qubits idle is not modelled, so real
hardware usually does worse."
  (let* ((qubits (used-qubits native))
         (n (length qubits))
         (width (length (native-labels native)))
         (counts (make-hash-table :test #'equal))
         (paulis '(nil "X" "Y" "Z")))
    (when (> n *max-noisy-qubits*)
      (error "The compiled circuit uses ~D qubits; qvm-noisy handles ~D" n *max-noisy-qubits*))
    (unless (estimated-success native cal)
      (error "The calibration data does not cover every gate in this circuit"))
    (labels ((index (q) (position q qubits))
             (pauli (name q) (and name (list (cl-quil::build-gate name '() (index q)))))
             (trajectory ()
               "The gates of one shot, and whether any error happened."
               (let ((errors nil) (gates '()))
                 (dolist (op (native-ops native) (values (nreverse gates) errors))
                   (flet ((add (gate) (push gate gates))
                          (hit (p) (when (< (random 1d0) p) (setf errors t))))
                     (ecase (first op)
                       (:rz (add (cl-quil::build-gate "RZ" (list (second op)) (index (third op)))))
                       ((:sx :x)
                        (let ((q (second op)))
                          (add (cl-quil::build-gate "RX" (list (if (eq (first op) :x) pi (/ pi 2))) (index q)))
                          ;; average error e -> probability e(d+1)/d of a Pauli error
                          (when (hit (* 3/2 (gethash q (calibration-gate-1q cal))))
                            (mapc #'add (pauli (nth (1+ (random 3)) paulis) q)))))
                       (:cz
                        (destructuring-bind (a b) (rest op)
                          (add (cl-quil::build-gate "CZ" '() (index a) (index b)))
                          (when (hit (* 5/4 (gethash (edge a b) (calibration-gate-2q cal))))
                            (multiple-value-bind (i j) (floor (1+ (random 15)) 4)
                              (mapc #'add (pauli (nth i paulis) a))
                              (mapc #'add (pauli (nth j paulis) b))))))
                       (:measure))))))
             (read-out (state)
               (let ((value 0))
                 (dolist (op (native-ops native))
                   (when (eq (first op) :measure)
                     (destructuring-bind (q bit) (rest op)
                       (let* ((b (ldb (byte 1 (index q)) state))
                              (flip (gethash q (if (= b 1) (calibration-read-1-as-0 cal)
                                                   (calibration-read-0-as-1 cal)))))
                         (setf (ldb (byte 1 bit) value) (if (< (random 1d0) flip) (- 1 b) b))))))
                 (incf (gethash (bits-string value width) counts 0)))))
      ;; Shots without a gate error share one simulation.
      (let ((clean 0) (clean-gates nil))
        (dotimes (k shots)
          (multiple-value-bind (gates errors) (trajectory)
            (if errors
                (sample-states (final-amplitudes (gates-program gates) n) 1 #'read-out)
                (setf clean (1+ clean) clean-gates gates))))
        (when (plusp clean)
          (sample-states (final-amplitudes (gates-program clean-gates) n) clean #'read-out))))
    (values counts (native-labels native))))

;;; ---------- Reporting ----------

(defun format-counts (counts labels &key (limit 32))
  "COUNTS (bitstring -> count) as text, most frequent first."
  (let* ((rows (sort (loop :for k :being :the :hash-keys :of counts :using (hash-value v)
                           :collect (cons k v))
                     (lambda (a b) (or (> (cdr a) (cdr b))
                                       (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))
         (total (reduce #'+ rows :key #'cdr)))
    (with-output-to-string (s)
      (format s "~D shots. Bits from left to right: ~{~A~^ ~}~%" total (reverse labels))
      (loop :for (bits . count) :in rows
            :repeat limit
            :do (format s "~A  ~6D  ~5,1F%~%" bits count (/ (* 100d0 count) (max 1 total))))
      (when (> (length rows) limit)
        (format s "... and ~D rarer outcomes (~D shots)~%" (- (length rows) limit)
                (reduce #'+ (nthcdr limit rows) :key #'cdr))))))
