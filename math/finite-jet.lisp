;;;; Standalone exact truncated formal power series over Q.
;;;; No expression evaluator or linkage to Athanor's optimization runtime.

(defpackage #:athanor-finite-jet
  (:use #:cl)
  (:export #:make-jet #:jet-order #:jet-coefficients #:jet-coefficient
           #:jet-add #:jet-sub #:jet-mul #:jet-inv #:jet-div #:jet-power
           #:jet-derivative #:jet-integral #:jet-one #:jet-zero))
(in-package #:athanor-finite-jet)

(defconstant +max-order+ 256)

(defstruct (finite-jet (:constructor %make-jet (coeffs)))
  (coeffs #() :type simple-vector :read-only t))

(defun check-order (order)
  (unless (and (integerp order) (<= 0 order +max-order+))
    (error "Expected integer order 0..~D" +max-order+))
  order)

(defun make-jet (order coefficients)
  "Coefficients through ORDER, ascending powers, padded by exact zero.
   A supplied coefficient above the truncation boundary is rejected."
  (check-order order)
  (unless (and (typep coefficients 'sequence)
               (<= (length coefficients) (1+ order)))
    (error "Invalid coefficient sequence for finite order"))
  (let ((out (make-array (1+ order) :initial-element 0)))
    (dotimes (i (length coefficients))
      (let ((value (elt coefficients i)))
        (unless (rationalp value) (error "Jet coefficients must be rational"))
        (setf (aref out i) value)))
    (%make-jet out)))

(defun jet-order (jet) (1- (length (finite-jet-coeffs jet))))
(defun jet-coefficients (jet) (copy-seq (finite-jet-coeffs jet)))
(defun jet-coefficient (jet index)
  (unless (and (integerp index) (<= 0 index (jet-order jet)))
    (error "Coefficient outside known finite jet"))
  (aref (finite-jet-coeffs jet) index))

(defun jet-zero (order) (make-jet order #()))
(defun jet-one (order) (make-jet order #(1)))

(defun same-order (a b)
  (unless (= (jet-order a) (jet-order b))
    (error "Finite jets must have the same known order"))
  (jet-order a))

(defun jet-add (a b)
  (let ((n (same-order a b)))
    (make-jet n (map 'vector #'+ (finite-jet-coeffs a) (finite-jet-coeffs b)))))

(defun jet-sub (a b)
  (let ((n (same-order a b)))
    (make-jet n (map 'vector #'- (finite-jet-coeffs a) (finite-jet-coeffs b)))))

(defun jet-mul (a b)
  "Truncated Cauchy multiplication, exact in Q[t]/(t^(n+1))."
  (let* ((n (same-order a b))
         (out (make-array (1+ n) :initial-element 0)))
    (dotimes (i (1+ n))
      (loop for j from 0 to (- n i)
            do (incf (aref out (+ i j))
                     (* (jet-coefficient a i) (jet-coefficient b j)))))
    (%make-jet out)))

(defun jet-inv (a)
  "Formal reciprocal exists exactly when the constant coefficient is nonzero."
  (let* ((n (jet-order a))
         (c (jet-coefficient a 0))
         (out (make-array (1+ n) :initial-element 0)))
    (when (zerop c) (error "A jet with zero constant is not a unit"))
    (setf (aref out 0) (/ c))
    (loop for k from 1 to n
          do (setf (aref out k)
                   (/ (- (loop for i from 1 to k
                               sum (* (jet-coefficient a i)
                                      (aref out (- k i)))))
                      c)))
    (%make-jet out)))

(defun jet-div (a b)
  (same-order a b)
  (jet-mul a (jet-inv b)))

(defun jet-power (a exponent)
  "Nonnegative integer power by repeated squaring in the truncated ring."
  (unless (and (integerp exponent) (<= 0 exponent 1000000))
    (error "Expected finite nonnegative integer exponent <= 1000000"))
  (let ((out (jet-one (jet-order a))) (base a) (k exponent))
    (loop while (plusp k)
          do (when (oddp k) (setf out (jet-mul out base)))
             (setf k (ash k -1))
             (when (plusp k) (setf base (jet-mul base base))))
    out))

(defun jet-derivative (a)
  "One derivative loses one known coefficient. Order zero cannot be differentiated."
  (let ((n (jet-order a)))
    (when (zerop n) (error "Derivative requires a known first coefficient"))
    (make-jet (1- n)
              (loop for i from 1 to n collect (* i (jet-coefficient a i))))))

(defun jet-integral (a &optional (constant 0))
  "Formal antiderivative with an explicitly supplied rational constant."
  (make-jet (1+ (jet-order a))
            (cons constant
                  (loop for i from 0 to (jet-order a)
                        collect (/ (jet-coefficient a i) (1+ i))))))
