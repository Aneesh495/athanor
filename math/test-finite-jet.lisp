;;;; Independent finite jet mathematical suite, direct SBCL entry point.
(load (merge-pathnames "finite-jet.lisp" *load-truename*))
(in-package #:athanor-finite-jet)

(defun check (truth)
  (unless truth (error "Finite jet assertion failed")))
(defun rejects (thunk)
  (handler-case (progn (funcall thunk) nil) (error () t)))
(defun same (a b)
  (equalp (jet-coefficients a) (jet-coefficients b)))
(defun small-vectors ()
  (loop for a from -2 to 2 append
        (loop for b from -2 to 2 append
              (loop for c from -2 to 2 collect (vector a b c)))))
(defun direct-product (xs ys)
  ;; Independent pair enumeration, not the native multiplication loops.
  (loop for degree from 0 to 2
        collect (loop for i from 0 to 2 sum
                     (loop for j from 0 to 2
                           when (= (+ i j) degree)
                           sum (* (aref xs i) (aref ys j))))))
(defun test-finite-ring ()
  (let ((vectors (small-vectors)))
    (dolist (xs vectors)
      (let ((a (make-jet 2 xs)))
        (dolist (ys vectors)
          (let ((b (make-jet 2 ys)))
            (check (equalp (jet-coefficients (jet-mul a b))
                           (coerce (direct-product xs ys) 'vector)))
            (check (same (jet-mul a b) (jet-mul b a)))))
        (check (same (jet-mul a (jet-one 2)) a))
        (check (same (jet-sub (jet-add a a) a) a))
        (check (same (jet-power a 3) (jet-mul a (jet-mul a a))))
        (unless (zerop (aref xs 0))
          (check (same (jet-mul a (jet-inv a)) (jet-one 2)))
          (check (same (jet-div a a) (jet-one 2)))))))
  (format t "[PASS] FINITE-RING 15625 independent product controls~%"))

(defun test-exact-boundaries ()
  (let* ((huge (ash 1 200))
         (a (make-jet 8 (list 1/3 huge -7/13)))
         (derived (jet-derivative a)))
    (check (same (jet-integral derived 1/3) a))
    (let ((copy (jet-coefficients a))) (setf (aref copy 0) 99))
    (check (= (jet-coefficient a 0) 1/3))
    (check (same (jet-mul a (jet-inv a)) (jet-one 8))))
  (check (rejects (lambda () (make-jet 2 #(1.0)))))
  (check (rejects (lambda () (make-jet 0 #(1 2)))))
  (check (rejects (lambda () (jet-inv (make-jet 1 #(0 1))))))
  (check (rejects (lambda () (jet-derivative (jet-one 0)))))
  (check (rejects (lambda () (jet-coefficient (jet-one 2) 3))))
  (check (rejects (lambda () (jet-add (jet-one 1) (jet-one 2)))))
  (check (rejects (lambda () (jet-integral (jet-one 256)))))
  (format t "[PASS] EXACT-BOUNDARIES rationals, order loss, immutability, invalid domains~%"))

(test-finite-ring)
(test-exact-boundaries)

(defun independent-compose (a b n)
  ;; Explicit expansion by powers; not Horner composition.
  (let ((result (make-array (1+ n) :initial-element 0))
        (power (make-array (1+ n) :initial-element 0)))
    (setf (aref power 0) 1)
    (dotimes (k (1+ n))
      (dotimes (i (1+ n))
        (incf (aref result i) (* (aref a k) (aref power i))))
      (let ((next (make-array (1+ n) :initial-element 0)))
        (dotimes (degree (1+ n))
          (setf (aref next degree)
                (loop for j from 0 to degree
                      sum (* (aref power j) (aref b (- degree j))))))
        (setf power next)))
    result))

(defun independent-lagrange (forward n)
  ;; For degree n, invert f(t)/t using ordinary exact coefficient recurrence,
  ;; then obtain [t^(n-1)] (t/f(t))^n / n by dense plain convolution.
  (let* ((f (jet-coefficients forward))
         (unit (make-array n :initial-element 0))
         (power (make-array n :initial-element 0)))
    (setf (aref unit 0) (/ (aref f 1)) (aref power 0) 1)
    (loop for k from 1 below n
          do (setf (aref unit k)
                   (/ (- (loop for j from 1 to k
                               sum (* (aref f (1+ j)) (aref unit (- k j)))))
                      (aref f 1))))
    (dotimes (i n)
      (let ((next (make-array n :initial-element 0)))
        (dotimes (k n)
          (setf (aref next k)
                (loop for j from 0 to k
                      sum (* (aref power j) (aref unit (- k j))))))
        (setf power next)))
    (/ (aref power (1- n)) n)))

(defun test-composition-and-reversion ()
  (dolist (slope '(-2 -1 1 2))
    (loop for b from -2 to 2 do
      (loop for c from -2 to 2 do
        (let* ((a (make-jet 5 (vector 0 slope b c)))
               (inverse (jet-revert a)))
          (check (jet-reversion-certificate-p a inverse))
          (check (equalp (jet-coefficients (jet-compose a inverse))
                         (independent-compose (jet-coefficients a)
                                              (jet-coefficients inverse) 5)))
          (loop for n from 1 to 5 do
            (check (= (jet-coefficient inverse n)
                      (independent-lagrange a n))))))))
  (let ((a (make-jet 4 #(0 1 1))))
    (check (equalp (jet-coefficients (jet-revert a)) #(0 1 -1 2 -5)))
    (check (not (jet-reversion-certificate-p a (make-jet 4 #(0 1 -1 2 -4))))))
  (check (rejects (lambda () (jet-compose (jet-one 2) (jet-one 2)))))
  (check (rejects (lambda () (jet-revert (make-jet 2 #(0 0 1))))))
  (check (rejects (lambda () (jet-revert (jet-zero 33)))))
  (format t "[PASS] COMPOSITION-REVERSION 100 independent Lagrange controls~%"))

(test-composition-and-reversion)

(defun independent-binomial (n k)
  (if (or (< k 0) (> k n)) 0
      (loop with result = 1 for i from 1 to k
            do (setf result (/ (* result (- n i -1)) i))
            finally (return result))))

(defun test-polynomial-translation-and-pade ()
  (dolist (xs (small-vectors))
    (loop for center from -2 to 2 do
      (let ((jet (jet-from-polynomial 4 xs center)))
        (loop for k from 0 to 4 do
          (check (= (jet-coefficient jet k)
                    (loop for j from k below (length xs)
                          sum (* (aref xs j) (independent-binomial j k)
                                 (expt center (- j k))))))))))
  (let ((geometry (jet-rational-function 6 #(1) #(1 -1) 0)))
    (check (equalp (jet-coefficients geometry) #(1 1 1 1 1 1 1)))
    (multiple-value-bind (p q) (jet-pade geometry 0 1)
      (check (equalp p #(1)))
      (check (equalp q #(1 -1)))
      (check (jet-pade-certificate-p geometry p q 0 1))))
  (let ((exp-prefix (make-jet 4 #(1 1 1/2 1/6 1/24))))
    (multiple-value-bind (p q) (jet-pade exp-prefix 2 2)
      (check (equalp p #(1 1/2 1/12)))
      (check (equalp q #(1 -1/2 1/12)))
      (check (jet-pade-certificate-p exp-prefix p q 2 2))
      (check (not (jet-pade-certificate-p exp-prefix p #(1 -1/2 1/13) 2 2)))))
  (loop for a in '(-3 -2 -1 1 2 3) do
    (let ((jet (jet-rational-function 5 #(1 2) (vector 1 a) 0)))
      (unless (= a 2) ; cancellation makes the system nonunique
        (multiple-value-bind (p q) (jet-pade jet 1 1)
          (check (equalp p #(1 2)))
          (check (equalp q (vector 1 a)))))))
  (check (rejects (lambda () (jet-rational-function 3 #(1) #(0 1) 0))))
  (check (rejects (lambda () (jet-pade (jet-one 4) 1 1))))
  (check (rejects (lambda () (jet-pade (jet-one 2) 2 1))))
  (format t "[PASS] TRANSLATION-PADE 625 direct binomial Taylor controls and exact residuals~%"))

(test-polynomial-translation-and-pade)
