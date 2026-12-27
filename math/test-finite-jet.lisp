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
  ;; A certificate predicate returns false for an incompatible mathematical
  ;; witness; algebra operations still reject mismatched truncations.
  (let ((a (make-jet 2 #(0 1 1))))
    (check (not (jet-reversion-certificate-p a (make-jet 1 #(0 1)))))
    (check (not (jet-reversion-certificate-p a nil)))
    (check (not (jet-reversion-certificate-p nil a)))
    (check (not (jet-reversion-certificate-p (jet-zero 0) (jet-zero 0))))
    (check (jet-reversion-certificate-p a (make-jet 2 #(0 1 -1)))))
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

(load (merge-pathnames "jet-receipt.lisp" *load-truename*))
(defun test-detached-receipts ()
  (let* ((f (make-jet 5 #(0 1 1)))
         (g (jet-revert f))
         (text (reversion-receipt f g)))
    (check (string= (verify-jet-receipt text) "REVERSION"))
    (check (rejects (lambda () (verify-jet-receipt (concatenate 'string text " ")))))
    (check (rejects (lambda () (verify-jet-receipt (subseq text 0 (1- (length text)))))))
    (let ((bad (concatenate 'string
                            (subseq text 0 (position #\Newline text :from-end t))
                            "0" (string #\Newline))))
      (check (rejects (lambda () (verify-jet-receipt bad))))))
  (let ((jet (make-jet 4 #(1 1 1/2 1/6 1/24))))
    (multiple-value-bind (p q) (jet-pade jet 2 2)
      (let ((text (pade-receipt jet p q 2 2)))
        (check (string= (verify-jet-receipt text) "PADE"))
        (check (rejects (lambda () (pade-receipt jet p #(1 -1/2 1/13) 2 2))))
        (check (rejects (lambda () (verify-jet-receipt "ATHANOR-FINITE-JET 2")))))))
  (check (rejects (lambda () (parse-rational-field "2/4"))))
  (check (rejects (lambda () (parse-rational-field "1/0"))))
  (format t "[PASS] DETACHED-RECEIPTS canonical exact replay and changed-witness rejection~%"))
(test-detached-receipts)

(defun factorial-exact (n)
  (loop with result = 1 for i from 2 to n
        do (setf result (* result i)) finally (return result)))

(defun test-hard-finite-order ()
  (let* ((jet (make-jet 32 #(0 1 -1)))
         (start (get-internal-real-time))
         (inverse (jet-revert jet)))
    (loop for k from 1 to 32 do
      (check (= (jet-coefficient inverse k)
                (/ (independent-binomial (* 2 (1- k)) (1- k)) k))))
    (let ((receipt (reversion-receipt jet inverse)))
      (check (string= (verify-jet-receipt receipt) "REVERSION"))
      (format t "finite reversion order32 receipt ~D bytes, ~,3F s~%"
              (length receipt) (/ (- (get-internal-real-time) start)
                                  (float internal-time-units-per-second 1.0d0)))))
  (let ((input (make-jet 32
                         (loop for k from 0 to 32 collect (/ (factorial-exact k)))))
        (start (get-internal-real-time))
        (m 16))
    (multiple-value-bind (p q) (jet-pade input m m)
      ;; Independent exact closed-form diagonal coefficients of exp(t).
      (loop for j from 0 to m
            for expected = (/ (* (factorial-exact (- (* 2 m) j))
                                 (factorial-exact m))
                              (* (factorial-exact (* 2 m))
                                 (factorial-exact (- m j))
                                 (factorial-exact j)))
            do (check (= (aref p j) expected))
               (check (= (aref q j) (* (if (evenp j) 1 -1) expected))))
      (check (string= (verify-jet-receipt (pade-receipt input p q m m)) "PADE"))
      (format t "finite diagonal Pade 16/16, ~,3F s~%"
              (/ (- (get-internal-real-time) start)
                 (float internal-time-units-per-second 1.0d0)))))
  (let ((powered (jet-power (make-jet 256 #(1 1)) 256)))
    (loop for k from 0 to 256 do
      (check (= (jet-coefficient powered k) (independent-binomial 256 k)))))
  (format t "[PASS] HARD-FINITE-ORDER reversion32, Pade16/16 and degree256~%"))
(test-hard-finite-order)

(defun test-partition-series ()
  ;; Independent integer coefficient DP, no finite-jet operations.
  (let* ((n 35)
         (expected (make-array (1+ n) :initial-element 0)))
    (setf (aref expected 0) 1)
    (loop for k from 1 to n by 2 do
      (loop for j from k to n do (incf (aref expected j) (aref expected (- j k)))))
    (let ((odd (jet-partition-series n :odd))
          (distinct (jet-partition-series n :distinct)))
      (check (equalp (jet-coefficients odd) expected))
      (check (same odd distinct))
      (check (= (jet-coefficient odd 35) 585))
      (check (= (reduce #'+ expected) 4310))))
  (check (same (jet-partition-series 0 :odd) (jet-one 0)))
  (check (rejects (lambda () (jet-partition-series 3 :unknown))))
  (format t "[PASS] PARTITION-SERIES 36 exact coefficient controls, two products and independent DP~%"))
(test-partition-series)

(defun test-pade-certificate-domain ()
  ;; A predicate rejects invalid mathematical objects; it must not throw
  ;; before checking their type, just as reversion-certificate-p does.
  (dolist (bad (list nil 3 #() '(1 2)))
    (check (not (jet-pade-certificate-p bad #(1) #(1) 0 0))))
  (let ((f (jet-one 2)))
    (check (jet-pade-certificate-p f #(1) #(1) 0 0))
    (check (not (jet-pade-certificate-p f #(1) #(1) 3 0)))
    (check (not (jet-pade-certificate-p f #(1) #(0) 0 0)))
    (check (not (jet-pade-certificate-p f #(1) #() 0 0))))
  (format t "[PASS] PADE-CERTIFICATE-DOMAIN invalid mathematical objects are false, not conditions~%"))
(test-pade-certificate-domain)

(defun test-known-prefix-shape ()
  (flet ((profile (xs)
           (multiple-value-list
             (jet-coefficient-shape-obstructions (make-jet (1- (length xs)) xs)))))
    ;; An observed prefix has no obstruction but two continuations disagree.
    (check (equal (profile #(1 2 3)) '(nil nil nil)))
    (check (equal (profile #(1 2 3 4)) '(nil nil nil)))
    (check (equal (profile #(1 2 3 5)) '(((2 -1)) nil nil)))
    (check (equal (profile #(1 2 6 5 6)) '(((1 -2) (3 -11)) nil (4))))
    ;; A long zero run can escape all adjacent minors.
    (check (equal (profile #(0 1 0 0 1)) '(nil (2 3) (4))))
    (check (equal (profile #(1/2 1/4 1/8)) '(nil nil nil)))
    (check (equal (profile #(0)) '(nil nil nil)))
    (check (rejects (lambda () (profile #(1 -1))))))
  ;; Independent exact Cauchy coefficient oracle across 81 pairs
  ;; of degree-one factors (three possible positive coefficients per axis). Verify observed product coefficients and shape.
  (loop for a from 1 to 3 do
    (loop for b from 1 to 3 do
      (loop for c from 1 to 3 do
        (loop for d from 1 to 3 do
          (let* ((product (jet-mul (make-jet 2 (vector a b))
                                   (make-jet 2 (vector c d))))
                 (expected (vector (* a c) (+ (* a d) (* b c)) (* b d))))
            (check (equalp expected (jet-coefficients product)))
            (check (null (first (multiple-value-list
                                 (jet-coefficient-shape-obstructions product))))))))))
  (format t "[PASS] PREFIX-SHAPE 81 exact product controls, divergent tails and internal gaps~%"))
(test-known-prefix-shape)

(defun test-polynomial-endpoint-orders ()
  ;; Independent leading coefficient of the local factorization. Each
  ;; factor with a root exactly at the endpoint contributes one zero.
  (labels ((linear-product (a b)
             (vector (* a b) (- (+ a b)) 1))
           (local-leading (r s x)
             (* (if (= r x) 1 (- x r)) (if (= s x) 1 (- x s)))))
    (loop for r from -3 to 3 do
      (loop for s from r to 3 do
        (loop for a from -4 to 3 do
          (loop for b from (1+ a) to 4 do
            (multiple-value-bind (i j left right)
                (polynomial-endpoint-orders (linear-product r s) a b)
              (check (= i (+ (if (= a r) 1 0) (if (= a s) 1 0))))
              (check (= j (+ (if (= b r) 1 0) (if (= b s) 1 0))))
              (check (= left (local-leading r s a)))
              (check (= right (local-leading r s b)))))))))
  (check (equal (multiple-value-list (polynomial-endpoint-orders #(5 4 1) -4 -1))
                '(0 0 5 2)))
  (check (equal (multiple-value-list (polynomial-endpoint-orders #(1/4 -1 1 0) 1/2 1))
                '(2 0 1 1/4)))
  (check (rejects (lambda () (polynomial-endpoint-orders #(0 0) -1 1))))
  (check (rejects (lambda () (polynomial-endpoint-orders #(1) 1 1))))
  (format t "[PASS] ENDPOINT-ORDERS 1008 exact factored polynomial interval controls~%"))
(test-polynomial-endpoint-orders)


(defun test-majorization-histogram-quotient ()
  (labels ((samples (n lo)
             (if (zerop n) (list nil)
                 (loop for x from lo to 6 append
                   (mapcar (lambda (tail) (cons x tail)) (samples (1- n) x)))))
           (hinge (xs threshold)
             (reduce #'+ xs :key (lambda (x) (max 0 (- x threshold))) :initial-value 0)))
    (let ((checked 0) (crossing 0))
      (loop for n from 1 to 5 do
        (let ((groups (make-hash-table)))
          (dolist (xs (samples n 0)) (push xs (gethash (reduce #'+ xs) groups)))
          (maphash
           (lambda (mass group)
             (declare (ignore mass))
             (dolist (a group)
               (dolist (b group)
                 (let* ((q (finite-majorization-jet a b))
                        (cs (jet-coefficients q)))
                   (incf checked)
                   (loop for k from 0 to (jet-order q) do
                     (check (= (aref cs k) (- (hinge a (1+ k)) (hinge b (1+ k))))))
                   (when (and (some #'plusp cs) (some #'minusp cs))
                     (incf crossing))))))
           groups)))
      (check (= checked 13933))
      (check (= crossing 1990))))
  (let ((q (finite-majorization-jet '(0 3 3) '(1 1 4))))
    (check (= (jet-coefficient q 0) 1))
    (check (= (jet-coefficient q 2) -1)))
  (check (rejects (lambda () (finite-majorization-jet '(1) '(2)))))
  (format t "[PASS] MAJORIZATION-JET 13933 exact hinge quotient controls and 1990 crossings~%"))
(test-majorization-histogram-quotient)


(defun test-finite-sample-continuation-ambiguity ()
  (labels ((samples (n)
             (if (zerop n) (list nil)
                 (loop for x from -2 to 2 append
                   (mapcar (lambda (tail) (cons x tail)) (samples (1- n))))))
           (evaluate (cs x)
             (loop for c across cs for j from 0 sum (* c (expt x j)))))
    (let ((checked 0))
      (loop for n from 1 to 4 do
        (dolist (xs (samples n))
          (loop for next from -2 to 2 do
            (multiple-value-bind (base other) (finite-sample-continuations xs next)
              (incf checked)
              (check (zerop (aref base n)))
              (dotimes (i n)
                (check (= (nth i xs) (evaluate base i) (evaluate other i))))
              (check (= next (evaluate other n)))
              (check (= (evaluate base n)
                        (loop for i below n
                              sum (* (if (evenp (- n 1 i)) 1 -1)
                                     (independent-binomial n i) (nth i xs)))))))))
      (check (= checked 3900)))
    (multiple-value-bind (a b) (finite-sample-continuations #(1 -1 -2 -2) 0)
      (check (= (evaluate a 4) -1))
      (check (= (evaluate b 4) 0))
      (check (not (equalp a b))))
    (check (rejects (lambda () (finite-sample-continuations #() 1))))
    (check (rejects (lambda () (finite-sample-continuations #(1.0) 2)))))
  (format t "[PASS] SAMPLE-CONTINUATIONS 3900 exact competing continuations~%"))
(test-finite-sample-continuation-ambiguity)

(defun test-nonnegative-prefix-series ()
  (loop for n from 0 to 12 do
    (let ((counts (make-array (1+ n) :initial-element 0)))
      (dotimes (mask (ash 1 n))
        (let ((balance 0) (valid t))
          (dotimes (i n)
            (incf balance (if (logbitp i mask) 1 -1))
            (when (minusp balance) (setf valid nil)))
          (when valid (incf (aref counts balance)))))
      (check (same (nonnegative-prefix-series n) (make-jet n counts)))))
  (check (= (jet-coefficient (nonnegative-prefix-series 16) 0) 1430))
  (check (= (jet-coefficient (nonnegative-prefix-series 16) 16) 1))
  (check (rejects (lambda () (nonnegative-prefix-series -1))))
  (format t "[PASS] NONNEGATIVE-PREFIX-SERIES 8191 literal symbol strings~%"))
(test-nonnegative-prefix-series)


(defun test-subset-coefficient-series ()
  (let ((checked 0))
    (loop for n from 0 to 3 do
      (dotimes (function-mask (ash 1 (ash 1 n)))
        (let* ((size (ash 1 n))
               (samples (make-array size))
               (expected (make-array (1+ n) :initial-element 0)))
          (dotimes (s size)
            (setf (aref samples s) (if (logbitp s function-mask) 1 0)))
          (dotimes (s size)
            (dotimes (t-mask size)
              (when (= (logand s t-mask) t-mask)
                (incf (aref expected (logcount s))
                      (* (if (evenp (logcount (logxor s t-mask))) 1 -1)
                         (aref samples t-mask))))))
          (let ((jet (subset-coefficient-series n samples)))
            (check (equalp expected (jet-coefficients jet)))
            (check (= (reduce #'+ expected) (aref samples (1- size)))))
          (incf checked))))
    (check (= checked 278)))
  (check (equalp #(0 2 -1) (jet-coefficients (subset-coefficient-series 2 #(0 1 1 1)))))
  (check (equalp #(1/2 1/2) (jet-coefficients (subset-coefficient-series 1 #(1/2 1)))))
  (check (rejects (lambda () (subset-coefficient-series 2 #(0 1)))))
  (format t "[PASS] SUBSET-COEFFICIENT-SERIES 278 literal signed-submask controls~%"))
(test-subset-coefficient-series)


(defun test-rational-gap-moment-jet ()
  (loop for bound from 1 to 24 do
    (let* ((grid (sort (remove-duplicates
                        (loop for d from 1 to bound append
                          (loop for a from 0 to d collect (/ a d)))) #'<))
           (gaps (loop for (a b) on grid while b collect (- b a)))
           (actual (rational-gap-moment-jet bound 4)))
      (loop for k from 0 to 4 do
        (check (= (jet-coefficient actual k)
                  (loop for gap in gaps sum (expt gap k)))))
      (check (= 1 (jet-coefficient actual 1)))))
  (let ((jet (rational-gap-moment-jet 100 2)))
    (check (= 3044 (jet-coefficient jet 0)))
    (check (= 1 (jet-coefficient jet 1))))
  (check (rejects (lambda () (rational-gap-moment-jet 0 1))))
  (check (rejects (lambda () (rational-gap-moment-jet 2 9))))
  (format t "[PASS] RATIONAL-GAP-MOMENTS 120 literal moment controls~%"))
(test-rational-gap-moment-jet)


(defun test-multiset-inversion-parity ()
  (labels ((literal-sign (word)
             (if (evenp (loop for tail on word
                              sum (count-if (lambda (x) (< x (car tail))) (cdr tail))))
                 1 -1))
           (literal-words (counts prefix)
             (if (every #'zerop counts)
                 (literal-sign prefix)
                 (loop for j below (length counts) when (plusp (aref counts j))
                       sum (let ((next (copy-seq counts)))
                             (decf (aref next j))
                             (literal-words next (cons j prefix)))))))
    (loop for a from 0 to 4 do
      (loop for b from 0 to 4 do
        (loop for c from 0 to 4 when (<= (+ a b c) 9) do
          ;; Prefix is accumulated backwards; reversing changes parity
          ;; by maximum inversions. The exact sign is restored here.
          (let* ((counts (vector a b c))
                 (degree (+ (* a b) (* a c) (* b c)))
                 (expected (* (if (evenp degree) 1 -1)
                              (literal-words counts nil))))
            (check (= expected (multiset-inversion-parity counts))))))))
  (check (= 34650 (multiset-inversion-parity '(8 8 8))))
  (check (= 0 (multiset-inversion-parity '(3 3))))
  (check (= 1 (multiset-inversion-parity #())))
  (check (rejects (lambda () (multiset-inversion-parity #(-1)))))
  (format t "[PASS] MULTISET-INVERSION-PARITY 115 literal signed populations~%"))
(test-multiset-inversion-parity)


(defun test-primitive-binary-necklace-jet ()
  (loop for n from 1 to 10 do
    (let ((counts (make-array (1+ n) :initial-element 0)))
      (dotimes (mask (ash 1 n))
        ;; Literal period test compares every pair of cyclic positions.
        (unless (loop for d from 1 below n
                      thereis (loop for i below n
                                    always (eql (logbitp i mask)
                                                (logbitp (mod (+ i d) n) mask))))
          (incf (aref counts (logcount mask)))))
      (let ((jet (primitive-binary-necklace-jet n)))
        (dotimes (k (1+ n))
          (check (= (jet-coefficient jet k) (/ (aref counts k) n)))))))
  (let ((jet (primitive-binary-necklace-jet 60)))
    (check (= (jet-coefficient jet 30) 1971076356825975))
    (check (= (reduce #'+ (jet-coefficients jet)) 19215358392200893)))
  (check (rejects (lambda () (primitive-binary-necklace-jet 0))))
  (check (rejects (lambda () (primitive-binary-necklace-jet 61))))
  (format t "[PASS] PRIMITIVE-BINARY-NECKLACES 2046 literal words and exact length-60 control~%"))
(test-primitive-binary-necklace-jet)


(defun test-bounded-sum-moment-jet ()
  (labels ((literal-sums (caps)
             (if (endp caps) (list 0)
                 (loop for d from 0 to (car caps) append
                       (mapcar (lambda (tail) (+ d tail))
                               (literal-sums (cdr caps))))))
           (cap-vectors (n)
             (if (zerop n) (list nil)
                 (loop for d from 0 to 3 append
                       (mapcar (lambda (tail) (cons d tail))
                               (cap-vectors (1- n)))))))
    (loop for n from 0 to 5 do
      (dolist (caps (cap-vectors n))
        (let* ((literal (literal-sums caps))
               (jet (bounded-sum-moment-jet caps)))
          (dotimes (k 3)
            (check (= (jet-coefficient jet k)
                      (loop for sum in literal sum (if (zerop k) 1 (expt sum k))))))))))
  (let* ((jet (bounded-sum-moment-jet (make-list 12 :initial-element 8)))
         (mass (jet-coefficient jet 0)))
    (check (= mass 282429536481))
    (check (= (jet-coefficient jet 1) (* 48 mass)))
    (check (= (jet-coefficient jet 2) (* (+ (* 48 48) 80) mass))))
  (check (rejects (lambda () (bounded-sum-moment-jet #(9)))))
  (format t "[PASS] BOUNDED-SUM-MOMENTS 1365 literal populations~%"))
(test-bounded-sum-moment-jet)

(defun test-fixed-point-pgf-jet ()
  (labels ((perms (xs)
             (if (endp xs) (list nil)
                 (loop for x in xs append
                       (mapcar (lambda (tail) (cons x tail))
                               (perms (remove x xs))))))
           (subsets (xs)
             (if (endp xs) (list nil)
                 (let ((rest (subsets (cdr xs))))
                   (append rest (mapcar (lambda (s) (cons (car xs) s)) rest))))))
    (loop for n from 0 to 8 do
      (let* ((population (perms (loop for i below n collect i)))
             (counts (make-array (1+ n) :initial-element 0))
             (jet (fixed-point-pgf-jet n)))
        (dolist (p population)
          (let ((fixed (loop for x in p for i from 0 when (= x i) collect i)))
            (dolist (s (subsets fixed)) (incf (aref counts (length s))))))
        (loop for r from 0 to n do
          (check (= (jet-coefficient jet r) (/ (aref counts r) (length population))))))))
  (check (= 1/2432902008176640000 (jet-coefficient (fixed-point-pgf-jet 20) 20)))
  (check (rejects (lambda () (fixed-point-pgf-jet 65))))
  (format t "[PASS] FIXED-POINT-PGF 46234 literal permutations and fixed-subset counts~%"))
(test-fixed-point-pgf-jet)

(defun test-dyck-peak-moment-jet ()
  ;; Enumerate prefixes by literal symbol choices; evaluate peaks only at leaves.
  (labels ((visit (size up down previous peaks counts)
             (if (and (= up size) (= down size))
                 (incf (aref counts peaks))
                 (progn
                   (when (< up size)
                     (visit size (1+ up) down :up peaks counts))
                   (when (< down up)
                     (visit size up (1+ down) :down
                            (+ peaks (if (eq previous :up) 1 0)) counts))))))
    (let ((total 0))
      (loop for n from 0 to 8 do
        (let* ((counts (make-array (1+ n) :initial-element 0))
               (jet (dyck-peak-moment-jet n)))
          (visit n 0 0 nil 0 counts)
          (let ((mass (reduce #'+ counts)))
            (incf total mass)
            (dotimes (r 3)
              (check (= (jet-coefficient jet r)
                        (/ (loop for k from 0 to n
                                 sum (* (aref counts k) (if (zerop r) 1 (expt k r))))
                           mass)))))))
      (check (= total 2056))))
  (check (= 21/2 (jet-coefficient (dyck-peak-moment-jet 20) 1)))
  (check (= (+ 441/4 399/156) (jet-coefficient (dyck-peak-moment-jet 20) 2)))
  (check (rejects (lambda () (dyck-peak-moment-jet 65))))
  (format t "[PASS] DYCK-PEAK-MOMENTS 2056 literal balanced words~%"))
(test-dyck-peak-moment-jet)


(defun test-complete-tree-degree-pgf-jet ()
  ;; Literal edge subsets and vertex relabelling, independent of Prufer words.
  (labels ((choose-edges (es k)
             (cond ((zerop k) (list nil))
                   ((< (length es) k) nil)
                   (t (append (mapcar (lambda (rest) (cons (car es) rest))
                                      (choose-edges (cdr es) (1- k)))
                              (choose-edges (cdr es) k)))))
           (tree-p (n es)
             (let ((labels (coerce (loop for i below n collect i) 'vector)))
               (dolist (edge es t)
                 (let ((a (aref labels (car edge))) (b (aref labels (cdr edge))))
                   (when (= a b) (return-from tree-p nil))
                   (dotimes (i n)
                     (when (= (aref labels i) b) (setf (aref labels i) a)))))))
           (literal-binomial (n k)
             (if (or (< k 0) (> k n)) 0
                 (if (or (zerop k) (= n k)) 1
                     (+ (literal-binomial (1- n) k)
                        (literal-binomial (1- n) (1- k)))))))
    (let ((populations 0) (cells 0))
      (loop for n from 2 to 6 do
        (let* ((edges (loop for u below n append
                            (loop for v from (1+ u) below n collect (cons u v))))
               (trees (remove-if-not (lambda (es) (tree-p n es))
                                     (choose-edges edges (1- n))))
               (mass (length trees)))
          (incf populations mass)
          (loop for k from 0 to n do
            (let ((jet (complete-tree-degree-pgf-jet n k))
                  (degrees (mapcar (lambda (es)
                                     (loop for (u . v) in es
                                           sum (+ (if (< u k) 1 0) (if (< v k) 1 0))))
                                   trees)))
              (loop for r from 0 to (- (* 2 n) 2) do
                (incf cells)
                (check (= (jet-coefficient jet r)
                          (/ (loop for d in degrees sum (literal-binomial d r)) mass))))))))
      (check (= populations 1441)) (check (= cells 195))))
  (check (= 63/32 (jet-coefficient (complete-tree-degree-pgf-jet 64 1) 1)))
  (check (= 126 (jet-coefficient (complete-tree-degree-pgf-jet 64 64) 1)))
  (check (= 1 (jet-coefficient (complete-tree-degree-pgf-jet 64 64) 126)))
  (check (rejects (lambda () (complete-tree-degree-pgf-jet 1 1))))
  (check (rejects (lambda () (complete-tree-degree-pgf-jet 3 4))))
  (format t "[PASS] COMPLETE-TREE-DEGREE-PGF 1441 literal trees and 195 coefficient cells~%"))
(test-complete-tree-degree-pgf-jet)


(defun test-binomial-shell-projection-jet ()
  ;; Independent literal subset masks, not binomial overlap coefficients.
  (let ((checks 0))
    (loop for n from 0 to 8 do
      (let ((mass (ash 1 n)))
        (dolist (samples (list (loop for x from 0 to n collect 3)
                               (loop for x from 0 to n collect (- n (* 2 x)))
                               (loop for x from 0 to n collect (/ (* (if (evenp x) 1 -1)
                                                                  (1+ x)) 3))))
          (let ((jet (binomial-shell-projection-jet samples))
                (energy 0))
            (loop for k from 0 to n do
              (let* ((fixed (1- (ash 1 k)))
                     (literal (/ (loop for mask below mass
                                       sum (* (nth (logcount mask) samples)
                                              (if (evenp (logcount (logand fixed mask))) 1 -1)))
                                 mass))
                     (coefficient (jet-coefficient jet k)))
                (incf checks)
                (check (= coefficient literal))
                (incf energy (* coefficient coefficient
                                (loop for mask below mass count (= (logcount mask) k))))))
            (loop for x from 0 to n do
              (let ((fixed (1- (ash 1 x))))
                (check (= (nth x samples)
                          (loop for k from 0 to n
                                sum (* (jet-coefficient jet k)
                                       (loop for mask below mass
                                             when (= (logcount mask) k)
                                             sum (if (evenp (logcount (logand fixed mask))) 1 -1))))))))
            (check (= energy (/ (loop for mask below mass
                                      sum (expt (nth (logcount mask) samples) 2))
                                mass)))))))
    (check (= checks 135)))
  (let ((jet (binomial-shell-projection-jet (loop for x from 0 to 64 collect (- 64 (* 2 x))))))
    (loop for k from 0 to 64 do (check (= (jet-coefficient jet k) (if (= k 1) 1 0)))))
  (check (rejects (lambda () (binomial-shell-projection-jet nil))))
  (check (rejects (lambda () (binomial-shell-projection-jet '(1.0)))))
  (format t "[PASS] BINOMIAL-SHELL-PROJECTION 135 exact literal coefficients, reconstruction and Parseval~%"))
(test-binomial-shell-projection-jet)


(defun area-study-subsets (xs k)
  (cond ((zerop k) (list nil))
        ((null xs) nil)
        (t (append (mapcar (lambda (s) (cons (first xs) s))
                           (area-study-subsets (rest xs) (1- k)))
                   (area-study-subsets (rest xs) k)))))
(defun area-study-permutations (xs)
  (if (null xs) (list nil)
      (loop for x in xs append
            (mapcar (lambda (s) (cons x s))
                    (area-study-permutations (remove x xs :count 1))))))
(defun area-study-literal-paths (a b)
  (destructuring-bind (x y) a
    (destructuring-bind (u v) b
      (cond ((or (> x u) (> y v)) nil)
            ((equal a b) (list (cons 0 (list a))))
            (t (append (mapcar (lambda (q) (cons (+ y (car q)) (cons a (cdr q))))
                               (area-study-literal-paths (list (1+ x) y) b))
                       (mapcar (lambda (q) (cons (car q) (cons a (cdr q))))
                               (area-study-literal-paths (list x (1+ y)) b))))))))
(defun area-study-literal-polynomial (starts ends order)
  (let ((out (make-array (1+ order) :initial-element 0)))
    (labels ((visit (a b vertices weight sign)
               (if (null a)
                   (when (<= weight order) (incf (aref out weight) sign))
                   (dolist (p (area-study-literal-paths (first a) (first b)))
                     (unless (intersection vertices (cdr p) :test #'equal)
                       (visit (rest a) (rest b) (append vertices (cdr p))
                              (+ weight (car p)) sign))))))
      (dolist (p (area-study-permutations (loop for i below (length ends) collect i)))
        (let ((inversions (loop for tail on p sum
                               (count-if (lambda (v) (< v (first tail))) (rest tail)))))
          (visit starts (mapcar (lambda (i) (nth i ends)) p) nil 0
                 (if (evenp inversions) 1 -1)))))
    out))
(defun test-monotone-area-determinant-jet ()
  (let ((controls 0) (negative 0)
        (points (loop for x from 0 to 2 append (loop for y from 0 to 2 collect (list x y)))))
    (loop for width from 1 to 3 do
      (loop for k in '(2 3) do
        (dolist (a (area-study-subsets '(0 1 2 3) k))
          (dolist (b (area-study-subsets '(0 1 2 3) k))
            (let* ((starts (mapcar (lambda (y) (list 0 y)) a))
                   (ends (mapcar (lambda (y) (list width y)) b))
                   (expected (area-study-literal-polynomial starts ends 30))
                   (actual (jet-coefficients (monotone-area-determinant-jet starts ends 30))))
              (incf controls)
              (check (equalp expected actual))
              (check (every (lambda (x) (>= x 0)) actual)))))))
    (check (= controls 156))
    (dolist (a (area-study-subsets points 2))
      (dolist (b (area-study-subsets points 2))
        (unless (intersection a b :test #'equal)
          (let ((expected (area-study-literal-polynomial a b 30))
                (actual (jet-coefficients (monotone-area-determinant-jet a b 30))))
            (incf controls)
            (when (some #'minusp actual) (incf negative))
            (check (equalp expected actual))))))
    (check (= controls 912))
    (check (= negative 46)))
  (let ((mixed (monotone-area-determinant-jet '((0 0) (0 1)) '((1 1) (2 2)) 4)))
    (check (equalp (jet-coefficients mixed) #(0 -1 0 0 1))))
  (let ((ordered (monotone-area-determinant-jet '((0 0) (0 1)) '((3 1) (3 3)) 11)))
    (check (equalp (jet-coefficients ordered) #(0 0 0 0 1 2 3 4 4 3 2 1))))
  (check (equalp (jet-coefficients (monotone-area-determinant-jet nil nil 0)) #(1)))
  (check (rejects (lambda () (monotone-area-determinant-jet '((0 0) (0 0)) '((1 1) (1 2)) 5))))
  (check (rejects (lambda () (monotone-area-determinant-jet '((0 0)) '((9 1)) 5))))
  (format t "[PASS] MONOTONE-AREA-DETERMINANT 28272 literal coefficients and signed cancellation controls~%"))
(test-monotone-area-determinant-jet)


(defun test-rectangular-area-jet ()
  ;; Independent literal semistandard tableaux (weak rows, strict columns)
  ;; and the general signed lattice determinant on a smaller bounded domain.
  (let ((controls 0) (population 0) (cells 0))
    (loop for w from 0 to 4 do
      (loop for h from 0 to 3 do
        (loop for k from 0 to 4 do
          (let* ((shift (/ (* (+ w h) k (1- k)) 2))
                 (order (+ shift (* w h k)))
                 (table (make-array (* h k) :initial-element 0))
                 (expected (make-array (1+ order) :initial-element 0))
                 (actual (rectangular-area-jet w h k order)))
            (labels ((visit (i area)
                       (if (= i (* h k))
                           (progn (incf population)
                                  (incf (aref expected (+ area (/ (* w k (1- k)) 2)))))
                           (let ((lower (max (if (zerop (mod i h)) 0 (aref table (1- i)))
                                             (if (< i h) 0 (1+ (aref table (- i h)))))))
                             (loop for value from lower to w do
                               (setf (aref table i) value)
                               (visit (1+ i) (+ area value)))))))
              (visit 0 0))
            (incf controls)
            (incf cells (1+ order))
            (check (equalp expected (jet-coefficients actual)))
            (check (every (lambda (x) (>= x 0)) expected))
            (when (<= k 3)
              (check (same actual
                      (monotone-area-determinant-jet
                       (loop for i below k collect (list 0 i))
                       (loop for i below k collect (list w (+ h i))) order))))
            (check (equalp (subseq expected 0 (1+ (min order 4)))
                           (jet-coefficients (rectangular-area-jet w h k (min order 4)))))))))
    (check (= controls 100)) (check (= population 823)) (check (= cells 1400)))
  (check (equalp (jet-coefficients (rectangular-area-jet 2 2 2 12))
                 #(0 0 0 0 1 1 2 1 1 0 0 0 0)))
  (check (= 1 (jet-coefficient (rectangular-area-jet 12 10 4 256) 132)))
  (check (= 1 (jet-coefficient (rectangular-area-jet 12 10 4 256) 133)))
  (check (rejects (lambda () (rectangular-area-jet -1 2 3 4))))
  (check (rejects (lambda () (rectangular-area-jet 1 2 65 4))))
  (check (rejects (lambda () (rectangular-area-jet 1 2 3 257))))
  (format t "[PASS] RECTANGULAR-AREA 100 literal tableau shapes, 823 tableaux, 1400 coefficients~%"))
(test-rectangular-area-jet)


(defun test-tableau-centered-mgf-jet ()
  ;; Literal row-major tableau enumeration, not hook-content factors.
  (labels ((shapes (rows width)
             (if (zerop rows) (list nil)
                 (cons nil (loop for w from 1 to width append
                                 (mapcar (lambda (tail) (cons w tail))
                                         (shapes (1- rows) w)))))))
    (let ((controls 0) (mass-total 0) (cells 0) (empty 0))
      (dolist (shape (shapes 4 4))
        (loop for alphabet from 0 to 5 do
          (let* ((positions (coerce (loop for width in shape for i from 0 append
                                          (loop for j below width collect (cons i j))) 'vector))
                 (size (length positions))
                 (data (make-array size :initial-element 0))
                 (moments (make-array 9 :initial-element 0))
                 (mass 0))
            (labels ((visit (index value)
                       (if (= index size)
                           (let ((centered (- value (/ (* size (1- alphabet)) 2))))
                             (incf mass)
                             (loop for p from 0 to 8 do (incf (aref moments p) (expt centered p))))
                           (let* ((pos (aref positions index))
                                  (i (car pos)) (j (cdr pos))
                                  (lower (max (if (zerop j) 0 (aref data (1- index)))
                                              (if (zerop i) 0
                                                  (1+ (aref data (- index (nth (1- i) shape))))))))
                             (loop for label from lower below alphabet do
                               (setf (aref data index) label)
                               (visit (1+ index) (+ value label)))))))
              (visit 0 0))
            (incf controls)
            (incf mass-total mass)
            (if (zerop mass)
                (progn (incf empty)
                       (check (rejects (lambda () (tableau-centered-mgf-jet shape alphabet 8)))))
                (let ((jet (tableau-centered-mgf-jet shape alphabet 8))
                      (factorial 1))
                  (loop for p from 0 to 8 do
                    (when (plusp p) (setf factorial (* factorial p)))
                    (incf cells)
                    (check (= (jet-coefficient jet p) (/ (aref moments p) mass factorial)))))))))
      (check (= controls 420)) (check (= mass-total 27197))
      (check (= empty 224)) (check (= cells 1764))))
  (let ((jet (tableau-centered-mgf-jet '(10 10 10 10) 13 8)))
    (check (= (jet-coefficient jet 2) 345))
    (loop for p in '(1 3 5 7) do (check (zerop (jet-coefficient jet p)))))
  (check (equalp (jet-coefficients (tableau-centered-mgf-jet nil 0 4)) #(1 0 0 0 0)))
  (check (rejects (lambda () (tableau-centered-mgf-jet '(1 2) 5 4))))
  (check (rejects (lambda () (tableau-centered-mgf-jet '(2) 5 17))))
  (format t "[PASS] TABLEAU-CENTERED-MGF 420 shapes, 27197 literal tableaux and 1764 coefficients~%"))
(test-tableau-centered-mgf-jet)


(defun test-multiset-descent-moment-jet ()
  (let ((cases 0) (words 0) (cells 0))
    (loop for a from 0 to 8 do
      (loop for b from 0 to (- 8 a) do
        (loop for c from 0 to (- 8 a b) do
          (loop for d from 0 to (- 8 a b c) do
            (let* ((counts (vector a b c d))
                   (mass 0) (first 0) (second 0))
              ;; Literal recursive words count every strict adjacent descent.
              (labels ((visit (remaining previous descents)
                         (if (every #'zerop remaining)
                             (progn (incf mass) (incf first descents)
                                    (incf second (* descents descents)))
                             (loop for j below (length remaining)
                                   when (plusp (aref remaining j)) do
                                     (let ((next (copy-seq remaining)))
                                       (decf (aref next j))
                                       (visit next j (+ descents (if (> previous j) 1 0))))))))
                (visit counts -1 0))
              (let ((jet (multiset-descent-moment-jet counts)))
                (check (= 1 (jet-coefficient jet 0)))
                (check (= (/ first mass) (jet-coefficient jet 1)))
                (check (= (/ second (* 2 mass)) (jet-coefficient jet 2))))
              (incf cases) (incf words mass) (incf cells 3))))))
    (check (= cases 495)) (check (= words 87381)) (check (= cells 1485)))
  (let ((jet (multiset-descent-moment-jet '(8 8 8 8))))
    (check (equalp (jet-coefficients jet) #(1 12 2272/31)))
    (check (= (- (* 2 (jet-coefficient jet 2)) (expt (jet-coefficient jet 1) 2)) 80/31)))
  (check (equalp (jet-coefficients (multiset-descent-moment-jet #())) #(1 0 0)))
  (check (rejects (lambda () (multiset-descent-moment-jet #(-1)))))
  (check (rejects (lambda () (multiset-descent-moment-jet '(65 64)))))
  (format t "[PASS] MULTISET-DESCENT-MOMENTS 495 populations, 87381 literal words, 1485 coefficients~%"))
(test-multiset-descent-moment-jet)

(defun test-multiset-descent-inversion-projection-jet ()
  (let ((cases 0) (words 0) (cells 0))
    (loop for a from 0 to 8 do
      (loop for b from 0 to (- 8 a) do
        (loop for c from 0 to (- 8 a b) do
          (loop for d from 0 to (- 8 a b c) do
            (let ((counts (vector a b c d)) (stats nil))
              (labels ((visit (remaining prefix)
                         (if (every #'zerop remaining)
                             (let* ((w (reverse prefix))
                                    (ds (loop for (x y) on w while y count (> x y)))
                                    (is (loop for tail on w sum
                                              (count-if (lambda (y) (> (car tail) y)) (cdr tail)))))
                               (push (list ds is) stats))
                             (loop for j below (length remaining)
                                   when (plusp (aref remaining j)) do
                                     (let ((next (copy-seq remaining)))
                                       (decf (aref next j))
                                       (visit next (cons j prefix)))))))
                (visit counts nil))
              (dolist (weights '((1 0) (0 1) (1 1) (1 -1) (2/3 -5/7)))
                (destructuring-bind (u v) weights
                  (let* ((values (mapcar (lambda (s) (+ (* u (first s)) (* v (second s)))) stats))
                         (mass (length values))
                         (mean (/ (reduce #'+ values) mass))
                         (var (/ (reduce #'+ values :key (lambda (x) (expt (- x mean) 2))) mass))
                         (jet (multiset-descent-inversion-projection-jet counts u v)))
                    (check (equalp (jet-coefficients jet) (vector 1 0 (/ var 2))))
                    (incf cells 3))))
              (incf cases) (incf words (length stats)))))))
    (check (= cases 495)) (check (= words 87381)) (check (= cells 7425)))
  (check (equalp (jet-coefficients (multiset-descent-inversion-projection-jet #(1 1) 1 -1)) #(1 0 0)))
  (check (equalp (jet-coefficients (multiset-descent-inversion-projection-jet #() 1 1)) #(1 0 0)))
  (check (rejects (lambda () (multiset-descent-inversion-projection-jet #(-1) 1 1))))
  (check (rejects (lambda () (multiset-descent-inversion-projection-jet #(1 1) 1.0 1))))
  (format t "[PASS] JOINT-DESCENT-INVERSION-PROJECTION 495 populations, 87381 literal words, 7425 coefficients~%"))
(test-multiset-descent-inversion-projection-jet)

(defun test-graph-determinant-reciprocal-jet ()
  (labels ((perms (items)
             (if (null items) (list nil)
                 (loop for x in items append
                   (mapcar (lambda (rest) (cons x rest))
                           (perms (remove x items :count 1))))))
           (literal-determinant (a)
             (let* ((n (length a)) (d (make-array (1+ n) :initial-element 0)))
               (dolist (p (perms (loop for i below n collect i)))
                 (let ((poly (vector (if (evenp (loop for tail on p sum
                                               (count-if (lambda (x) (> (car tail) x)) (cdr tail))))
                                         1 -1))))
                   (loop for i below n for j in p do
                     (let ((next (make-array (1+ (length poly)) :initial-element 0)))
                       (dotimes (k (length poly))
                         (when (= i j) (incf (aref next k) (aref poly k)))
                         (decf (aref next (1+ k)) (* (aref poly k) (aref (aref a i) j))))
                       (setf poly next)))
                   (dotimes (k (length poly)) (incf (aref d k) (aref poly k)))))
               d)))
    (let ((cases 0) (cells 0))
      (loop for n from 0 to 4 do
        (loop for mask below (ash 1 (/ (* n (1- n)) 2)) do
          (let ((a (make-array n)) (bit 0))
            (dotimes (i n) (setf (aref a i) (make-array n :initial-element 0)))
            (dotimes (i n)
              (loop for j from (1+ i) below n do
                (when (logbitp bit mask)
                  (setf (aref (aref a i) j) 1 (aref (aref a j) i) 1))
                (incf bit)))
            (let* ((d (literal-determinant a))
                   (actual (jet-coefficients (graph-determinant-reciprocal-jet a 12))))
              (dotimes (k 13)
                (check (= (if (zerop k) 1 0)
                          (loop for j from 0 to (min k n)
                                sum (* (aref d j) (aref actual (- k j))))))
                (incf cells)))
            (incf cases))))
      (check (= cases 76)) (check (= cells 988))))
  (let* ((star '((0 1 1 1 1) (1 0 0 0 0) (1 0 0 0 0) (1 0 0 0 0) (1 0 0 0 0)))
         (cycle '((0 1 0 1 0) (1 0 1 0 0) (0 1 0 1 0) (1 0 1 0 0) (0 0 0 0 0)))
         (a (jet-coefficients (graph-determinant-reciprocal-jet star 64)))
         (b (jet-coefficients (graph-determinant-reciprocal-jet cycle 64))))
    (check (equalp a b))
    (dotimes (k 65) (check (= (aref a k) (if (evenp k) (expt 4 (/ k 2)) 0)))))
  (check (rejects (lambda () (graph-determinant-reciprocal-jet '((1)) 2))))
  (check (rejects (lambda () (graph-determinant-reciprocal-jet '((0 1) (0 0)) 2))))
  (check (rejects (lambda () (graph-determinant-reciprocal-jet '((0 2) (2 0)) 2))))
  (check (rejects (lambda () (graph-determinant-reciprocal-jet '((0)) 65))))
  (format t "[PASS] GRAPH-RECIPROCAL-DETERMINANT 76 literal graph determinants, 988 coefficients, cospectral order64~%"))
(test-graph-determinant-reciprocal-jet)


(defun test-conditioned-singleton-pgf-jet ()
  (let ((words 0) (controls 0))
    (loop for m from 1 to 5 do
      (loop for n from 0 to 7 do
        (let ((hist (make-array (list (1+ m) (1+ m)) :initial-element 0)))
          (dotimes (word (expt m n))
            (let ((counts (make-array m :initial-element 0)) (code word))
              (dotimes (i n)
                (declare (ignore i))
                (incf (aref counts (mod code m)))
                (setf code (floor code m)))
              (incf (aref hist
                          (count-if #'plusp counts)
                          (count 1 counts)))
              (incf words)))
          (dotimes (k (1+ m))
            (let* ((expected (loop for s from 0 to k collect (aref hist k s)))
                   (mass (reduce #'+ expected))
                   (actual (conditioned-singleton-pgf-jet n k)))
              (if (zerop mass)
                  (check (null actual))
                  (check (equalp (jet-coefficients actual)
                                 (map 'vector (lambda (x) (/ x mass)) expected))))
              (incf controls))))))
    (check (= words 123044))
    (check (= controls 160)))
  (let ((hard (conditioned-singleton-pgf-jet 30 12)))
    (check (= (reduce #'+ (jet-coefficients hard)) 1))
    (check (= (jet-coefficient hard 0)
              (/ 638816877650992379231692800000
                 85252564449786382411735260288000))))
  (check (equalp (jet-coefficients (conditioned-singleton-pgf-jet 0 0)) #(1)))
  (check (null (conditioned-singleton-pgf-jet 1 2)))
  (check (rejects (lambda () (conditioned-singleton-pgf-jet 31 12))))
  (format t "[PASS] CONDITIONED-SINGLETON-PGF 123044 literal words, 160 conditional populations~%"))
(test-conditioned-singleton-pgf-jet)
