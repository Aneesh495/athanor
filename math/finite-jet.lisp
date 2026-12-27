;;;; Standalone exact truncated formal power series over Q.
;;;; No expression evaluator or linkage to Athanor's optimization runtime.

(defpackage #:athanor-finite-jet
  (:use #:cl)
  (:export #:make-jet #:jet-order #:jet-coefficients #:jet-coefficient
           #:jet-add #:jet-sub #:jet-mul #:jet-inv #:jet-div #:jet-power
           #:jet-derivative #:jet-integral #:jet-one #:jet-zero
           #:jet-compose #:jet-revert #:jet-reversion-certificate-p
           #:jet-from-polynomial #:jet-rational-function #:jet-pade
           #:jet-pade-certificate-p #:jet-partition-series
           #:jet-coefficient-shape-obstructions #:polynomial-endpoint-orders
           #:finite-majorization-jet #:finite-sample-continuations
           #:nonnegative-prefix-series #:subset-coefficient-series #:rational-gap-moment-jet #:multiset-inversion-parity #:primitive-binary-necklace-jet #:bounded-sum-moment-jet #:fixed-point-pgf-jet #:dyck-peak-moment-jet #:complete-tree-degree-pgf-jet #:binomial-shell-projection-jet #:monotone-area-determinant-jet #:rectangular-area-jet #:tableau-centered-mgf-jet #:multiset-descent-moment-jet #:multiset-descent-inversion-projection-jet #:graph-determinant-reciprocal-jet #:conditioned-singleton-pgf-jet #:durfee-centered-area-mgf-jet #:equal-neighbor-factorial-moment-jet))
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

(defun jet-compose (outer inner)
  "Composition of finite known jets is unambiguous only for zero inner constant."
  (let ((n (same-order outer inner)))
    (unless (zerop (jet-coefficient inner 0))
      (error "Finite composition requires inner constant zero"))
    (let ((result (jet-zero n)))
      (loop for i from n downto 0
            do (setf result
                     (jet-add (jet-mul result inner)
                              (make-jet n (list (jet-coefficient outer i))))))
      result)))

(defun jet-variable (n)
  (if (zerop n) (jet-zero n) (make-jet n #(0 1))))

(defun jet-reversion-certificate-p (forward inverse)
  "Check both inverse identities without invoking the inverse builder."
  (and (finite-jet-p forward) (finite-jet-p inverse)
       (= (jet-order forward) (jet-order inverse))
       (let ((n (jet-order forward)))
         (and (plusp n)
         (zerop (jet-coefficient forward 0))
         (zerop (jet-coefficient inverse 0))
         (not (zerop (jet-coefficient forward 1)))
         (equalp (jet-coefficients (jet-compose forward inverse))
                 (jet-coefficients (jet-variable n)))
         (equalp (jet-coefficients (jet-compose inverse forward))
                 (jet-coefficients (jet-variable n)))))))

(defun jet-revert (a)
  "Construct the compositional inverse for known positive order up to 32.
   At degree k, only the linear outer term depends on the unknown coefficient."
  (let ((n (jet-order a)))
    (unless (and (<= 1 n 32) (zerop (jet-coefficient a 0))
                 (not (zerop (jet-coefficient a 1))))
      (error "Reversion requires order 1..32, zero constant and nonzero linear term"))
    (let ((out (make-array (1+ n) :initial-element 0))
          (slope (jet-coefficient a 1)))
      (setf (aref out 1) (/ slope))
      (loop for k from 2 to n
            do (let* ((short-a (make-jet k (subseq (finite-jet-coeffs a) 0 (1+ k))))
                      (partial (make-jet k (subseq out 0 (1+ k))))
                      (residual (jet-coefficient (jet-compose short-a partial) k)))
                 (setf (aref out k) (/ (- residual) slope))))
      (let ((result (make-jet n out)))
        (unless (jet-reversion-certificate-p a result)
          (error "Internal finite reversion identity failed"))
        result))))

(defun jet-from-polynomial (order coefficients center)
  "Taylor jet at an exact rational center of a fully specified finite polynomial.
   Unlike translation of a truncated unknown series, all input coefficients are known."
  (check-order order)
  (unless (and (rationalp center) (typep coefficients 'sequence)
               (<= (length coefficients) (+ 1 +max-order+))
               (every #'rationalp coefficients))
    (error "Expected a finite rational polynomial and rational center"))
  (let ((linear (if (zerop order)
                    (make-jet order (list center))
                    (make-jet order (list center 1))))
        (result (jet-zero order)))
    (loop for i downfrom (1- (length coefficients)) to 0
          do (setf result
                   (jet-add (jet-mul result linear)
                            (make-jet order (list (elt coefficients i))))))
    result))

(defun jet-rational-function (order numerator denominator center)
  "Taylor jet of a finite rational function away from a pole."
  (jet-div (jet-from-polynomial order numerator center)
           (jet-from-polynomial order denominator center)))

(defun pade-system-solution (matrix rhs size)
  "Exact Gauss-Jordan with explicit singular rejection for a square finite system."
  (let ((m (make-array (list size (1+ size)) :initial-element 0)))
    (dotimes (i size)
      (dotimes (j size) (setf (aref m i j) (aref matrix i j)))
      (setf (aref m i size) (aref rhs i)))
    (dotimes (i size)
      (let ((pivot (loop for row from i below size
                         unless (zerop (aref m row i)) return row)))
        (unless pivot (error "Padé denominator system is singular or nonunique"))
        (unless (= pivot i)
          (dotimes (j (1+ size))
            (rotatef (aref m pivot j) (aref m i j))))
        (let ((divisor (aref m i i)))
          (loop for j from i to size do (setf (aref m i j) (/ (aref m i j) divisor))))
        (dotimes (row size)
          (unless (= row i)
            (let ((factor (aref m row i)))
              (loop for j from i to size
                    do (decf (aref m row j) (* factor (aref m i j)))))))))
    (map 'vector (lambda (i) (aref m i size)) (loop for i below size collect i))))

(defun known-coefficient (jet index)
  (if (minusp index) 0 (jet-coefficient jet index)))

(defun jet-pade-certificate-p (jet numerator denominator n m)
  "Check finite residual q*f-p through n+m, with q(0)=1.
   Does not prove equality beyond the available jet or invoke the solver."
  (and (finite-jet-p jet) (integerp n) (integerp m) (<= 0 n) (<= 0 m)
       (<= (+ n m) (jet-order jet))
       (typep numerator 'sequence) (typep denominator 'sequence)
       (<= (length numerator) (1+ n))
       (<= 1 (length denominator) (1+ m))
       (every #'rationalp numerator) (every #'rationalp denominator)
       (= (elt denominator 0) 1)
       (loop for k from 0 to (+ n m)
             always (= (if (< k (length numerator)) (elt numerator k) 0)
                       (loop for j from 0 below (length denominator)
                             sum (* (elt denominator j)
                                    (known-coefficient jet (- k j))))))))

(defun jet-pade (jet n m)
  "Unique normalized [n/m] finite Padé approximation if the system is nonsingular.
   Return numerator and denominator coefficient vectors as two values."
  (unless (and (integerp n) (integerp m) (<= 0 n) (<= 0 m 32)
               (<= (+ n m) (jet-order jet)))
    (error "Padé degree exceeds finite known order or denominator cap"))
  (let ((matrix (make-array (list m m) :initial-element 0))
        (rhs (make-array m :initial-element 0))
        (numerator (make-array (1+ n) :initial-element 0))
        (denominator (make-array (1+ m) :initial-element 0)))
    (dotimes (i m)
      (let ((k (+ n i 1)))
        (setf (aref rhs i) (- (jet-coefficient jet k)))
        (dotimes (j m)
          (setf (aref matrix i j) (known-coefficient jet (- k j 1))))))
    (setf (aref denominator 0) 1)
    (replace denominator (pade-system-solution matrix rhs m) :start1 1)
    (dotimes (k (1+ n))
      (setf (aref numerator k)
            (loop for j from 0 to m
                  sum (* (aref denominator j) (known-coefficient jet (- k j))))))
    (unless (jet-pade-certificate-p jet numerator denominator n m)
      (error "Internal finite Padé residual failed"))
    (values numerator denominator)))

(defun jet-partition-series (order kind)
  "Finite generating series for positive distinct or odd partitions.
   Distinct factors are (1+x^k); odd factors are inverse (1-x^k).
   Equality is a coefficient statement through ORDER, not beyond truncation."
  (check-order order)
  (unless (member kind '(:distinct :odd)) (error "Unknown partition family"))
  (let ((out (jet-one order)))
    (loop for k from 1 to order
          when (or (eq kind :distinct) (oddp k)) do
      (let ((factor (make-array (1+ k) :initial-element 0)))
        (setf (aref factor 0) 1
              (aref factor k) (if (eq kind :distinct) 1 -1))
        (let ((term (make-jet order factor)))
          (setf out (jet-mul out (if (eq kind :distinct) term (jet-inv term)))))))
    out))

(defun jet-coefficient-shape-obstructions (jet)
  "Return three finite prefix obstruction lists: negative local minors
   (index, exact determinant), internal zero indices bracketed by known
   positive coefficients, and upward steps after a known downward step.
   Empty lists mean no obstruction in the known prefix, never a statement
   about unobserved higher coefficients. Negative coefficients are outside
   this nonnegative shape domain."
  (unless (and (finite-jet-p jet)
               (every (lambda (c) (>= c 0)) (finite-jet-coeffs jet)))
    (error "Expected a nonnegative finite jet"))
  (let* ((cs (finite-jet-coeffs jet))
         (first (position-if #'plusp cs))
         (last (position-if #'plusp cs :from-end t))
         (minors nil) (gaps nil) (rises nil) (fell nil))
    (loop for i from 1 below (jet-order jet)
          for a = (aref cs (1- i))
          for b = (aref cs i)
          for c = (aref cs (1+ i))
          for det = (- (* b b) (* a c))
          when (minusp det) do (push (list i det) minors))
    (when first
      (loop for i from first below last
            when (zerop (aref cs i)) do (push i gaps)))
    (loop for i from 1 to (jet-order jet)
          for previous = (aref cs (1- i))
          for current = (aref cs i) do
      (cond ((< current previous) (setf fell t))
            ((and fell (> current previous)) (push i rises))))
    (values (nreverse minors) (nreverse gaps) (nreverse rises))))

(defun polynomial-endpoint-orders (coefficients a b)
  "For a fully specified nonzero rational polynomial, return exact
   multiplicities at endpoints A,B and the first nonzero translated
   coefficient at each. Endpoint roots are excluded from open-interval
   counts. No extrapolation from a truncated unknown jet is permitted."
  (unless (and (typep coefficients 'sequence)
               (<= 1 (length coefficients) (1+ +max-order+))
               (every #'rationalp coefficients) (some (complement #'zerop) coefficients)
               (rationalp a) (rationalp b) (< a b))
    (error "Expected a nonzero fully specified rational polynomial and increasing interval"))
  (let* ((order (1- (length coefficients)))
         (left (jet-coefficients (jet-from-polynomial order coefficients a)))
         (right (jet-coefficients (jet-from-polynomial order coefficients b)))
         (i (position-if-not #'zerop left))
         (j (position-if-not #'zerop right)))
    (values i j (aref left i) (aref right j))))


(defun finite-majorization-jet (a b)
  "For equal-mass bounded nonnegative integer samples, divide the exact
   difference of their histogram polynomials by (1-z)^2. The quotient
   coefficients are hinge differences at consecutive integer thresholds;
   mixed signs are a witness of incomparability. The full finite support
   is known here, not inferred from a truncated observation."
  (unless (and (typep a 'sequence) (typep b 'sequence)
               (<= 1 (length a) 32) (= (length a) (length b))
               (every (lambda (x) (and (integerp x) (<= 0 x 64))) a)
               (every (lambda (x) (and (integerp x) (<= 0 x 64))) b)
               (= (reduce #'+ a) (reduce #'+ b)))
    (error "Expected bounded equal-mass integer vectors"))
  (let* ((maximum (max (reduce #'max a) (reduce #'max b)))
         (order (max 2 (1+ maximum)))
         (histogram (make-array (1+ order) :initial-element 0)))
    (map nil (lambda (x) (incf (aref histogram x))) a)
    (map nil (lambda (x) (decf (aref histogram x))) b)
    (let ((q (jet-div (make-jet order histogram)
                      (make-jet order #(1 -2 1)))))
      ;; Equal count and equal first moment force the tail to vanish.
      (unless (and (zerop (jet-coefficient q (1- order)))
                   (zerop (jet-coefficient q order))
                   (equalp (jet-coefficients
                             (jet-mul q (make-jet order #(1 -2 1))))
                           histogram))
        (error "Finite histogram quotient did not close"))
      q)))


(defun finite-sample-continuations (samples next-value)
  "Return two exact finite polynomials in ascending monomial coefficients:
   the degree < N interpolant and one matching NEXT-VALUE at N.
   Both agree at 0..N-1. An unseen point is not implied by the prefix."
  (unless (and (typep samples 'sequence) (<= 1 (length samples) 32)
               (every #'rationalp samples) (rationalp next-value))
    (error "Expected bounded rational samples and next value"))
  (let* ((n (length samples))
         (base (jet-zero n))
         (vanishing (jet-one n)))
    (dotimes (i n)
      (let ((basis (jet-one n)) (denominator 1))
        (dotimes (j n)
          (unless (= i j)
            (setf basis (jet-mul basis (make-jet n (list (- j) 1))))
            (setf denominator (* denominator (- i j)))))
        (setf base (jet-add base (jet-mul basis (make-jet n (list (/ (elt samples i) denominator)))))))
      (setf vanishing (jet-mul vanishing (make-jet n (list (- i) 1)))))
    (flet ((value (jet)
             (reduce (lambda (acc c) (+ (* acc n) c))
                     (reverse (jet-coefficients jet)) :initial-value 0)))
      (let* ((delta (/ (- next-value (value base)) (value vanishing)))
             (other (jet-add base (jet-mul vanishing (make-jet n (list delta))))))
        (values (jet-coefficients base) (jet-coefficients other))))))

(defun nonnegative-prefix-series (length)
  "Generating polynomial in final prefix sum for finite +/-1 symbol
   strings whose every prefix is nonnegative. No physical paths."
  (check-order length)
  (let ((current (make-array (1+ length) :initial-element 0)))
    (setf (aref current 0) 1)
    (dotimes (i length)
      (let ((next (make-array (1+ length) :initial-element 0)))
        (loop for k from 0 to i
              for mass = (aref current k)
              do (incf (aref next (1+ k)) mass)
                 (when (plusp k)
                   (incf (aref next (1- k)) mass)))
        (setf current next)))
    (make-jet length current)))


(defun subset-binomial (n k)
  (if (or (< k 0) (> k n)) 0
      (loop with value = 1
            for i from 1 to k
            do (setf value (/ (* value (- (1+ n) i)) i))
            finally (return value))))

(defun subset-coefficient-series (n samples)
  "Degree k is the total signed Mobius coefficient over k-element subsets.
   First sum samples by cardinality, then use the binomial multiplicity
   C(n-j,k-j) of supersets. No need to construct every individual coefficient."
  (unless (and (integerp n) (<= 0 n 10) (typep samples 'sequence)
               (= (length samples) (ash 1 n)) (every #'rationalp samples))
    (error "Expected bounded exact subset samples"))
  (let ((sums (make-array (1+ n) :initial-element 0)))
    (dotimes (mask (ash 1 n))
      (incf (aref sums (logcount mask)) (elt samples mask)))
    (make-jet n
              (loop for k from 0 to n
                    collect (loop for j from 0 to k
                                  sum (* (if (evenp (- k j)) 1 -1)
                                         (subset-binomial (- n j) (- k j))
                                         (aref sums j)))))))


(defun rational-gap-moment-jet (bound order)
  "Exact first gap power sums on the bounded reduced rational grid.
   Coefficient k is the sum of the kth powers of all consecutive gap
   lengths, using the ordered coprime endpoint denominator pairs."
  (unless (and (integerp bound) (<= 1 bound 128)
               (integerp order) (<= 0 order 8))
    (error "Invalid finite rational grid or moment order"))
  (let ((moments (make-array (1+ order) :initial-element 0)))
    (loop for b from 1 to bound do
      (loop for d from (1+ (- bound b)) to bound
            when (= 1 (gcd b d)) do
              (loop with gap = (/ 1 (* b d))
                    for k from 0 to order
                    for term = 1 then (* term gap)
                    do (incf (aref moments k) term))))
    (make-jet order moments)))


(defun multiset-inversion-parity (counts)
  "Exact even-minus-odd strict inversion count of distinct abstract words.
   Pair adjacent slots from the beginning. Swap the first unequal pair
   to cancel opposite signs. Survivors have equal pairs and at most one
   odd multiplicity, whose unmatched symbol occupies the final slot."
  (unless (and (typep counts 'sequence) (<= (length counts) 64)
               (every (lambda (x) (and (integerp x) (<= 0 x 256))) counts)
               (<= (reduce #'+ counts :initial-value 0) 256))
    (error "Expected bounded integer multiplicities"))
  (if (> (count-if #'oddp counts) 1)
      0
      (loop with total = 0 with result = 1
            for m across (coerce counts 'vector)
            for half = (floor m 2)
            do (setf result (* result (subset-binomial (+ total half) half)))
               (incf total half)
            finally (return result))))


(defun primitive-binary-necklace-jet (length)
  "Coefficient k is the number of cyclic orbits of primitive binary words
   of LENGTH containing exactly k ones. Subtract words whose minimal
   period divides a proper divisor; each primitive orbit has LENGTH words."
  (unless (and (integerp length) (<= 1 length 60))
    (error "Expected a bounded positive word length"))
  (let ((primitive (make-array (1+ length) :initial-element nil)))
    (loop for n from 1 to length when (zerop (mod length n)) do
      (let ((counts (make-array (1+ n) :initial-element 0)))
        (dotimes (k (1+ n))
          (setf (aref counts k)
                (- (subset-binomial n k)
                   (loop for d from 1 below n
                         when (and (zerop (mod n d))
                                   (zerop (mod (* k d) n)))
                         sum (aref (aref primitive d) (/ (* k d) n))))))
        (setf (aref primitive n) counts)))
    (make-jet length
              (map 'vector (lambda (value) (/ value length))
                   (aref primitive length)))))


(defun bounded-sum-moment-jet (caps)
  "Raw zeroth, first and second moments of labelled integer tuples with
   each coordinate between zero and its cap. The first two moments follow
   from independent finite uniform coordinates, without expanding the histogram."
  (unless (and (typep caps 'sequence) (<= (length caps) 12)
               (every (lambda (x) (and (integerp x) (<= 0 x 8))) caps))
    (error "Invalid bounded digit caps"))
  (let* ((mass (reduce #'* caps :key #'1+ :initial-value 1))
         (mean (/ (reduce #'+ caps :initial-value 0) 2))
         (variance (/ (reduce #'+ caps :key (lambda (c) (* c (+ c 2)))
                             :initial-value 0) 12)))
    (make-jet 2 (vector mass (* mass mean)
                        (* mass (+ (* mean mean) variance))))))

(defun fixed-point-pgf-jet (size)
  "Taylor coefficients of the uniform permutation fixed-point probability
   generating function about z=1. Each ordered r-tuple of fixed labels has
   probability 1/(size)_r, so E[binomial(F,r)] = 1/r! for r<=size."
  (unless (and (integerp size) (<= 0 size 64))
    (error "Invalid finite permutation size"))
  (let ((factorial 1)
        (coeffs (make-array (1+ size) :initial-element 1)))
    (loop for r from 1 to size do
      (setf factorial (* factorial r)
            (aref coeffs r) (/ factorial)))
    (make-jet size coeffs)))

(defun dyck-peak-moment-jet (size)
  "Zeroth, first and second raw moments of the normalized peak count law
   on nonnegative balanced words of semilength SIZE. Exact rational values."
  (unless (and (integerp size) (<= 0 size 64))
    (error "Invalid finite balanced-word size"))
  (if (zerop size)
      (make-jet 2 #(1 0 0))
      (let* ((mean (/ (1+ size) 2))
             (variance (/ (1- (* size size)) (* 4 (1- (* 2 size))))))
        (make-jet 2 (vector 1 mean (+ (* mean mean) variance))))))


(defun complete-tree-degree-pgf-jet (size selected)
  "Taylor coefficients about z=1 of the sum of degrees of SELECTED
   distinguished labels in a uniformly chosen labelled tree on SIZE vertices.
   The Prufer word has SIZE-2 positions, each independently uniform, hence
   the polynomial is z^SELECTED * (1-SELECTED/SIZE+SELECTED/SIZE*z)^(SIZE-2).
   Exact rational coefficients; only finite complete abstract graphs."
  (unless (and (integerp size) (<= 2 size 64)
               (integerp selected) (<= 0 selected size))
    (error "Expected 2..64 labels and a valid selected cardinality"))
  (let* ((order (- (* 2 size) 2))
         (probability (/ selected size)))
    (make-jet order
              (loop for r from 0 to order collect
                    (loop for j from 0 to (- size 2)
                          sum (* (subset-binomial selected (- r j))
                                 (subset-binomial (- size 2) j)
                                 (expt probability j)))))))


(defun binomial-shell-projection-jet (samples)
  "Exact coefficients in the orthogonal Krawtchouk basis for a radial
   rational function on uniformly weighted finite abstract labels.
   The coefficient of order k is the mean signed overlap of a fixed
   k-subset. The jet is a coefficient carrier, not a Taylor approximation."
  (unless (and (typep samples 'sequence) (<= 1 (length samples) 65)
               (every #'rationalp samples))
    (error "Expected 1..65 rational shell samples"))
  (let* ((n (1- (length samples)))
         (values (coerce samples 'vector))
         (mass (expt 2 n)))
    (labels ((shell (x k)
               (loop for j from 0 to k
                     sum (* (if (evenp j) 1 -1)
                            (subset-binomial x j)
                            (subset-binomial (- n x) (- k j))))))
      (make-jet n
                (loop for k from 0 to n collect
                      (/ (loop for x from 0 to n
                               sum (* (subset-binomial n x)
                                      (aref values x) (shell x k)))
                         (* mass (subset-binomial n k))))))))


(defun monotone-area-determinant-jet (starts ends order)
  "Signed area-weight polynomial for vertex-disjoint finite abstract lattice
   path tuples, truncated through ORDER. East steps at height y carry z^y;
   north steps carry 1. The determinant cancels intersecting families
   coefficient by coefficient. For arbitrary endpoints, signs matter.
   This is an abstract combinatorial coefficient carrier, not routing."
  (check-order order)
  (labels ((point-p (p)
             (and (listp p) (= (length p) 2)
                  (every (lambda (x) (and (integerp x) (<= 0 x 8))) p)))
           (path-jet (a b)
             (destructuring-bind (x y) a
               (destructuring-bind (u v) b
                 (when (or (> x u) (> y v))
                   (return-from path-jet (jet-zero order)))
                 (let ((table (make-array '(9 9) :initial-element nil)))
                   (loop for i from x to u do
                     (loop for j from y to v do
                       (setf (aref table i j)
                             (if (and (= i x) (= j y))
                                 (jet-one order)
                                 (jet-add
                                  (if (and (> i x) (<= j order))
                                      (jet-mul (aref table (1- i) j)
                                               (make-jet order (append (make-list j :initial-element 0) '(1))))
                                      (jet-zero order))
                                  (if (> j y) (aref table i (1- j))
                                      (jet-zero order)))))))
                   (aref table u v)))))
           (det (rows)
             (if (null rows) (jet-one order)
                 (let ((total (jet-zero order)))
                   (loop for entry in (first rows) for column from 0 do
                     (let* ((minor (mapcar
                                    (lambda (row)
                                      (loop for value in row for i from 0
                                            unless (= i column) collect value))
                                    (rest rows)))
                            (term (jet-mul entry (det minor))))
                       (setf total (if (evenp column) (jet-add total term)
                                      (jet-sub total term)))))
                   total))))
    (unless (and (= (length starts) (length ends)) (<= (length starts) 3)
                 (every #'point-p starts) (every #'point-p ends)
                 (= (length (remove-duplicates starts :test #'equal)) (length starts))
                 (= (length (remove-duplicates ends :test #'equal)) (length ends)))
      (error "Expected up to three distinct bounded abstract endpoint pairs"))
    (det (mapcar (lambda (a) (mapcar (lambda (b) (path-jet a b)) ends)) starts))))


(defun rectangular-area-jet (width height rows order)
  "Area polynomial of equally spaced ordered abstract lattice boundaries,
   (0,i) to (WIDTH,HEIGHT+i), 0<=i<ROWS, through ORDER. The principal
   specialization of a rectangular Schur polynomial is a shifted
   hook-content product. Its unit factors permit formal coefficient
   recurrence even when a numerical evaluation at z=1 would be 0/0."
  (check-order order)
  (unless (every (lambda (x) (and (integerp x) (<= 0 x 64)))
                 (list width height rows))
    (error "Expected dimensions 0..64"))
  (let ((offset (/ (* (+ width height) rows (1- rows)) 2)))
    (if (or (> offset order) (and (plusp height) (> rows (1+ width))))
        (jet-zero order)
        (let* ((degree (- order offset))
               (coefficients (make-array (1+ degree) :initial-element 0))
               (out (make-array (1+ order) :initial-element 0)))
          (setf (aref coefficients 0) 1)
          (loop for i from 1 to rows do
            (loop for j from 1 to height do
              (let ((numerator (+ width 1 j (- i)))
                    (denominator (+ height rows 1 (- i) (- j))))
                ;; Multiply by (1-z^numerator), then divide by the
                ;; unit (1-z^denominator), truncating after each factor.
                (loop for d from degree downto numerator do
                  (decf (aref coefficients d) (aref coefficients (- d numerator))))
                (loop for d from denominator to degree do
                  (incf (aref coefficients d) (aref coefficients (- d denominator)))))))
          (replace out coefficients :start1 offset)
          (make-jet order out)))))


(defun tableau-centered-mgf-jet (shape alphabet order)
  "Exact centered moment-generating jet of the sum of 0-based labels in
   uniformly chosen finite semistandard tableaux. The centered normalized
   hook-content factor is sinh(a*t/2)/(a*t/2), divided by the corresponding
   hook factor. This cancels odd powers and avoids materializing weights."
  (check-order order)
  (unless (and (<= order 16) (listp shape) (<= (length shape) 64)
               (every (lambda (n) (and (integerp n) (<= 1 n 64))) shape)
               (loop for rest on shape while (cdr rest) always (>= (first rest) (second rest)))
               (integerp alphabet) (<= 0 alphabet 65))
    (error "Expected bounded partition shape, alphabet and order 0..16"))
  (when (> (length shape) alphabet)
    (error "Empty tableau population has no normalized distribution"))
  (labels ((factor (exponent)
             (let ((coefficients (make-array (1+ order) :initial-element 0))
                   (term 1))
               (setf (aref coefficients 0) 1)
               (loop for k from 2 to order by 2 do
                 (setf term (/ (* term exponent exponent) (* 4 k (1+ k))))
                 (setf (aref coefficients k) term))
               (make-jet order coefficients))))
    (let ((result (jet-one order)))
      (loop for width in shape for i from 0 do
        (loop for j below width do
          (let ((a (+ alphabet j (- i)))
                (b (+ (- width j) (count-if (lambda (w) (> w j)) (nthcdr (1+ i) shape)))))
            (setf result (jet-mul result (jet-div (factor a) (factor b)))))))
      result)))


(defun multiset-descent-moment-jet (counts)
  "Exact moment-generating jet through order two for strict neighboring
   descents of uniformly selected distinct multiset words. Overlapping
   adjacent pairs require three distinct values; disjoint pairs remove
   two chosen symbols from the remaining population. No histogram or
   word enumeration is needed."
  (unless (and (typep counts 'sequence) (<= (length counts) 16)
               (every (lambda (x) (and (integerp x) (<= 0 x 128))) counts)
               (<= (reduce #'+ counts :initial-value 0) 128))
    (error "Expected at most 16 bounded multiplicities totaling at most 128"))
  (let* ((v (coerce counts 'vector))
         (n (reduce #'+ v :initial-value 0))
         (pairs 0) (triples 0) (shared 0))
    (loop for i below (length v) do
      (loop for j below i do
        (let* ((a (aref v i)) (b (aref v j)) (product (* a b)))
          (incf pairs product)
          (incf shared (* product (+ a b)))
          (loop for k below j do (incf triples (* product (aref v k)))))))
    (let* ((mean (if (plusp n) (/ pairs n) 0))
           (adjacent (if (>= n 3) (/ (* 2 triples) (* n (1- n))) 0))
           (disjoint (if (>= n 4)
                         (/ (+ (* pairs (+ pairs (* -2 n) 1)) shared)
                            (* n (1- n)))
                         0))
           (second (+ mean adjacent disjoint)))
      (make-jet 2 (list 1 mean (/ second 2))))))

(defun multiset-descent-inversion-projection-jet (counts descent-weight inversion-weight)
  "Centered exact second-order MGF of a*D + b*I for strict descents D
   and strict inversions I of uniformly selected distinct multiset words.
   Cov(D,I) = E[D]/2: an unequal adjacent swap changes I by one,
   and reversal preserves the number of unequal neighbors while
   complementing I. The inversion variance follows the Gaussian
   multinomial factors. Rational weights may be negative."
  (unless (and (rationalp descent-weight) (rationalp inversion-weight))
    (error "Expected exact rational projection weights"))
  (let* ((descent (multiset-descent-moment-jet counts))
         (n (reduce #'+ counts :initial-value 0))
         (mean-d (jet-coefficient descent 1))
         (var-d (- (* 2 (jet-coefficient descent 2)) (* mean-d mean-d)))
         (cov (/ mean-d 2))
         (var-i (/ (- (* n (1- n) (+ (* 2 n) 5))
                       (reduce #'+ counts :initial-value 0
                               :key (lambda (m) (* m (1- m) (+ (* 2 m) 5)))))
                    72))
         (variance (+ (* descent-weight descent-weight var-d)
                      (* inversion-weight inversion-weight var-i)
                      (* 2 descent-weight inversion-weight cov))))
    (make-jet 2 (list 1 0 (/ variance 2)))))

(defun graph-determinant-reciprocal-jet (rows order)
  "Exact Taylor coefficients of 1/det(I-tA) for a bounded simple
   undirected graph on artificial integer labels. From the identity
   H'(t)/H(t)=sum_{k>=1} tr(A^k)t^(k-1), obtain
   k*h_k=sum_{j=1}^k tr(A^j)*h_(k-j).
   No eigenvalues, floating-point approximation or graph reconstruction."
  (check-order order)
  (unless (and (typep rows 'sequence) (<= (length rows) 10) (<= order 64)
               (every (lambda (row) (and (typep row 'sequence)
                                          (= (length row) (length rows))
                                          (every (lambda (x) (and (integerp x) (<= 0 x 1))) row)))
                      rows))
    (error "Expected bounded square binary adjacency matrix"))
  (let* ((n (length rows))
         (a (map 'vector (lambda (row) (coerce row 'vector)) rows))
         (power (make-array (list n n) :initial-element 0))
         (traces (make-array (1+ order) :initial-element 0))
         (out (make-array (1+ order) :initial-element 0)))
    (dotimes (i n)
      (unless (zerop (aref (aref a i) i)) (error "Expected no loops"))
      (dotimes (j n)
        (unless (= (aref (aref a i) j) (aref (aref a j) i))
          (error "Expected symmetric adjacency matrix")))
      (setf (aref power i i) 1))
    (setf (aref out 0) 1)
    (loop for k from 1 to order do
      (let ((next (make-array (list n n) :initial-element 0)))
        (dotimes (i n)
          (dotimes (j n)
            (setf (aref next i j)
                  (loop for q below n sum (* (aref power i q) (aref (aref a q) j))))))
        (setf power next
              (aref traces k) (loop for i below n sum (aref power i i))))
      (setf (aref out k)
            (/ (loop for j from 1 to k sum (* (aref traces j) (aref out (- k j)))) k)))
    (make-jet order out)))


(defun conditioned-singleton-pgf-jet (positions occupied)
  "Exact normalized singleton-count polynomial conditional on OCCUPIED
   nonempty labels in an artificial allocation of POSITIONS distinct slots.
   Which labels were occupied cancels after conditioning. Each step assigns
   a nonempty subset of still-unassigned positions to the next label.
   Return NIL for an empty conditioned population, not a zero distribution."
  (unless (and (integerp positions) (<= 0 positions 30)
               (integerp occupied) (<= 0 occupied 12))
    (error "Expected positions 0..30 and occupied labels 0..12"))
  (let ((table (make-array (list (1+ positions) (1+ occupied))
                           :initial-element 0)))
    (setf (aref table 0 0) 1)
    (dotimes (box occupied)
      (let ((next (make-array (list (1+ positions) (1+ occupied))
                              :initial-element 0)))
        (dotimes (used (1+ positions))
          (dotimes (singletons (1+ box))
            (let ((mass (aref table used singletons)))
              (unless (zerop mass)
                (loop for size from 1 to (- positions used) do
                  (incf (aref next (+ used size)
                                      (+ singletons (if (= size 1) 1 0)))
                        (* mass (subset-binomial (- positions used) size))))))))
        (setf table next)))
    (let* ((counts (loop for s from 0 to occupied collect
                     (aref table positions s)))
           (mass (reduce #'+ counts)))
      (unless (zerop mass)
        (make-jet occupied (mapcar (lambda (x) (/ x mass)) counts))))))


(defun durfee-centered-area-mgf-jet (rows columns side order)
  "Exact centered area MGF jet of uniformly selected artificial partitions
   in a rectangle with fixed largest-square side. The two residual
   rectangles produce independent Gaussian binomial products.
   Each centered normalized factor is sinh(a*t/2)/(a*t/2), divided
   by the corresponding denominator factor. No enumeration of areas."
  (check-order order)
  (unless (and (<= order 16)
               (every (lambda (x) (and (integerp x) (<= 0 x 20)))
                      (list rows columns side))
               (<= side (min rows columns)))
    (error "Expected two dimensions 0..20, a valid square, and order 0..16"))
  (labels ((unit-factor (exponent)
             (let ((coefficients (make-array (1+ order) :initial-element 0))
                   (term 1))
               (setf (aref coefficients 0) 1)
               (loop for k from 2 to order by 2 do
                 (setf term (/ (* term exponent exponent) (* 4 k (1+ k))))
                 (setf (aref coefficients k) term))
               (make-jet order coefficients))))
    (let ((result (jet-one order)))
      (dolist (width (list rows columns))
        (loop for i from 1 to side do
          (setf result
                (jet-mul result
                         (jet-div (unit-factor (+ (- width side) i))
                                  (unit-factor i))))))
      result)))

(defun equal-neighbor-factorial-moment-jet (counts)
  "Exact coefficients of E[(1+t)^B], where B counts neighboring equal
   labels in a uniform finite word with fixed multiplicities. Contract
   chosen occurrence bonds, then normalize by the total word mass."
  (unless (and (listp counts) (<= (length counts) 8)
               (every (lambda (x) (and (integerp x) (<= 0 x 24))) counts)
               (<= (reduce #'+ counts :initial-value 0) 24))
    (error "Expected bounded artificial multiplicities"))
  (let* ((cap (reduce #'+ counts :initial-value 0
                      :key (lambda (x) (max 0 (1- x)))))
         (moments (make-array (1+ cap) :initial-element 0)))
    (labels ((fact (n) (loop for i from 1 to n for f = i then (* f i)
                             finally (return (if (zerop n) 1 f))))
             (mass (sizes)
               (/ (fact (reduce #'+ sizes :initial-value 0))
                  (reduce #'* sizes :initial-value 1 :key #'fact)))
             (walk (rest sizes bonds weight)
               (if (null rest)
                   (incf (aref moments bonds) (* weight (mass sizes)))
                   (let* ((c (car rest)) (available (max 0 (1- c))))
                     (loop for r from 0 to available do
                       (walk (cdr rest) (cons (- c r) sizes) (+ bonds r)
                             (* weight (subset-binomial available r))))))))
      (walk counts nil 0 1))
    (let ((total (aref moments 0)))
      (make-jet cap (map 'vector (lambda (x) (/ x total)) moments)))))
