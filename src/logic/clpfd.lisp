;;;; clpfd.lisp - Constraint Logic Programming Over Finite Domains

(in-package #:athanor)

(defstruct (fd-domain (:constructor make-fd-domain) (:conc-name fd-domain-))
  "Finite integer domain represented as a bounded inclusive interval [min, max]."
  (min 0 :type integer)
  (max 0 :type integer))

(defstruct (fd-constraint (:constructor make-fd-constraint) (:conc-name fd-constraint-))
  "Constraint over finite domain variables."
  (type nil :type symbol)
  (args nil :type list)
  (predicate nil :type function))

(defun domain-size (d)
  "Number of integer values in domain D."
  (1+ (- (fd-domain-max d) (fd-domain-min d))))

(defun domain-intersect (d1 d2)
  "Compute intersection of two intervals."
  (let ((new-min (max (fd-domain-min d1) (fd-domain-min d2)))
        (new-max (min (fd-domain-max d1) (fd-domain-max d2))))
    (if (<= new-min new-max)
        (make-fd-domain :min new-min :max new-max)
        nil)))

(defun in-range (var lo hi)
  "Create an interval domain constraint [LO, HI] on VAR."
  (make-fd-constraint :type :range
                      :args (list var lo hi)
                      :predicate (lambda (env)
                                   (let ((val (gethash var env)))
                                     (or (null val) (and (>= val lo) (<= val hi)))))))

(defun congruent-var (var residue modulus)
  "Constrain VAR to a residue class with a positive integer modulus."
  (unless (and (integerp residue) (integerp modulus) (plusp modulus))
    (error 'athanor-error :message "Congruence needs an integer residue and positive modulus"))
  (let ((normalized (mod residue modulus)))
    (make-fd-constraint :type :congruence
                        :args (list var normalized modulus)
                        :predicate (lambda (env)
                                     (multiple-value-bind (value present) (gethash var env)
                                       (or (not present)
                                           (= (mod value modulus) normalized)))))))

(defun fd-bezout (a b)
  "Return gcd and coefficient of A for positive integer periods."
  (if (zerop b)
      (values a 1 0)
      (multiple-value-bind (g x y) (fd-bezout b (mod a b))
        (values g y (- x (* (floor a b) y))))))

(defun fd-merge-periods (a m b n)
  "Exact class intersection. NIL period denotes an inconsistent system."
  (multiple-value-bind (g coefficient) (fd-bezout m n)
    (let ((difference (- b a)))
      (if (not (zerop (mod difference g)))
          (values nil nil)
          (let* ((reduced (floor n g))
                 (period (* m reduced))
                 (step (mod (* (floor difference g) coefficient) reduced)))
            (values (mod (+ a (* m step)) period) period))))))

(defun distinct-vars (vars)
  "Create an all-different constraint over a list of variables."
  (make-fd-constraint :type :all-different
                      :args vars
                      :predicate (lambda (env)
                                   (let ((seen nil)
                                         (valid t))
                                     (dolist (v vars valid)
                                       (let ((val (gethash v env)))
                                         (when val
                                           (if (member val seen)
                                               (progn (setf valid nil) (return))
                                               (push val seen)))))))))

(defun sum-constraint (vars target-sum)
  "Create a linear sum constraint enforcing sum(VARS) = TARGET-SUM."
  (make-fd-constraint :type :sum
                      :args (cons target-sum vars)
                      :predicate (lambda (env)
                                   (let ((current-sum 0)
                                         (all-assigned t))
                                     (dolist (v vars)
                                       (let ((val (gethash v env)))
                                         (if val
                                             (incf current-sum val)
                                             (setf all-assigned nil))))
                                     (if all-assigned
                                         (= current-sum target-sum)
                                         (<= current-sum target-sum))))))

(defun clpfd-solve (vars constraints &optional (initial-domains nil))
  "Solve finite domain constraint satisfaction problem via AC-3 pruning and backtracking.
   Returns a list of solution environment alists."
  (let ((domains (make-hash-table :test 'equal))
        (periods (make-hash-table :test 'equal))
        (solutions nil))
    ;; Initialize default domains
    (dolist (v vars)
      (let ((init (and initial-domains (cdr (assoc v initial-domains :test 'equal)))))
        (setf (gethash v domains)
              (if init
                  (make-fd-domain :min (car init) :max (cdr init))
                  (make-fd-domain :min -100 :max 100)))))

    ;; Refine initial domains from unary range constraints
    (dolist (c constraints)
      (when (eq (fd-constraint-type c) :range)
        (let* ((v (first (fd-constraint-args c)))
               (lo (second (fd-constraint-args c)))
               (hi (third (fd-constraint-args c)))
               (curr (gethash v domains)))
          (when curr
            (let ((refined (domain-intersect curr (make-fd-domain :min lo :max hi))))
              (unless refined (return-from clpfd-solve nil))
              (setf (gethash v domains) refined))))))

    ;; Combine unary residue classes before enumeration. No value outside
    ;; the exact intersection can satisfy these predicates.
    (dolist (c constraints)
      (when (eq (fd-constraint-type c) :congruence)
        (destructuring-bind (var residue modulus) (fd-constraint-args c)
          (when (gethash var domains)
            (let ((previous (gethash var periods (cons 0 1))))
              (multiple-value-bind (first period)
                  (fd-merge-periods (car previous) (cdr previous) residue modulus)
                (unless period (return-from clpfd-solve nil))
                (setf (gethash var periods) (cons first period))))))))

    ;; Backtracking search with forward constraint checking
    (let ((env (make-hash-table :test 'equal)))
      (labels ((satisfies-all-p ()
                 (every (lambda (c) (funcall (fd-constraint-predicate c) env))
                        constraints))
               (search-rec (remaining)
                 (if (null remaining)
                     (when (satisfies-all-p)
                       (let ((sol nil))
                         (maphash (lambda (k val) (push (cons k val) sol)) env)
                         (push (nreverse sol) solutions)))
                     (let* ((v (car remaining))
                            (dom (gethash v domains))
                            (class (gethash v periods (cons 0 1)))
                            (period (cdr class))
                            (lower (fd-domain-min dom))
                            (first (+ lower (mod (- (car class) lower) period))))
                       (loop for val from first to (fd-domain-max dom) by period
                             do (setf (gethash v env) val)
                                (when (satisfies-all-p)
                                  (search-rec (cdr remaining)))
                                (remhash v env))))))
        (search-rec vars)))
    (nreverse solutions)))
