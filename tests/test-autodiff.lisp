;;;; test-autodiff.lisp - Dual Numbers, Symbolic Differentiation, and Fused Gradients

(in-package #:athanor-test)

(deftest test-dual-numbers-forward-ad
  ;; Forward AD of f(x) = x^2 + 3x at x = 4.
  ;; f(4) = 16 + 12 = 28. f'(4) = 2x + 3 = 11.
  (let* ((x (make-dual 4.0d0 1.0d0))
         (x-sq (dual-mul x x))
         (three-x (dual-mul (make-dual 3.0d0 0.0d0) x))
         (res (dual-add x-sq three-x)))
    (assert-equal (dual-val res) 28.0d0)
    (assert-equal (dual-dot res) 11.0d0)))

(deftest test-symbolic-differentiation-rules
  ;; d/dx (x^2) = (* 2 (* (expt x 1) 1))
  (let ((g (diff-symbolic '(expt x 2) 'x)))
    (assert-true (consp g))
    (assert-equal (first g) '*))
  ;; d/dx (sin x) = (* (cos x) 1)
  (let ((g-sin (diff-symbolic '(sin x) 'x)))
    (assert-equal g-sin '(* (cos x) 1)))
  ;; d/dx (constant) = 0
  (let ((g-const (diff-symbolic 42 'x)))
    (assert-equal g-const 0)))

(deftest test-symbolic-gradient-and-hessian
  ;; f(x, y) = x^2 + y^2
  (let* ((expr '(+ (expt x 2) (expt y 2)))
         (grad (grad-symbolic expr '(x y))))
    (assert-equal (length grad) 2)
    ;; Hessian matrix is 2x2
    (let ((hess (hessian-symbolic expr '(x y))))
      (assert-equal (length hess) 2)
      (assert-equal (length (first hess)) 2)
      (assert-equal (length (second hess)) 2))))

(deftest test-fused-gradient-superoptimization
  ;; Differentiate x^2 with respect to x, then superoptimize with latency model:
  ;; Raw gradient: (* 2 (* (expt x 1) 1)) -> simplified to (ash x 1)
  (multiple-value-bind (opt raw rep)
      (differentiate-and-saturate '(expt x 2) 'x :cost-model :latency)
    (declare (ignore rep))
    (assert-true (consp raw))
    (assert-equal opt '(ash x 1))))

(deftest test-dual-div-scale-invariance
  ;; Ratios and derivatives are exactly representable under binary rescaling.
  ;; The denominator squared itself is not at these two finite scales.
  (dolist (exponent '(0 700 -700))
    (let* ((scale (scale-float 1.0d0 exponent))
           (numerator (make-dual (* 3.0d0 scale) scale))
           (denominator (make-dual (* 2.0d0 scale) (- scale)))
           (quotient (dual-div numerator denominator)))
      (assert-equal (dual-val quotient) 1.5d0)
      (assert-equal (dual-dot quotient) 1.25d0))))

(defun arithmetic-control-value (expr env)
  "Independent restricted arithmetic evaluator for known scalar test expressions."
  (cond ((numberp expr) expr)
        ((symbolp expr) (cdr (assoc expr env)))
        (t (let ((args (mapcar (lambda (arg) (arithmetic-control-value arg env)) (cdr expr))))
             (case (car expr)
               (+ (apply #'+ args)) (- (apply #'- args))
               (* (apply #'* args)) (/ (apply #'/ args))
               (expt (apply #'expt args))
               (otherwise (error "Unexpected test operator")))))))

(deftest test-variadic-arithmetic-derivatives
  (let ((env '((x . 4))))
    (dolist (row '(((- 10 x (* x 2)) -2 -3)
                   ((/ x 2 x) 1/2 0)
                   ((/ 16 x 2) 2 -1/2)))
      (destructuring-bind (expr value slope) row
        (multiple-value-bind (primal tangent) (athanor::diff-forward expr 'x env)
          (assert-true (= primal value))
          (assert-true (= tangent slope)))
        (assert-true (= (arithmetic-control-value (diff-symbolic expr 'x) env) slope))))))


(deftest test-arithmetic-identity-and-reciprocal-derivatives
  (let ((env '((x . 4))))
    (dolist (row '(((+) 0 0) ((*) 1 0) ((+ x) 4 1) ((* x) 4 1)
                   ((- x) -4 -1) ((/ x) 1/4 -1/16)))
      (destructuring-bind (expr value slope) row
        (multiple-value-bind (primal tangent) (athanor::diff-forward expr 'x env)
          (assert-true (= primal value))
          (assert-true (= tangent slope)))
        (assert-true (= (arithmetic-control-value (diff-symbolic expr 'x) env) slope))))))

(deftest test-zero-power-derivative-at-zero
  ;; The supported integer-power rule must not manufacture a reciprocal.
  (dolist (base '(x (+ x 2) (* x x)))
    (let ((derivative (diff-symbolic (list 'expt base 0) 'x)))
      (assert-equal derivative 0)
      (dolist (point '(-2 0 2))
        (assert-true (zerop (arithmetic-control-value derivative (list (cons 'x point))))))))
  (assert-true (= (arithmetic-control-value (diff-symbolic '(expt x 1) 'x)
                                            '((x . 0))) 1)))

(deftest test-forward-power-polynomial-jet-agreement
  ;; Coefficient of t in (a + t)^n, obtained with literal polynomial
  ;; multiplication rather than differentiating the power rule.
  (loop for shift from -2 to 2 do
    (loop for x from -3 to 3 do
      (loop for n from 0 to 9 do
        (let ((constant 1) (linear 0)
              (a (+ x shift)))
          (dotimes (i n)
            (psetf constant (* constant a)
                   linear (+ constant (* linear a))))
          (multiple-value-bind (primal tangent)
              (athanor::diff-forward (list 'expt (list '+ 'x shift) n)
                                      'x (list (cons 'x x)))
            (assert-true (= primal constant))
            (assert-true (= tangent linear)))))))
  ;; Negative integral exponents are supported away from the singularity.
  (dolist (x '(-4 -2 -1 1 2 4))
    (loop for n from -3 to -1 do
      (multiple-value-bind (primal tangent)
          (athanor::diff-forward (list 'expt 'x n) 'x (list (cons 'x x)))
        (assert-true (= primal (expt x n)))
        (assert-true (= tangent (* n (expt x (1- n))))))))
  (assert-error (athanor::diff-forward '(expt x -1) 'x '((x . 0)))))

(deftest test-forward-general-power-domain-and-chain-rule
  (multiple-value-bind (primal tangent)
      (athanor::diff-forward '(expt x x) 'x '((x . 2)))
    (assert-true (< (abs (- primal 4.0d0)) 1.0d-12))
    (assert-true (< (abs (- tangent (* 4.0d0 (+ 1.0d0 (log 2.0d0)))))
                    1.0d-12)))
  (multiple-value-bind (primal tangent)
      (athanor::diff-forward '(expt (+ x 5) 1/2) 'x '((x . 4)))
    (assert-true (< (abs (- primal 3.0d0)) 1.0d-12))
    (assert-true (< (abs (- tangent (/ 1.0d0 6.0d0))) 1.0d-12)))
  (assert-error (athanor::diff-forward '(expt x x) 'x '((x . -2))))
  (assert-error (athanor::diff-forward '(expt x 1/2) 'x '((x . 0))))
  (assert-error (athanor::diff-forward '(expt x) 'x '((x . 2))))
  (assert-error (athanor::diff-forward '(expt x 2 3) 'x '((x . 2)))))

(deftest test-differentiators-reject-malformed-function-arity
  (flet ((domain-error-p (thunk)
           (handler-case (progn (funcall thunk) nil)
             (athanor::athanor-error () t)
             (error () nil))))
    (dolist (op '(sin cos exp log))
      (dolist (args '(nil (x 3)))
        (let ((expr (cons op args)))
          (assert-true (domain-error-p (lambda () (athanor::diff-forward expr 'x '((x . 2))))))
          (assert-true (domain-error-p (lambda () (diff-symbolic expr 'x)))))))
    (dolist (op '(tan sqrt))
      (dolist (args '(nil (x 3)))
        (assert-true (domain-error-p (lambda () (diff-symbolic (cons op args) 'x))))))
    (dolist (expr '((expt) (expt x) (expt x 2 3)))
      (assert-true (domain-error-p (lambda () (diff-symbolic expr 'x))))))
  ;; An ordinary unary composition is still differentiated normally.
  (multiple-value-bind (primal tangent)
      (athanor::diff-forward '(sin (* x x)) 'x '((x . 2)))
    (assert-true (< (abs (- primal (sin 4.0d0))) 1.0d-12))
    (assert-true (< (abs (- tangent (* 4.0d0 (cos 4.0d0)))) 1.0d-12))))

(deftest test-reverse-tape-independent-output-queries
  ;; f = x*y, g = f+x, h = g*g. Each backward call is a fresh
  ;; gradient of the chosen output, including repeated or earlier outputs.
  (loop for x from -2 to 2 do
    (loop for y from -2 to 2 do
      (let* ((tape (athanor::make-ad-tape))
             (a (athanor::tape-push-node tape 'input nil x))
             (b (athanor::tape-push-node tape 'input nil y))
             (f (athanor::tape-push-node tape '* (list a b) (* x y)))
             (g (athanor::tape-push-node tape '+ (list f a) (+ (* x y) x)))
             (h (athanor::tape-push-node tape '* (list g g) (expt (+ (* x y) x) 2))))
        (dolist (output (list h h f g f h a b g))
          (let* ((nodes (athanor::tape-backward tape output))
                 (slope-x (cond ((= output h) (* 2 (+ (* x y) x) (+ y 1)))
                                ((= output g) (+ y 1)) ((= output f) y)
                                ((= output a) 1) (t 0)))
                 (slope-y (cond ((= output h) (* 2 (+ (* x y) x) x))
                                ((= output g) x) ((= output f) x)
                                ((= output b) 1) (t 0))))
            (assert-true (= (athanor::tape-node-adjoint (aref nodes a)) slope-x))
            (assert-true (= (athanor::tape-node-adjoint (aref nodes b)) slope-y))
            ;; Later nodes cannot be ancestors of an earlier output.
            (loop for i from (1+ output) below (length nodes) do
              (assert-true (zerop (athanor::tape-node-adjoint (aref nodes i)))))))))))

(deftest test-reverse-tape-prefix-bound-and-topological-parents
  (let* ((tape (athanor::make-ad-tape))
         (a (athanor::tape-push-node tape 'input nil 3))
         (parents (list a a))
         (square (athanor::tape-push-node tape '* parents 9)))
    ;; Caller edits must not rewrite a recorded edge.
    (setf (first parents) square)
    (dotimes (i 10000)
      (athanor::tape-push-node tape 'input nil i))
    (dotimes (query 5)
      (let ((nodes (athanor::tape-backward tape square)))
        (assert-true (= (athanor::tape-node-adjoint (aref nodes a)) 6))
        (assert-equal (athanor::ad-tape-last-output-id tape) square)
        (assert-true (zerop (athanor::tape-node-adjoint (aref nodes (1- (length nodes))))))))
    (assert-error (athanor::tape-push-node tape '+ (list 10002) 0))
    (assert-error (athanor::tape-push-node tape '+ (list -1) 0))
    (assert-error (athanor::tape-backward tape -1))
    (assert-equal (athanor::ad-tape-last-output-id tape) square)
    (let ((nodes (athanor::tape-backward tape a)))
      (assert-true (= (athanor::tape-node-adjoint (aref nodes a)) 1))
      (assert-true (zerop (athanor::tape-node-adjoint (aref nodes square)))))))

(deftest test-reverse-tape-variadic-product-and-subtraction
  ;; Independent literal omission-product oracle, including zero and
  ;; repeated parent IDs. Each operand occurrence contributes separately.
  (loop for x from -2 to 2 do
    (loop for y from -2 to 2 do
      (loop for z from -2 to 2 do
        (let* ((tape (athanor::make-ad-tape))
               (a (athanor::tape-push-node tape 'input nil x))
               (b (athanor::tape-push-node tape 'input nil y))
               (c (athanor::tape-push-node tape 'input nil z))
               (args (list a b a c))
               (values (list x y x z))
               (out (athanor::tape-push-node tape '* args (* x y x z)))
               (minus (athanor::tape-push-node tape '- args (- x y x z))))
          (let ((nodes (athanor::tape-backward tape out)))
            (dolist (target (list a b c))
              (let ((want (loop for p in args for i from 0
                                when (= p target)
                                sum (reduce #'* (loop for v in values for j from 0
                                                      unless (= i j) collect v)
                                            :initial-value 1))))
                (assert-true (= (athanor::tape-node-adjoint (aref nodes target)) want)))))
          (let ((nodes (athanor::tape-backward tape minus)))
            (assert-true (zerop (athanor::tape-node-adjoint (aref nodes a))))
            (assert-true (= (athanor::tape-node-adjoint (aref nodes b)) -1))
            (assert-true (= (athanor::tape-node-adjoint (aref nodes c)) -1))))))))

(deftest test-public-reverse-gradient-literal-polynomial
  ;; Independent polynomial and chain controls, not a forward AD oracle.
  (loop for x from -2 to 2 do
    (loop for y from -2 to 2 do
      (loop for z from -2 to 2 do
        (multiple-value-bind (value gradient)
            (athanor::grad-reverse '(+ (* x y x z) (- x y z))
                                  '(z x y x unused)
                                  (list (cons 'x x) (cons 'y y) (cons 'z z)))
          (assert-true (= value (+ (* x x y z) (- x y z))))
          (assert-true (equalp gradient
                              (list (- (* x x y) 1)
                                    (+ (* 2 x y z) 1)
                                    (- (* x x z) 1)
                                    (+ (* 2 x y z) 1)
                                    0)))))))
  (let ((x 0.75d0))
    (multiple-value-bind (value gradient)
        (athanor::grad-reverse '(+ (sin (* x x)) (cos x) (exp x)) '(x y) (list (cons 'x x)))
      (assert-true (< (abs (- value (+ (sin (* x x)) (cos x) (exp x)))) 1.0d-12))
      (assert-true (< (abs (- (first gradient) (+ (* 2 x (cos (* x x))) (- (sin x)) (exp x)))) 1.0d-12))
      (assert-true (zerop (second gradient)))))
  ;; Wide repeated inputs and an explicit zero operand: no division by zero.
  (let ((expr (cons '* (append (make-list 512 :initial-element 'x) (list 'z)))))
    (multiple-value-bind (value gradient)
        (athanor::grad-reverse expr '(x z) '((x . 1) (z . 0)))
      (assert-true (zerop value))
      (assert-true (equalp gradient '(0 1))))
    (multiple-value-bind (value gradient)
        (athanor::grad-reverse expr '(x z) '((x . 1) (z . 1)))
      (assert-true (= value 1))
      (assert-true (equalp gradient '(512 1))))))

(deftest test-public-reverse-gradient-identity-and-domain
  (dolist (row '(((+) 0 0) ((*) 1 0) ((* x) 4 1) ((- x) -4 -1)
                 ((+ x) 4 1) (5 5 0)))
    (destructuring-bind (expr value slope) row
      (multiple-value-bind (primal gradient)
          (athanor::grad-reverse expr '(x) '((x . 4)))
        (assert-true (= primal value))
        (assert-true (equalp gradient (list slope))))))
  (dolist (expr '((- ) (sin) (cos x x) (exp x x) (/ x 2) (expt x 2) (+ x missing)))
    (assert-error (athanor::grad-reverse expr '(x) '((x . 2)))))
  (assert-error (athanor::grad-reverse '(+ x 1) '(x) '((x . "text"))))
  (assert-error (athanor::grad-reverse '(+ x 1) '(2) '((x . 2)))))

(deftest test-symbolic-product-linear-construction-preserves-expression-and-derivative
  (labels ((former (args variable)
             (cond ((null args) 0)
                   ((null (cdr args)) (diff-symbolic (car args) variable))
                   (t (let* ((u (first args))
                             (rest (cdr args))
                             (v (if (null (cdr rest)) (car rest) (cons '* rest))))
                        (list '+ (list '* (diff-symbolic u variable) v)
                              (list '* u (former rest variable))))))))
    (loop for n from 0 to 12 do
      (let* ((args (loop for i below n collect (nth (mod i 5) '(x y 2 x -1))))
             (before (copy-tree args))
             (expr (cons '* args)))
        (dolist (variable '(x y))
          (let ((expected (former args variable))
                (actual (diff-symbolic expr variable)))
            (assert-equal actual expected)
            (loop for x from -2 to 2 do
              (loop for y from -2 to 2 do
                (let* ((env (list (cons 'x x) (cons 'y y)))
                       (values (mapcar (lambda (a) (arithmetic-control-value a env)) args))
                       (literal (loop for operand in args for i from 0
                                     when (eq operand variable)
                                     sum (reduce #'* (loop for v in values for j from 0
                                                          unless (= i j) collect v)
                                                 :initial-value 1))))
                  (assert-true (= (arithmetic-control-value actual env) literal)))))))
        (assert-equal args before))))
  ;; A wide flat product must build a linear right spine iteratively. The
  ;; old recurrence repeatedly called LENGTH on tails of 4096 down to 2,
  ;; i.e. 8,390,655 list-cell visits before counting its binary wrappers.
  (let ((args (make-list 4096 :initial-element 'x)))
    (multiple-value-bind (derivative steps) (athanor::diff-symbolic-product args 'x)
      (assert-equal steps 4095)
      (let ((node derivative))
        (dotimes (i steps)
          (assert-equal (first node) '+)
          (setf node (third (third node))))
        (assert-equal node 1))
      (assert-equal (length args) 4096)
      (assert-true (every (lambda (x) (eq x 'x)) args)))))


(deftest test-shared-reverse-subexpressions
  ;; Literal polynomial derivative, duplicate syntax trees rather than
  ;; identical list objects. Repeated edges must retain their multiplicity.
  (let* ((term '(+ (* x x) (* y y)))
         (expr (cons '+ (loop repeat 512 collect (copy-tree term))))
         (env '((x . 2) (y . 3))))
    (multiple-value-bind (old-value old-gradient old-nodes)
        (athanor::grad-reverse-counted expr '(x y) env)
      (multiple-value-bind (shared-value shared-gradient shared-nodes)
          (athanor::grad-reverse-counted expr '(x y) env :share-subexpressions t)
        (assert-true (= old-value 6656 shared-value))
        (assert-true (equalp old-gradient '(2048 3072)))
        (assert-true (equalp shared-gradient '(2048 3072)))
        (assert-equal old-nodes 1539)
        (assert-equal shared-nodes 6)
        (format t "Shared reverse tape: ~D literal nodes, ~D shared nodes~%" old-nodes shared-nodes)))
    ;; Observe actual SBCL allocations separately from node counts. Warm both
    ;; paths, alternate measurement order, and report without timing assertions.
    #+sbcl
    (flet ((measure (share)
             (let ((bytes (sb-ext:get-bytes-consed))
                   (start (get-internal-real-time)))
               (dotimes (i 20)
                 (athanor::grad-reverse expr '(x y) env :share-subexpressions share))
               (list (- (sb-ext:get-bytes-consed) bytes)
                     (- (get-internal-real-time) start)))))
      (measure nil) (measure t)
      (let ((literal nil) (shared nil))
        (dotimes (i 5)
          (if (evenp i)
              (progn (push (measure nil) literal) (push (measure t) shared))
              (progn (push (measure t) shared) (push (measure nil) literal))))
        (format t "Shared tape allocations (bytes/ticks, 20 evaluations each): literal=~S shared=~S~%"
                (reverse literal) (reverse shared)))))
  ;; Distinct compound expressions provide a negative structural control.
  (let ((expr (cons '+ (loop for i from 1 to 128 collect (list '* 'x i)))))
    (multiple-value-bind (a ga n)
        (athanor::grad-reverse-counted expr '(x) '((x . 2)))
      (multiple-value-bind (b gb m)
          (athanor::grad-reverse-counted expr '(x) '((x . 2)) :share-subexpressions t)
        (assert-true (= a b 16512))
        (assert-true (equalp ga '(8256)))
        (assert-true (equalp gb ga))
        (assert-equal n 258)
        (assert-equal m n))))
  (loop for x from -3 to 3 do
    (loop for y from -3 to 3 do
      (let* ((expr '(+ (* x y) (* (+ x y) (+ x y)) (* x y)))
             (env (list (cons 'x x) (cons 'y y))))
        (multiple-value-bind (value gradient)
            (athanor::grad-reverse expr '(x y) env :share-subexpressions t)
          (assert-true (= value (+ (* 2 x y) (expt (+ x y) 2))))
          (assert-true (equalp gradient (list (+ (* 2 y) (* 2 (+ x y)))
                                              (+ (* 2 x) (* 2 (+ x y)))))))))))
