;;;; test-abstract.lisp - Abstract Interpretation and Safety Verifier Tests

(in-package #:athanor-test)

(deftest test-interval-arithmetic-primitives
  (let ((i1 (make-interval 2 5))
        (i2 (make-interval 1 3)))
    ;; Addition: [2, 5] + [1, 3] = [3, 8]
    (let ((i-add (interval-add i1 i2)))
      (assert-equal (interval-lo i-add) 3.0d0)
      (assert-equal (interval-hi i-add) 8.0d0))
    ;; Subtraction: [2, 5] - [1, 3] = [-1, 4]
    (let ((i-sub (interval-sub i1 i2)))
      (assert-equal (interval-lo i-sub) -1.0d0)
      (assert-equal (interval-hi i-sub) 4.0d0))
    ;; Multiplication: [2, 5] * [1, 3] = [2, 15]
    (let ((i-mul (interval-mul i1 i2)))
      (assert-equal (interval-lo i-mul) 2.0d0)
      (assert-equal (interval-hi i-mul) 15.0d0))
    ;; Division: [2, 6] / [1, 2] = [1, 6]
    (let ((i-div (interval-div (make-interval 2 6) (make-interval 1 2))))
      (assert-equal (interval-lo i-div) 1.0d0)
      (assert-equal (interval-hi i-div) 6.0d0))))

(deftest test-division-by-zero-verification
  (let ((env (list (cons 'x (make-interval 5.0 10.0)))))
    ;; Safe: denominator in [7.0, 12.0]
    (multiple-value-bind (safe violations)
        (verify-division-by-zero-free '(/ 100 (+ x 2)) env)
      (assert-true safe)
      (assert-equal (length violations) 0))
    ;; Unsafe: denominator in [-2.0, 3.0], contains zero
    (multiple-value-bind (safe violations)
        (verify-division-by-zero-free '(/ 100 (- x 7)) env)
      (assert-false safe)
      (assert-equal (length violations) 1))))

(deftest test-interval-bounds-verification
  (let* ((env (list (cons 'x (make-interval -50.0 50.0))))
         (target (make-interval 0.0 1.0))
         (expr '(/ (+ (sin x) 1.0) 2.0)))
    (multiple-value-bind (sat iv)
        (verify-interval-bounds expr env target)
      (assert-true sat)
      (assert-equal (interval-lo iv) 0.0d0)
      (assert-equal (interval-hi iv) 1.0d0))))

(deftest test-overflow-verification
  (let ((env (list (cons 'x (make-interval 100 200)))))
    ;; 16-bit signed int max is 32767: (* x 50) is in [5000, 10000] -> safe
    (multiple-value-bind (safe iv)
        (verify-overflow-free-integer '(* x 50) env 16)
      (declare (ignore iv))
      (assert-true safe))
    ;; (* x 500) is in [50000, 100000] > 32767 -> unsafe
    (multiple-value-bind (safe iv)
        (verify-overflow-free-integer '(* x 500) env 16)
      (declare (ignore iv))
      (assert-false safe))))


(deftest test-exact-polynomial-sign-diagnostic
  (assert-equal (multiple-value-list (polynomial-unit-sign '(1 -1 1)))
                '(:positive 1/2 1))
  (assert-equal (multiple-value-list (polynomial-unit-sign '(-1 1 -1)))
                '(:negative -1 -1/2))
  (assert-equal (multiple-value-list (polynomial-unit-sign '(0 1 -1)))
                '(:unknown 0 1/2))
  (assert-equal (multiple-value-list (polynomial-unit-sign '()))
                '(:zero 0 0))
  (assert-equal (multiple-value-list (polynomial-unit-sign '(1/3)))
                '(:positive 1/3 1/3))
  (assert-error (polynomial-unit-sign '(1.0d0 2)))
  (assert-error (polynomial-unit-sign (make-list 34 :initial-element 1)))
  (loop for a from -2 to 2 do
    (loop for b from -2 to 2 do
      (loop for c from -2 to 2 do
        (multiple-value-bind (sign lo hi) (polynomial-unit-sign (list a b c))
          (declare (ignore sign))
          (loop for i from 0 to 8 for x = (/ i 8) do
            (assert-true (<= lo (+ a (* b x) (* c x x)) hi))))))))

(deftest test-exact-coverage-multiplicity-and-hull-gap
  (assert-equal (multiple-value-list (exact-coverage-diagnostics '((0 3) (1 4) (2 3) (6 7))))
                '(5 8 2 4 2))
  (assert-equal (multiple-value-list (exact-coverage-diagnostics '((0 1/2) (1/4 3/4))))
                '(3/4 1 1/4 1/4 0))
  (assert-equal (multiple-value-list (exact-coverage-diagnostics '((0 0)))) '(0 0 0 0 0))
  (assert-error (exact-coverage-diagnostics '((1 0))))
  (assert-error (exact-coverage-diagnostics '((0.0d0 1))))
  (let ((spans (loop for a from 0 to 4 append
                 (loop for b from a to 4 collect (list a b)))))
    (dolist (a spans)
      (dolist (b spans)
        (dolist (c spans)
          (let* ((rs (list a b c))
                 (depths (loop for p from 0 below 4 collect
                           (count-if (lambda (r) (<= (first r) p (1- (second r)))) rs)))
                 (occupied (remove 0 depths))
                 (union (length occupied))
                 (weighted (reduce #'+ depths))
                 (overlap (count-if (lambda (n) (> n 1)) depths))
                 (pairs (reduce #'+ (mapcar (lambda (n) (/ (* n (1- n)) 2)) depths))))
            (multiple-value-bind (u w o p gap) (exact-coverage-diagnostics rs)
              (declare (ignore gap))
              (assert-equal (list u w o p) (list union weighted overlap pairs)))
            (assert-equal (multiple-value-list (exact-coverage-diagnostics rs))
                          (multiple-value-list (exact-coverage-diagnostics (reverse rs))))))))))

(deftest test-division-verifier-unary-nary-and-lexical-scope
  (let ((env (list (cons 'x (make-interval 0 0))
                   (cons 'y (make-interval 2 2)))))
    (dolist (expr '((/ x) (/ 12 y x) (let ((x 0)) (/ 1 x))
                    (let ((y x)) (/ 1 y))))
      (multiple-value-bind (safe violations)
          (verify-division-by-zero-free expr env)
        (assert-false safe)
        (assert-true (plusp (length violations)))))
    (dolist (expr '((/ y) (/ 12 y y) (let ((x 2)) (/ 1 x))
                    (let ((x 2)) (let ((y x)) (/ 1 y)))))
      (multiple-value-bind (safe violations)
          (verify-division-by-zero-free expr env)
        (assert-true safe)
        (assert-equal (length violations) 0)))))
