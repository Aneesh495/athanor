;;;; test-logic.lisp - Relational Logic, miniKanren, CLP(FD), and Datalog Tests

(in-package #:athanor-test)

(deftest test-minikanren-basic-unification
  (let ((res1 (run 1 (q) (== q 42))))
    (assert-equal res1 '(42)))
  (let ((res2 (run 1 (q)
                (fresh (x y)
                  (== x 10)
                  (== y 20)
                  (== q (list x y))))))
    (assert-equal res2 '((10 20)))))

(deftest test-minikanren-occurs-check
  ;; Occurs check prevents cyclic infinite terms: (?x == (cons ?x nil)) fails
  (let ((res (run 1 (q)
               (fresh (x)
                 (== x (list x))
                 (== q x)))))
    (assert-equal res nil)))

(deftest test-minikanren-conde-backtracking
  (let ((res (run 3 (q)
               (conde
                 ((== q 'alpha))
                 ((== q 'beta))
                 ((== q 'gamma))))))
    (assert-equal res '(alpha beta gamma))))

(deftest test-clpfd-distinct-and-sum
  ;; Find distinct integers x, y in [1, 3] such that x + y = 4
  (let* ((vars '(x y))
         (constraints (list (in-range 'x 1 3)
                            (in-range 'y 1 3)
                            (distinct-vars '(x y))
                            (sum-constraint '(x y) 4)))
         (sols (clpfd-solve vars constraints)))
    ;; Solutions: (1, 3) and (3, 1)
    (assert-equal (length sols) 2)
    (dolist (s sols)
      (let ((x (cdr (assoc 'x s)))
            (y (cdr (assoc 'y s))))
        (assert-true (/= x y))
        (assert-equal (+ x y) 4)))))

(deftest test-datalog-transitive-closure
  (let ((eng (make-datalog-engine)))
    ;; Directed graph edges: 1->2, 2->3, 3->4
    (datalog-assert eng 'edge '(1 2))
    (datalog-assert eng 'edge '(2 3))
    (datalog-assert eng 'edge '(3 4))

    ;; Rules:
    ;; path(?x, ?y) :- edge(?x, ?y).
    ;; path(?x, ?z) :- path(?x, ?y), edge(?y, ?z).
    (datalog-rule eng '(path ?x ?y) '((edge ?x ?y)))
    (datalog-rule eng '(path ?x ?z) '((path ?x ?y) (edge ?y ?z)))

    ;; Fixpoint closure
    (let ((derived (datalog-fixpoint eng)))
      (assert-true (> derived 0))
      ;; Check reachable paths from 1
      (let ((paths-from-1 (datalog-query eng '(path 1 ?to))))
        ;; 1 can reach 2, 3, 4
        (assert-equal (length paths-from-1) 3)
        (let ((destinations (mapcar (lambda (match)
                                      (cdr (assoc '?to (cdr match))))
                                    paths-from-1)))
          (assert-true (member 2 destinations))
          (assert-true (member 3 destinations))
          (assert-true (member 4 destinations)))))))

(deftest test-finite-congruence-intersections
  ;; Independent scan uses only individual residue predicates, not gcd/LCM.
  (loop for m1 from 1 to 6 do
    (loop for m2 from 1 to 6 do
      (loop for r1 from 0 below m1 do
        (loop for r2 from (- m2) below 0 do
          (let* ((constraints (list (in-range 'x -20 20)
                                    (congruent-var 'x r1 m1)
                                    (congruent-var 'x r2 m2)))
                 (actual (mapcar (lambda (s) (cdr (assoc 'x s)))
                                 (clpfd-solve '(x) constraints)))
                 (expected (loop for x from -20 to 20
                                 when (and (= (mod x m1) r1)
                                           (= (mod x m2) (mod r2 m2)))
                                 collect x)))
            (assert-equal actual expected)
            (assert-equal
             (mapcar (lambda (s) (cdr (assoc 'x s)))
                     (clpfd-solve '(x) (reverse constraints)))
             expected)))))))

(deftest test-finite-congruence-with-other-constraints
  (let* ((constraints (list (in-range 'x 0 12) (in-range 'y 0 12)
                            (congruent-var 'x 1 4) (congruent-var 'x 3 6)
                            (congruent-var 'y 0 3)
                            (distinct-vars '(x y)) (sum-constraint '(x y) 12)))
         (solutions (clpfd-solve '(x y) constraints)))
    (assert-equal (length solutions) 1)
    (assert-equal (cdr (assoc 'x (first solutions))) 9)
    (assert-equal (cdr (assoc 'y (first solutions))) 3))
  (assert-equal (clpfd-solve '(x) (list (congruent-var 'x 0 4) (congruent-var 'x 1 6))) nil)
  (assert-equal (clpfd-solve '(x) (list (in-range 'x -1 1) (congruent-var 'x 2 5))) nil)
  (assert-error (congruent-var 'x 1 0))
  (assert-error (congruent-var 'x 1 -3)))

(deftest test-datalog-ground-literal-and-negation
  ;; An empty binding environment is a successful ground match.
  (let ((eng (make-datalog-engine)))
    (datalog-assert eng 'flag '(ready))
    (datalog-assert eng 'flag '(other))
    (datalog-assert eng 'zero nil)
    (assert-equal (mapcar #'car (datalog-query eng '(flag ready))) '((ready)))
    (assert-equal (mapcar #'car (datalog-query eng '(zero))) '(nil))
    (assert-equal (datalog-query eng '(flag missing)) nil)
    (datalog-rule eng '(allowed yes) '((flag ready) (zero)))
    (datalog-rule eng '(denied wrong) '((not (flag ready))))
    (datalog-rule eng '(allowed absent) '((not (flag missing))))
    (datalog-fixpoint eng)
    (assert-equal (mapcar #'car (datalog-query eng '(allowed ?what))) '((yes) (absent)))
    (assert-equal (datalog-query eng '(denied ?what)) nil)))

(deftest test-datalog-ground-literal-finite-oracle
  ;; All 64 finite relation subsets, six constants and repeated variables.
  (dotimes (mask 64)
    (let ((eng (make-datalog-engine)))
      (dotimes (i 6)
        (when (logbitp i mask)
          (datalog-assert eng 'member (list i))))
      (dotimes (i 6)
        (assert-equal (length (datalog-query eng (list 'member i)))
                      (if (logbitp i mask) 1 0))
        (assert-equal (length (athanor::evaluate-body-conjunction
                               (list (list 'not (list 'member i))) eng nil))
                      (if (logbitp i mask) 0 1)))
      (datalog-assert eng 'pair '(a a))
      (datalog-assert eng 'pair '(a b))
      (assert-equal (mapcar #'car (datalog-query eng '(pair ?x ?x))) '((a a))))))
