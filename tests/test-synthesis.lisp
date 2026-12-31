;;;; test-synthesis.lisp - Inductive Program Synthesis, OE, and CEGIS Tests

(in-package #:athanor-test)

(deftest test-grammar-construction
  (let ((g (standard-arithmetic-grammar '(x y) '(0 1 2))))
    (assert-true (grammar-p g))
    (assert-true (member 'x (grammar-variables g)))
    (assert-true (member 'y (grammar-variables g)))))

(deftest test-observational-equivalence-cache
  (let* ((inputs '(((x . 1)) ((x . 2)) ((x . 3))))
         (oe (make-oe-table :test-inputs inputs)))
    ;; (+ x 0) and x evaluate to identical output vectors #(1 2 3)
    (multiple-value-bind (c1 novel1) (oe-lookup-or-insert oe 'x)
      (declare (ignore c1))
      (assert-true novel1))
    (multiple-value-bind (c2 novel2) (oe-lookup-or-insert oe '(+ x 0))
      (assert-equal c2 'x)
      (assert-false novel2))))

(deftest test-bottom-up-synthesizer
  (let* ((g (standard-arithmetic-grammar '(x) '(1 2)))
         (spec (list (cons '((x . 1)) 2)
                     (cons '((x . 2)) 4)
                     (cons '((x . 3)) 6)))
         (prog (bottom-up-synthesize g spec :max-depth 3)))
    (assert-true (member prog '((ash x 1) (* x 2) (+ x x)) :test #'equal))))

(deftest test-cegis-closed-loop-synthesis
  (let* ((g (standard-arithmetic-grammar '(x) '(0 1 2)))
         (oracle (make-oracle (lambda (x) (* x 2))
                              '(x)
                              :domain '(0 1 2 3 4 5)))
         (prog (cegis-synthesize g oracle :max-depth 3)))
    (assert-true (member prog '((ash x 1) (* x 2) (+ x x)) :test #'equal))))


(deftest test-synthesis-preserves-nonterminal-derivations
  (let ((g (make-grammar))
        (spec (list (cons nil 3))))
    (add-terminal g 'seed 2)
    (add-production g 'middle 'lognot '(seed))
    (add-production g 'athanor::expr 'abs '(middle))
    ;; Only this three-layer derivation belongs to the start language.
    (assert-equal (bottom-up-synthesize g spec :max-depth 3) '(abs (lognot 2)))))

(deftest test-synthesis-equivalence-is-scoped-to-nonterminal
  (let ((g (make-grammar))
        (spec (list (cons nil 0))))
    ;; The equal signatures are both necessary: neither nonterminal can
    ;; substitute for the other as a grammar derivation.
    (add-terminal g 'left 2)
    (add-terminal g 'right 2)
    (add-production g 'athanor::expr '- '(left right))
    (assert-equal (bottom-up-synthesize g spec :max-depth 2) '(- 2 2))))

(deftest test-synthesis-does-not-return-nonstart-terminal
  (let ((g (make-grammar))
        (spec (list (cons nil 3))))
    (add-terminal g 'unrelated 3)
    (add-terminal g 'source -3)
    (add-production g 'athanor::expr 'abs '(source))
    (assert-equal (bottom-up-synthesize g spec :max-depth 2) '(abs -3))))

(deftest test-observational-signatures-preserve-numeric-type
  (let ((oe (make-oe-table :test-inputs (list nil))))
    (multiple-value-bind (term novel) (oe-lookup-or-insert oe 1)
      (declare (ignore term))
      (assert-true novel))
    (multiple-value-bind (term novel) (oe-lookup-or-insert oe 1.0)
      (declare (ignore term))
      (assert-true novel))))


(deftest test-synthesis-start-symbol-and-integer-operand
  (let ((g (make-grammar)))
    (add-terminal g 'unrelated 7)
    (add-terminal g 'goal 7)
    (assert-equal (bottom-up-synthesize g (list (cons nil 7))
                                       :start-symbol 'goal :max-depth 1) 7))
  (let ((g (make-grammar)))
    (add-terminal g 'operand 1)
    (add-terminal g 'operand 1.0)
    (add-terminal g 'shift 1)
    (add-production g 'athanor::expr 'ash '(operand shift))
    (assert-equal (bottom-up-synthesize g (list (cons nil 2)) :max-depth 2)
                  '(ash 1 1))))

(deftest test-synthesis-literal-typed-family
  (loop for n from 0 to 4
        do (let ((g (make-grammar)))
             (add-terminal g 'seed n)
             (add-production g 'middle 'lognot '(seed))
             (add-production g 'athanor::expr 'abs '(middle))
             (assert-equal (bottom-up-synthesize g (list (cons nil (1+ n)))
                                                :max-depth 3)
                           (list 'abs (list 'lognot n))))))
