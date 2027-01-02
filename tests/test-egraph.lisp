;;;; test-egraph.lisp - E-Graph Kernel, Union-Find, and Congruence Closure Tests

(in-package #:athanor-test)

(deftest test-union-find-basic
  (let ((uf (make-union-find 10)))
    (dotimes (i 10) (uf-make-set uf))
    (assert-equal (uf-count uf) 10)
    (assert-equal (uf-set-count uf) 10)
    (assert-false (uf-connected-p uf 0 1))
    (uf-union uf 0 1)
    (assert-true (uf-connected-p uf 0 1))
    (assert-equal (uf-set-count uf) 9)
    (uf-union uf 2 3)
    (uf-union uf 1 3)
    (assert-true (uf-connected-p uf 0 2))
    (assert-true (uf-connected-p uf 0 3))
    (assert-false (uf-connected-p uf 0 4))))

(deftest test-enode-structural-properties
  (let ((n1 (make-enode '+ #(1 2)))
        (n2 (make-enode '+ #(1 2)))
        (n3 (make-enode '+ #(2 1))))
    (assert-true (enode-equal-p n1 n2))
    (assert-false (enode-equal-p n1 n3))
    (assert-equal (enode-hash n1) (enode-hash n2))))

(deftest test-egraph-congruence-closure
  (let ((eg (make-egraph)))
    ;; Add f(a) and f(b)
    (let* ((id-a (egraph-add-expr eg 'a))
           (id-b (egraph-add-expr eg 'b))
           (id-fa (egraph-add-expr eg '(f a)))
           (id-fb (egraph-add-expr eg '(f b))))
      (assert-false (in-same-class-p eg id-a id-b))
      (assert-false (in-same-class-p eg id-fa id-fb))
      ;; Merge a and b
      (egraph-merge eg id-a id-b)
      (egraph-rebuild eg)
      ;; Congruence closure implies f(a) == f(b)
      (assert-true (in-same-class-p eg id-a id-b))
      (assert-true (in-same-class-p eg id-fa id-fb)))))

(deftest test-pattern-matching-non-linear
  (let ((eg (make-egraph)))
    (let ((id-same (egraph-add-expr eg '(- x x)))
          (id-diff (egraph-add-expr eg '(- x y))))
      (declare (ignore id-same id-diff))
      (let ((matches (match-all-classes '(- ?a ?a) eg)))
        (assert-equal (length matches) 1)
        (let ((subst (match-subst (first matches))))
          (assert-true (assoc '?a subst)))))))

(deftest test-simple-saturation-extract
  (let ((eg (make-egraph))
        (rb (make-rulebase)))
    (add-rule rb (defrule ring-add-zero (+ ?x 0) ?x))
    (let ((root (egraph-add-expr eg '(+ (+ a 0) 0))))
      (saturate eg rb)
      (let ((best (extract-best eg root :cost-model :ast-size)))
        (assert-equal best 'a)))))

(defun assert-canonical-egraph-index (eg)
  (let ((uf (athanor::egraph-union-find eg))
        (hc (athanor::egraph-hash-cons eg)))
    (assert-equal (athanor::hc-count hc) (egraph-node-count eg))
    (dolist (entry (athanor::hc-entries hc))
      (let ((node (car entry)) (id (cdr entry)))
        (assert-true (enode-equal-p node (athanor::canonicalize-enode node uf)))
        (assert-equal id (athanor::egraph-find eg id))))
    (maphash
     (lambda (id ec)
       (dolist (node (athanor::eclass-nodes ec))
         (assert-equal (athanor::hc-lookup hc node) id)
         (loop for child across (athanor::enode-children node)
               for child-class = (athanor::get-eclass eg child)
               do (assert-true
                   (some (lambda (entry)
                           (and (= (cdr entry) id)
                                (enode-equal-p (car entry) node)))
                         (athanor::eclass-parents child-class)))) ))
     (athanor::egraph-classes eg))))

(deftest test-rebuild-canonical-index-after-successive-merges
  (let ((eg (make-egraph)))
    (let* ((a (egraph-add-expr eg 'a))
           (b (egraph-add-expr eg 'b))
           (c (egraph-add-expr eg 'c))
           (fa (egraph-add-expr eg '(f a z)))
           (fb (egraph-add-expr eg '(f b z)))
           (fc (egraph-add-expr eg '(f c z)))
           (ga (egraph-add-expr eg '(g (f a z))))
           (gb (egraph-add-expr eg '(g (f b z))))
           (gc (egraph-add-expr eg '(g (f c z)))))
      (egraph-merge eg a b)
      (egraph-rebuild eg)
      (assert-true (in-same-class-p eg fa fb))
      (assert-true (in-same-class-p eg ga gb))
      (assert-false (in-same-class-p eg ga gc))
      (assert-canonical-egraph-index eg)
      (egraph-merge eg c a)
      (egraph-rebuild eg)
      (assert-true (in-same-class-p eg fa fc))
      (assert-true (in-same-class-p eg ga gc))
      (assert-canonical-egraph-index eg)
      (let ((count (egraph-node-count eg)))
        (egraph-add-expr eg '(g (f b z)))
        (egraph-rebuild eg)
        (assert-equal count (egraph-node-count eg))
        (assert-canonical-egraph-index eg)))))


(deftest test-constant-analysis-materializes-new-terms
  (let ((eg (make-egraph :analysis (athanor::make-constant-fold-analysis))))
    ;; Even without a rewrite merge, analysis facts must produce a literal
    ;; representative and participate in structural congruence.
    (let ((root (egraph-add-expr eg '(+ 2 (* 3 4))))
          (literal (egraph-add-expr eg 14)))
      (egraph-rebuild eg)
      (assert-true (in-same-class-p eg root literal))
      (assert-equal (extract-best eg root) 14)
      (assert-canonical-egraph-index eg))))

(deftest test-constant-analysis-propagates-through-existing-parents
  (loop for n from -16 to 16
        do (let* ((eg (make-egraph :analysis (athanor::make-constant-fold-analysis)))
                  (root (egraph-add-expr eg '(* (+ a 2) (+ a 2))))
                  (parent (egraph-add-expr eg '(- (* (+ a 2) (+ a 2)) 7)))
                  (a (egraph-add-expr eg 'a))
                  (literal (egraph-add-expr eg n))
                  (expected (* (+ n 2) (+ n 2))))
             (egraph-rebuild eg)
             (assert-true (null (athanor::eclass-data (athanor::get-eclass eg root))))
             (egraph-merge eg a literal)
             (egraph-rebuild eg)
             (assert-equal (athanor::eclass-data (athanor::get-eclass eg root)) expected)
             (assert-equal (extract-best eg root) expected)
             (assert-equal (extract-best eg parent) (- expected 7))
             (assert-canonical-egraph-index eg))))

(deftest test-constant-analysis-shared-chain-and-undefined-control
  (let* ((eg (make-egraph :analysis (athanor::make-constant-fold-analysis)))
         (base (egraph-add-expr eg 'a))
         (root base)
         (ids (list base)))
    ;; Shared pair children exercise reverse-edge deduplication. The term
    ;; expands exponentially as a tree, but the native e-graph is compact.
    (dotimes (i 20)
      (setf root (athanor::egraph-add eg (make-enode '+ (vector root root))))
      (push root ids))
    (let ((invalid (egraph-add-expr eg '(/ a 0))))
      (egraph-rebuild eg)
      (egraph-merge eg base (egraph-add-expr eg 1))
      (egraph-rebuild eg)
      (loop for id in (reverse ids)
            for expected = 1 then (* 2 expected)
            do (assert-equal (athanor::eclass-data (athanor::get-eclass eg id)) expected))
      ;; Do not print an exponentially expanded counterexample on failure.
      (assert-true (eql (athanor::eclass-data (athanor::get-eclass eg root)) (expt 2 20)))
      (when (eql (athanor::eclass-data (athanor::get-eclass eg root)) (expt 2 20))
        (assert-true (eql (extract-best eg root) (expt 2 20))))
      (assert-true (null (athanor::eclass-data (athanor::get-eclass eg invalid))))
      (assert-canonical-egraph-index eg))))

(deftest test-constant-analysis-undefined-host-arithmetic
  ;; Unsupported domains and trapped host arithmetic cannot invalidate
  ;; otherwise well-formed e-graphs or fabricate a literal.
  (dolist (expr '((expt 0 -1) (exp 10000d0)
                  (sqrt #c(1 2)) (log #c(1 2)) (mod #c(1 2) 3)
                  (/ 1 0)))
    (let* ((eg (make-egraph :analysis (athanor::make-constant-fold-analysis)))
           (root (egraph-add-expr eg expr))
           (valid (egraph-add-expr eg '(+ 2 (* 3 4)))))
      (egraph-rebuild eg)
      (assert-true (null (athanor::eclass-data (athanor::get-eclass eg root))))
      (assert-equal (extract-best eg valid) 14)
      (assert-canonical-egraph-index eg))))

(deftest test-conflicting-constant-facts-refuse-extraction
  ;; Contradictory rewrites/assumptions do not define a valid optimization.
  ;; The outcome must not depend on which class becomes the UF root.
  (dolist (order '((2 3) (3 2)))
    (let* ((eg (make-egraph :analysis (athanor::make-constant-fold-analysis)))
           (x (egraph-add-expr eg 'x))
           (derived (egraph-add-expr eg '(+ x 1))))
      (egraph-merge eg x (egraph-add-expr eg (first order)))
      (egraph-rebuild eg)
      (assert-equal (extract-best eg derived) (1+ (first order)))
      (let ((rejected nil))
        (handler-case
            (progn
              (egraph-merge eg x (egraph-add-expr eg (second order)))
              (egraph-rebuild eg)
              (extract-best eg derived))
          (athanor::athanor-error () (setf rejected t)))
        (assert-true rejected)
        (assert-equal (athanor::eclass-data (athanor::get-eclass eg x))
                      :conflicting-constants)
        (assert-equal (athanor::eclass-data (athanor::get-eclass eg derived))
                      :conflicting-constants)
        (assert-canonical-egraph-index eg)))))

(deftest test-extraction-bounds-expanded-shared-tree
  (let* ((eg (make-egraph))
         (leaf (egraph-add-expr eg 'x))
         (root leaf)
         (ids (list leaf)))
    ;; A compact shared DAG is cheap under :ast-depth but its expanded AST
    ;; doubles at every layer. A budget check must count repeated child uses.
    (dotimes (i 8)
      (setf root (athanor::egraph-add eg (make-enode 'pair (vector root root))))
      (push root ids))
    (egraph-rebuild eg)
    (let ((rejected nil))
      (progv '(athanor::*extraction-output-node-limit*) '(100)
        (handler-case
            (extract-best eg root :cost-model :ast-depth)
          (athanor::athanor-error () (setf rejected t))))
      (assert-true rejected))
    (labels ((tree-size (expr)
               (if (atom expr) 1
                   (1+ (reduce #'+ (mapcar #'tree-size (cdr expr)))))))
      (loop for id in (reverse ids)
            for expected = 1 then (1+ (* 2 expected))
            do (progv '(athanor::*extraction-output-node-limit*) (list expected)
                 (assert-equal (tree-size (extract-best eg id :cost-model :ast-depth)) expected))))
    ;; This count would exceed memory if materialized. The selected graph
    ;; is small and the preflight must stop before reconstruction.
    (when (boundp 'athanor::*extraction-output-node-limit*)
      (let ((huge root) (rejected nil))
        (dotimes (i 32)
          (setf huge (athanor::egraph-add eg (make-enode 'pair (vector huge huge)))))
        (egraph-rebuild eg)
        (progv '(athanor::*extraction-output-node-limit*) '(1000)
          (handler-case (extract-best eg huge :cost-model :ast-depth)
            (athanor::athanor-error () (setf rejected t))))
        (assert-true rejected)))))


(deftest test-deep-selected-tree-reconstruction-is-stack-independent
  (let* ((eg (make-egraph))
         (root (egraph-add-expr eg 'x))
         (depth 12000))
    ;; A long selected chain fits the materialized node budget. Build the
    ;; e-graph directly so this tests extraction rather than Lisp parsing.
    (dotimes (i depth)
      (setf root (athanor::egraph-add eg (make-enode 'wrap (vector root)))))
    (let ((start (get-internal-real-time)))
      (multiple-value-bind (output cost)
          (extract-best eg root :cost-model :ast-depth)
        (assert-equal cost (1+ depth))
        (let ((cursor output) (count 0))
          (loop while (consp cursor)
                do (unless (and (eq (car cursor) 'wrap)
                                (consp (cdr cursor)) (null (cddr cursor)))
                     (error "Invalid unary output node at depth ~D" count))
                   (incf count)
                   (setf cursor (second cursor)))
          (assert-equal count depth)
          (assert-equal cursor 'x)
          (format t "~&Selected unary chain: ~D nodes, native extraction ~,3F seconds~%"
                  (1+ count) (/ (- (get-internal-real-time) start)
                                 (float internal-time-units-per-second))))))))

(deftest test-materialized-shared-children-remain-distinct-and-ordered
  (let* ((eg (make-egraph))
         (x (egraph-add-expr eg '(wrap x)))
         (y (egraph-add-expr eg 'y))
         (root (athanor::egraph-add eg (make-enode 'triple (vector x y x))))
         (output (extract-best eg root)))
    (assert-equal output '(triple (wrap x) y (wrap x)))
    ;; Materialization produces distinct list occurrences, not shared
    ;; mutable AST nodes, even when the selected e-node DAG shares a child.
    (assert-false (eq (second output) (fourth output)))
    (setf (second (second output)) 'changed)
    (assert-equal (fourth output) '(wrap x))))

(deftest test-structural-key-comparison-shared-prefix
  ;; Two independently constructed compact DAGs have the same unfolded
  ;; prefix. The subsequent distinct child determines their order.
  (let ((a (list "leaf")) (b (list "leaf")) (depth 26))
    (dotimes (i depth)
      (setf a (list "pair" a a)
            b (list "pair" b b)))
    (let* ((left (list "outer" a (list "a")))
           (right (list "outer" b (list "b")))
           (completed nil))
      #+sbcl
      (handler-case
          (sb-ext:with-timeout 2
            (setf completed (athanor::extraction-key-less-p left right)))
        (sb-ext:timeout () (format t "~&Shared key comparison exhausted bounded 2s guard~%")))
      #-sbcl
      (setf completed (athanor::extraction-key-less-p left right))
      (assert-true completed "A compact shared prefix must not require expansion")
      (when completed
        (assert-false (athanor::extraction-key-less-p right left))
        (assert-false (athanor::extraction-key-less-p a b))
        (assert-false (athanor::extraction-key-less-p b a))
        (multiple-value-bind (order visits) (athanor::extraction-key-order left right)
          (assert-equal order -1)
          (assert-equal visits (+ depth 3))
          (format t "~&Shared prefix: ~D distinct uncached pairs at depth ~D~%" visits depth))))))

(deftest test-structural-key-order-agrees-with-literal-small-tree
  ;; Literal recursive three-way oracle on small independent trees. It
  ;; does not consult memo entries or the optimized work stack.
  (labels ((literal (a b)
             (cond ((string< (first a) (first b)) -1)
                   ((string> (first a) (first b)) 1)
                   (t (loop for x in (rest a) for y in (rest b)
                            for c = (literal x y) unless (zerop c) return c
                            finally (return (signum (- (length (rest a))
                                                       (length (rest b))))))))))
    (let ((keys (list (list "a") (list "b") (list "a" (list "a"))
                      (list "a" (list "b")) (list "a" (list "a") (list "b"))
                      (list "a" (list "a") (list "a")))))
      (dolist (a keys)
        (dolist (b keys)
          (assert-equal (not (null (athanor::extraction-key-less-p a b)))
                        (minusp (literal a b))))))))

(deftest test-structural-key-order-deep-nonidentical-chains
  (let ((a (list "a")) (b (list "b")) (depth 12000))
    (dotimes (i depth)
      (setf a (list "wrap" a) b (list "wrap" b)))
    (multiple-value-bind (order visits) (athanor::extraction-key-order a b)
      (assert-equal order -1)
      (assert-equal visits (1+ depth)))))
