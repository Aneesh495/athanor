;;;; extract.lisp - AST Extraction Under Customizable Hardware and Structural Cost Models

(in-package #:athanor)

(defparameter +cost-infinity+ 1.0d12
  "Sentinel representation for unreachable or cyclic e-nodes during extraction.")

(defun operator-latency (op)
  "Estimated hardware latency in clock cycles for elementary arithmetic operators."
  (case op
    ((+ - logand logior logxor not ash) 1)
    ((*) 3)
    ((/ mod) 15)
    ((sqrt) 10)
    ((sin cos tan exp log) 30)
    ((matmul) 100)
    ((gemm) 50)
    (otherwise 1)))

(defun enode-cost (node child-costs model)
  "Calculate cost of NODE given the costs of its children under the designated MODEL."
  (declare (type enode node)
           (type list child-costs)
           (type keyword model))
  (case model
    (:ast-depth
     (if child-costs
         (1+ (reduce #'max child-costs))
         1))
    (:latency
     (let ((base (operator-latency (enode-op node))))
       (+ base (reduce #'+ child-costs :initial-value 0))))
    (:gpu-fused
     (let ((base (case (enode-op node)
                   (gemm 20)
                   (matmul 80)
                   (otherwise (operator-latency (enode-op node))))))
       (+ base (reduce #'+ child-costs :initial-value 0))))
    (otherwise
     ;; Default: :ast-size
     (1+ (reduce #'+ child-costs :initial-value 0)))))

(defun extraction-key-order (a b)
  "Three-way lexicographic comparison of finite immutable structural DAG keys.
   The second value counts uncached distinct pair visits for verification."
  (let ((work (list (list :compare a b)))
        (equal-pairs (make-hash-table :test 'eq))
        (visits 0))
    ;; A first unequal operator or child determines the entire order.
    ;; Cache only proven equality after the child lists are exhausted.
    (loop while work
          do (destructuring-bind (kind x y) (pop work)
               (ecase kind
                 (:compare
                  (let ((known (gethash x equal-pairs)))
                    (unless (or (eq x y) (and known (gethash y known)))
                      (incf visits)
                      (cond ((string< (car x) (car y))
                             (return-from extraction-key-order (values -1 visits)))
                            ((string> (car x) (car y))
                             (return-from extraction-key-order (values 1 visits)))
                            (t (push (list :remember x y) work)
                               (push (list :children (cdr x) (cdr y)) work))))))
                 (:children
                  (cond ((and (null x) (null y)) nil)
                        ((null x) (return-from extraction-key-order (values -1 visits)))
                        ((null y) (return-from extraction-key-order (values 1 visits)))
                        (t (push (list :children (cdr x) (cdr y)) work)
                           (push (list :compare (car x) (car y)) work))))
                 (:remember
                  (let ((known (or (gethash x equal-pairs)
                                   (setf (gethash x equal-pairs)
                                         (make-hash-table :test 'eq)))))
                    (setf (gethash y known) t))))))
    (values 0 visits)))

(defun extraction-key-less-p (a b)
  "Compare immutable structural keys without expanding shared subexpressions."
  (minusp (extraction-key-order a b)))

(defun compute-extraction-costs (eg model)
  "Compute the minimum cost and best representative e-node for every e-class in EG."
  (declare (type egraph eg)
           (type keyword model))
  (let ((best-costs (make-hash-table :test 'eql))
        (best-nodes (make-hash-table :test 'eql))
        (changed t)
        (iter 0)
        (max-iters (* 2 (egraph-class-count eg))))
    ;; Initialize all class costs to infinity
    (maphash (lambda (root-id ec)
               (declare (ignore ec))
               (setf (gethash root-id best-costs) +cost-infinity+)
               (setf (gethash root-id best-nodes) nil))
             (egraph-classes eg))

    ;; Fixed-point dynamic programming relaxation loop
    (loop while (and changed (< iter max-iters))
          do (setf changed nil)
             (incf iter)
             (maphash (lambda (root-id ec)
                        (dolist (node (eclass-nodes ec))
                          (let ((children (enode-children node))
                                (all-finite t)
                                (child-costs nil))
                            (loop for i from 0 below (length children)
                                  for child-id of-type e-id = (egraph-find eg (aref children i))
                                  for c = (gethash child-id best-costs)
                                  do (if (or (null c) (>= c +cost-infinity+))
                                         (progn (setf all-finite nil) (return))
                                         (push c child-costs)))
                            (when all-finite
                              (let ((cand-cost (enode-cost node (nreverse child-costs) model))
                                    (curr-cost (gethash root-id best-costs)))
                                (when (< cand-cost curr-cost)
                                  (setf (gethash root-id best-costs) cand-cost)
                                  (setf (gethash root-id best-nodes) node)
                                  (setf changed t)))))))
                      (egraph-classes eg)))
    ;; Once costs stabilize, choose tied representatives from finalized child
    ;; keys. All supported cost models are strictly increasing over each child,
    ;; so ascending cost order is a topological order for optimal edges.
    (let ((keys (make-hash-table :test 'eql))
          (roots (sort (loop for id being the hash-keys of best-costs
                             when (< (gethash id best-costs) +cost-infinity+)
                             collect id)
                       (lambda (a b)
                         (let ((ca (gethash a best-costs)) (cb (gethash b best-costs)))
                           (or (< ca cb) (and (= ca cb) (< a b))))))))
      (dolist (id roots)
        (let ((best-key nil) (chosen nil))
          (dolist (node (eclass-nodes (gethash id (egraph-classes eg))))
            (let* ((children (map 'list (lambda (child) (egraph-find eg child))
                                  (enode-children node)))
                   (child-keys (mapcar (lambda (child) (gethash child keys)) children)))
              (when (and (every #'identity child-keys)
                         (= (gethash id best-costs)
                            (enode-cost node
                                        (mapcar (lambda (child) (gethash child best-costs)) children)
                                        model)))
                (let ((key (cons (prin1-to-string (enode-op node)) child-keys)))
                  (when (or (null best-key) (extraction-key-less-p key best-key))
                    (setf best-key key chosen node))))))
          (when chosen
            (setf (gethash id keys) best-key
                  (gethash id best-nodes) chosen)))))
    (values best-costs best-nodes)))


(defparameter *extraction-output-node-limit* 1000000
  "Maximum number of nodes in the materialized output tree, independent of cost.")

(defun check-extraction-output-size (eg root best-costs best-nodes)
  "Count the selected expression tree over its compact DAG before reconstruction.
   Repeated child references count repeatedly; unrelated classes are ignored."
  (unless (and (integerp *extraction-output-node-limit*)
               (plusp *extraction-output-node-limit*))
    (error 'athanor-error :message "Extraction output node limit must be a positive integer"))
  (let ((seen (make-hash-table :test 'eql))
        (counts (make-hash-table :test 'eql))
        (work (list root))
        (reachable nil))
    (loop while work
          do (let ((id (egraph-find eg (pop work))))
               (unless (gethash id seen)
                 (let ((node (gethash id best-nodes)))
                   (unless node
                     (error 'athanor-error :message "Unable to extract finite selected term"))
                   (setf (gethash id seen) t)
                   (push id reachable)
                   (loop for child across (enode-children node)
                         do (push child work))))))
    ;; Every supported cost model strictly increases over a child, so
    ;; selected representatives form a DAG in ascending cost order.
    (setf reachable (sort reachable #'< :key (lambda (id) (gethash id best-costs))))
    (dolist (id reachable)
      (let ((size 1))
        (loop for child across (enode-children (gethash id best-nodes))
              for cid = (egraph-find eg child)
              for child-size = (gethash cid counts)
              do (unless child-size
                   (error 'cycle-detected-error :cycle-node cid))
                 (incf size child-size)
                 ;; Saturate by rejection before a huge bignum or AST exists.
                 (when (> size *extraction-output-node-limit*)
                   (error 'athanor-error
                          :message (format nil "Selected output AST exceeds node limit ~D"
                                           *extraction-output-node-limit*))))
        (setf (gethash id counts) size)))
    (gethash root counts)))

(defun materialize-selected-tree (eg root best-nodes)
  "Reconstruct a size-certified selected DAG as an independent AST.
   Integer tasks visit class IDs; cons tasks assemble an operator and its arity."
  (let ((work (list root))
        (results nil))
    (loop while work
          do (let ((task (pop work)))
               (if (consp task)
                 (let ((arguments nil))
                   ;; The last completed child is on top of RESULTS.
                   ;; Pushing popped children restores the original order.
                   (dotimes (i (cdr task))
                     (push (pop results) arguments))
                   (push (cons (car task) arguments) results))
                 (let* ((id (egraph-find eg task))
                        (node (gethash id best-nodes)))
                   (unless node
                     (error 'athanor-error :message "Missing size-certified representative"))
                   (let* ((children (enode-children node))
                          (arity (length children))
                          (op (enode-op node)))
                     (if (zerop arity)
                         (push op results)
                         (progn
                           (push (cons op arity) work)
                           ;; LIFO visits the leftmost child first.
                           (loop for i downfrom (1- arity) to 0
                                 do (push (aref children i) work)))))))))
    (unless (and results (null (cdr results)))
      (error 'athanor-error :message "Invalid materialized AST stack"))
    (first results)))

(defun extract-best-from-class (eg class-id &key (cost-model :ast-size))
  "Reconstruct the optimal S-expression representing CLASS-ID under COST-MODEL."
  (declare (type egraph eg)
           (type e-id class-id)
           (type keyword cost-model))
  ;; Extraction is a certificate of equivalence only for a consistent
  ;; graph. Rebuild dirty facts first, and reject any contradictory
  ;; constant class rather than selecting an arbitrary literal.
  (when (typep (egraph-analysis eg) 'constant-fold-analysis)
    (egraph-rebuild eg)
    (when (loop for ec being the hash-values of (egraph-classes eg)
                thereis (eq (eclass-data ec) :conflicting-constants))
      (error 'athanor-error :message "Contradictory constant facts in e-graph")))
  (multiple-value-bind (best-costs best-nodes)
      (compute-extraction-costs eg cost-model)
    (let ((root (egraph-find eg class-id)))
      (check-extraction-output-size eg root best-costs best-nodes)
      ;; The size certificate checked all selected edges in strictly
      ;; increasing cost order. No recursive ancestor scan is needed.
      (values (materialize-selected-tree eg root best-nodes)
              (gethash root best-costs)))))


(defun extract-best (eg class-id &key (cost-model :ast-size))
  "Convenience wrapper for extract-best-from-class."
  (extract-best-from-class eg class-id :cost-model cost-model))

(defun saturate-expr (expr rb &key (cost-model :ast-size)
                                   (max-iterations *max-iterations*)
                                   (analysis nil)
                                   (verbose *verbose*))
  "Convenience pipeline: build e-graph from EXPR, saturate under RB, and extract optimal term.
   Returns (values optimal-expr saturation-report)."
  (let ((eg (make-egraph :analysis analysis)))
    (let ((root-id (egraph-add-expr eg expr)))
      (let ((report (saturate eg rb :max-iterations max-iterations :verbose verbose)))
        (let ((optimal (extract-best eg root-id :cost-model cost-model)))
          (values optimal report))))))
