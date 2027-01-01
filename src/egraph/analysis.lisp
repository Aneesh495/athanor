;;;; analysis.lisp - E-Class Analysis Lattice Framework

(in-package #:athanor)

;; Default fallback methods
(defmethod analysis-make (analysis enode eg)
  (declare (ignore analysis enode eg))
  nil)

(defmethod analysis-join (analysis data1 data2)
  (declare (ignore analysis))
  (or data1 data2))

(defmethod analysis-modify (analysis ec eg)
  (declare (ignore analysis eg))
  (eclass-data ec))

;;; Constant Folding Analysis

(defclass constant-fold-analysis ()
  ()
  (:documentation "E-class analysis that computes and propagates compile-time constant values."))

(defun make-constant-fold-analysis ()
  "Construct a constant-folding e-class analysis pass instance."
  (make-instance 'constant-fold-analysis))


(defmethod analysis-make ((analysis constant-fold-analysis) (node enode) eg)
  (handler-case
      (let ((op (enode-op node))
        (children (enode-children node)))
    (cond
      ;; Conflict is the top of the constant lattice and must propagate
      ;; through already-materialized ancestors instead of preserving a stale
      ;; numeric value after a contradictory merge.
      ((some (lambda (id)
               (let ((ec (get-eclass eg id)))
                 (and ec (eq (eclass-data ec) :conflicting-constants))))
             children)
       :conflicting-constants)
      ;; Direct literal number
      ((numberp op) op)
      ;; Unary arithmetic operations
      ((= (length children) 1)
       (let* ((child-class (get-eclass eg (aref children 0)))
              (c-val (and child-class (eclass-data child-class))))
         (when (numberp c-val)
           (case op
             (- (- c-val))
             (abs (abs c-val))
             (sqrt (when (and (realp c-val) (>= c-val 0)) (sqrt c-val)))
             (sin (sin c-val))
             (cos (cos c-val))
             (exp (exp c-val))
             (log (when (and (realp c-val) (> c-val 0)) (log c-val)))
             (otherwise nil)))))
      ;; Binary arithmetic operations
      ((= (length children) 2)
       (let* ((c1 (get-eclass eg (aref children 0)))
              (c2 (get-eclass eg (aref children 1)))
              (v1 (and c1 (eclass-data c1)))
              (v2 (and c2 (eclass-data c2))))
         (when (and (numberp v1) (numberp v2))
           (case op
             (+ (+ v1 v2))
             (- (- v1 v2))
             (* (* v1 v2))
             (/ (unless (zerop v2) (/ v1 v2)))
             (mod (when (and (realp v1) (realp v2) (not (zerop v2))) (mod v1 v2)))
             (expt (expt v1 v2))
             (logand (and (integerp v1) (integerp v2) (logand v1 v2)))
             (logior (and (integerp v1) (integerp v2) (logior v1 v2)))
             (logxor (and (integerp v1) (integerp v2) (logxor v1 v2)))
             (ash (and (integerp v1) (integerp v2) (ash v1 v2)))
             (otherwise nil)))))
      (t nil)))
    ;; A domain/overflow trap means no constant fact is available. Do not
    ;; turn a failed host evaluation into equality or abandon the graph.
    (arithmetic-error () nil)))

(defmethod analysis-join ((analysis constant-fold-analysis) data1 data2)
  (cond
    ((or (eq data1 :conflicting-constants) (eq data2 :conflicting-constants))
     :conflicting-constants)
    ((null data1) data2)
    ((null data2) data1)
    ((and (numberp data1) (numberp data2) (= data1 data2)) data1)
    ;; A contradictory equality is not a choice between two constants.
    ;; Keep a monotone conflict fact, independent of union order.
    (t :conflicting-constants)))

(defmethod analysis-modify ((analysis constant-fold-analysis) (ec eclass) eg)
  (let ((val (eclass-data ec)))
    (when (numberp val)
      ;; Add constant literal node into this class if not already present
      (let ((const-node (make-enode val #())))
        (unless (member const-node (eclass-nodes ec) :test #'enode-equal-p)
          (add-enode-to-eclass ec const-node)
          (let ((hc (egraph-hash-cons eg)))
            (hc-insert hc const-node (eclass-id ec))))))
    val))
