;;;; rebuild.lisp - Congruence Invariant Maintenance

(in-package #:athanor)

(defun rebuild-step (eg class-id)
  "Recompute the dirty canonical class's analysis and propagate new facts."
  (let ((ec (get-eclass eg class-id))
        (analysis (egraph-analysis eg)))
    (when (and ec analysis)
      (let ((before (eclass-data ec)))
        ;; Each node is re-evaluated with the current canonical child facts.
        ;; Join with existing facts to preserve the monotone lattice order.
        (dolist (node (eclass-nodes ec))
          (setf (eclass-data ec)
                (analysis-join analysis (eclass-data ec)
                               (analysis-make analysis node eg))))
        (setf (eclass-data ec) (analysis-modify analysis ec eg))
        (unless (equal before (eclass-data ec))
          (dolist (parent (eclass-parents ec))
            (push (cdr parent) (egraph-worklist eg))))))))

(defun egraph-rebuild (eg)
  "Reconstruct canonical structural and reverse indexes to a congruence fixed point.
   Never publish a partially rebuilt index as clean."
  (declare (type egraph eg))
  (unless (or (egraph-worklist eg) (not (egraph-clean-p eg)))
    (return-from egraph-rebuild t))
  (let ((uf (egraph-union-find eg))
        (hc (egraph-hash-cons eg))
        (classes (egraph-classes eg)))
    (loop
      (let ((todo (remove-duplicates
                   (mapcar (lambda (id) (uf-find uf id)) (egraph-worklist eg))))
            (collisions nil))
        (setf (egraph-worklist eg) nil)
        (dolist (id todo) (rebuild-step eg id))
        ;; Canonicalize every surviving node and rebuild the hash index.
        ;; Collect collisions before changing the classes table.
        (hc-clear hc)
        (maphash
         (lambda (id ec)
           (let ((seen (make-hash-table :test #'enode-equal-p :hash-function #'enode-hash))
                 (canon-nodes nil))
             (dolist (node (eclass-nodes ec))
               (let ((canon (canonicalize-enode node uf)))
                 (unless (gethash canon seen)
                   (setf (gethash canon seen) t)
                   (push canon canon-nodes)
                   (let ((other (hc-lookup hc canon)))
                     (if other
                         (unless (= id other) (push (cons id other) collisions))
                         (hc-insert hc canon id))))))
             (setf (eclass-nodes ec) (nreverse canon-nodes))))
         classes)
        (dolist (pair collisions)
          (egraph-merge eg (car pair) (cdr pair)))
        (unless (or collisions (egraph-worklist eg))
          ;; The fixed-point hash index has exactly one owner for each node.
          ;; Rebuild reverse edges from that same canonical node set.
          (maphash (lambda (id ec) (declare (ignore id))
                     (setf (eclass-parents ec) nil))
                   classes)
          (maphash
           (lambda (id ec)
             (dolist (node (eclass-nodes ec))
               ;; One reverse edge per distinct child, even for f(x,x).
               (let ((seen (make-hash-table :test 'eql)))
                 (loop for child across (enode-children node)
                       unless (gethash child seen)
                         do (setf (gethash child seen) t)
                            (let ((child-class (gethash child classes)))
                              (when child-class
                                (push (cons node id) (eclass-parents child-class))))))))
           classes)
          (setf (egraph-clean-p eg) t)
          (return t))))))
