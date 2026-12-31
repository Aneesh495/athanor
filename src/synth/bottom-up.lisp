;;;; bottom-up.lisp - Component-Based Bottom-Up Enumerative Program Synthesis

(in-package #:athanor)

(defun satisfies-examples-p (term examples)
  "Return T if TERM evaluates to the expected output for all input-output EXAMPLES."
  (every (lambda (ex)
           (let* ((env (car ex))
                  (expected (cdr ex))
                  (actual (eval-term term env)))
             (and (not (eq actual :error))
                  (equal actual expected))))
         examples))

(defun cartesian-product (lists)
  "Compute the Cartesian product of a list of lists."
  (if (null lists)
      (list nil)
      (let ((rest-prod (cartesian-product (cdr lists)))
            (first-list (car lists)))
        (mapcan (lambda (x)
                  (mapcar (lambda (p) (cons x p)) rest-prod))
                first-list))))

(defun bottom-up-synthesize (grammar examples &key (max-depth *synthesis-max-depth*)
                                                   (timeout-seconds *synthesis-timeout-seconds*)
                                                   (start-symbol 'expr))
  "Synthesize a term derivable from START-SYMBOL and satisfying EXAMPLES.
   Observational pruning is local to each grammar nonterminal."
  (let* ((test-inputs (mapcar #'car examples))
         (oe-by-lhs (make-hash-table :test 'eq))
         (term-bank (make-hash-table :test 'eq))
         (start-time (get-internal-real-time)))
    (labels ((table-for (lhs)
               (or (gethash lhs oe-by-lhs)
                   (setf (gethash lhs oe-by-lhs)
                         (make-oe-table :test-inputs test-inputs))))
             (catalog (lhs term)
               (multiple-value-bind (canon novel-p)
                   (oe-lookup-or-insert (table-for lhs) term)
                 (declare (ignore canon))
                 (when (and novel-p (eq lhs start-symbol)
                            (satisfies-examples-p term examples))
                   (return-from bottom-up-synthesize term))
                 novel-p)))
      ;; Level 1: keep a representative for every observed signature in
      ;; each nonterminal. Only a start-language term can be a solution.
      (maphash (lambda (lhs prods)
                 (dolist (p prods)
                   (when (null (prod-rhs-types p))
                     (let ((term (prod-op p)))
                       (when (catalog lhs term)
                         (push term (gethash lhs term-bank)))))))
               (grammar-productions grammar))

      ;; Iterative deepening: all children come from previously completed
      ;; levels. Commit new representatives to their own nonterminal only
      ;; after enumerating the entire current level.
      (loop for depth from 2 to max-depth
            do (let ((elapsed (/ (- (get-internal-real-time) start-time)
                                 (float internal-time-units-per-second 1.0))))
                 (when (> elapsed timeout-seconds)
                   (error 'synthesis-exhausted-error :specification examples))

                 (let ((new-terms-at-depth nil))
                   (maphash
                    (lambda (lhs prods)
                      (dolist (p prods)
                        (when (prod-rhs-types p)
                          (let* ((op (prod-op p))
                                 (arg-types (prod-rhs-types p))
                                 (arg-lists (mapcar (lambda (tp) (gethash tp term-bank))
                                                   arg-types)))
                            (when (every #'identity arg-lists)
                              (dolist (args (cartesian-product arg-lists))
                                (let ((term (cons op args)))
                                  (when (catalog lhs term)
                                    (push (cons lhs term) new-terms-at-depth)))))))))
                    (grammar-productions grammar))

                   (unless new-terms-at-depth
                     (return))
                   (dolist (entry new-terms-at-depth)
                     (push (cdr entry) (gethash (car entry) term-bank)))))))

    (error 'synthesis-exhausted-error :specification examples)))
