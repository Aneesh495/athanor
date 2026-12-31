;;;; verifier.lisp - Formal Safety Contract Verification via Abstract Interpretation

(in-package #:athanor)

(defun verify-division-by-zero-free (expr env)
  "Check every potentially executed divisor with its lexical interval environment.
   Returns (values safe-p violating-subexpressions)."
  (let ((violations nil))
    (labels ((record-unknown (sub)
               (push (cons sub (make-interval +neg-inf+ +pos-inf+)) violations))
             (check-tree (sub local-env)
               (when (consp sub)
                 (let ((op (car sub)) (args (cdr sub)))
                   (cond
                     ((or (op-equal-p op 'let) (op-equal-p op 'let*))
                      (let ((bindings (first args)) (body (rest args))
                            (extended local-env)
                            (sequential (op-equal-p op 'let*)))
                        (if (and (valid-abstract-bindings-p bindings) body)
                            (progn
                              (dolist (binding bindings)
                                (let* ((scope (if sequential extended local-env))
                                       (value (second binding)))
                                  (check-tree value scope)
                                  (push (cons (first binding) (abstract-eval value scope)) extended)))
                              (dolist (form body) (check-tree form extended)))
                            (record-unknown sub))))
                     ((op-equal-p op '/)
                      (if (null args)
                          (record-unknown sub)
                          (dolist (denom (if (null (rest args)) args (rest args)))
                            (let ((denom-iv (abstract-eval denom local-env)))
                              (when (interval-contains-zero-p denom-iv)
                                (push (cons denom denom-iv) violations)))))
                      (dolist (arg args) (check-tree arg local-env)))
                     (t (dolist (arg args) (check-tree arg local-env))))))))
      (check-tree expr env)
      (values (null violations) (nreverse violations)))))

(defun verify-interval-bounds (expr env target-interval)
  "Statically prove that output of EXPR in abstract environment ENV is bounded within TARGET-INTERVAL.
   Returns (values satisfied-p computed-interval)."
  (let ((actual-iv (abstract-eval expr env)))
    (let ((satisfied (and (>= (interval-lo actual-iv) (interval-lo target-interval))
                          (<= (interval-hi actual-iv) (interval-hi target-interval)))))
      (values satisfied actual-iv))))

(defun verify-overflow-free-integer (expr env bit-width)
  "Statically prove that integer computation EXPR cannot overflow a twos-complement BIT-WIDTH integer.
   Returns (values safe-p computed-bounds)."
  (let* ((limit (expt 2 (1- bit-width)))
         (int-min (- limit))
         (int-max (1- limit))
         (target (make-interval int-min int-max)))
    (verify-interval-bounds expr env target)))
