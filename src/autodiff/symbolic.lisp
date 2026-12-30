;;;; symbolic.lisp - Source-to-Source Reverse-Mode Symbolic Differentiation

(in-package #:athanor)

;; Build the same right-associated product derivative without repeatedly
;; scanning the shrinking argument list or recursively expanding a flat product.
;; Derivatives of individual operands are evaluated left to right, preserving
;; validation order. The suffix products share immutable construction tails.
(defun diff-symbolic-product (args wrt-var)
  (if (null args)
      (values 0 0)
      (let* ((operands (reverse args))
             (derivatives (reverse
                           (mapcar (lambda (a) (diff-symbolic a wrt-var)) args)))
             (right (pop operands))
             (right-derivative (pop derivatives))
             (suffix (list right))
             (steps 0))
        (dolist (left operands)
          (setf right-derivative
                (list '+ (list '* (pop derivatives) right)
                      (list '* left right-derivative)))
          (push left suffix)
          (setf right (cons '* suffix))
          (incf steps))
        (values right-derivative steps))))

(defun diff-symbolic (expr wrt-var)
  "Generate the exact analytical symbolic derivative S-expression d(EXPR)/d(WRT-VAR)."
  (cond
    ;; Constant numbers differentiate to 0
    ((numberp expr) 0)

    ;; Variables: 1 if target variable, 0 otherwise
    ((symbolp expr)
     (if (eq expr wrt-var) 1 0))

    ;; Compound mathematical expressions
    ((consp expr)
     (let ((op (car expr))
           (args (cdr expr)))
       (when (and (member op '(sin cos tan exp log sqrt))
                  (/= (length args) 1))
         (error 'athanor-error :message "Unary function requires exactly one operand"))
       (when (and (eq op 'expt) (/= (length args) 2))
         (error 'athanor-error :message "Power requires exactly two operands"))
       (case op
         (+
          (cons '+ (mapcar (lambda (a) (diff-symbolic a wrt-var)) args)))

         (-
          (unless args (error 'athanor-error :message "Subtraction requires an operand"))
          (cons '- (mapcar (lambda (a) (diff-symbolic a wrt-var)) args)))

         (* (nth-value 0 (diff-symbolic-product args wrt-var)))

         (/
          (case (length args)
            (0 (error 'athanor-error :message "Division requires an operand"))
            (1 (diff-symbolic (list '/ 1 (first args)) wrt-var))
            (2 (let ((u (first args))
                     (v (second args)))
                 (list '/
                       (list '-
                             (list '* (diff-symbolic u wrt-var) v)
                             (list '* u (diff-symbolic v wrt-var)))
                       (list 'expt v 2))))
            (otherwise
             (diff-symbolic
              (reduce (lambda (a b) (list '/ a b)) args)
              wrt-var))))

         (sin
          (let ((u (first args)))
            (list '* (list 'cos u) (diff-symbolic u wrt-var))))

         (cos
          (let ((u (first args)))
            (list '* (list '- (list 'sin u)) (diff-symbolic u wrt-var))))

         (tan
          (let ((u (first args)))
            (list '* (list '+ 1 (list 'expt (list 'tan u) 2))
                  (diff-symbolic u wrt-var))))

         (exp
          (let ((u (first args)))
            (list '* (list 'exp u) (diff-symbolic u wrt-var))))

         (log
          (let ((u (first args)))
            (list '/ (diff-symbolic u wrt-var) u)))

         (sqrt
          (let ((u (first args)))
            (list '/ (diff-symbolic u wrt-var)
                  (list '* 2 (list 'sqrt u)))))

         (expt
          (let ((u (first args))
                (n (second args)))
            (if (numberp n)
                (if (zerop n) 0
                    (list '* n
                      (list '* (list 'expt u (- n 1))
                            (diff-symbolic u wrt-var))))
                ;; General power rule: d/dx(u^v) = u^v * (v'*ln(u) + v*u'/u)
                (list '* (list 'expt u n)
                      (list '+ (list '* (diff-symbolic n wrt-var) (list 'log u))
                            (list '/ (list '* n (diff-symbolic u wrt-var)) u))))))

         (otherwise
          (error 'athanor-error :message (format nil "Unsupported symbolic differentiator operator: ~S" op))))))

    (t (error 'athanor-error :message (format nil "Invalid term for symbolic differentiation: ~S" expr)))))
