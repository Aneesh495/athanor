;;;; tape.lisp - Reverse-Mode Execution Tape for Vectorized Computational Graphs

(in-package #:athanor)

(defstruct (tape-node (:constructor make-tape-node) (:conc-name tape-node-))
  "Single operation entry in a reverse-mode Wengert execution tape."
  (id 0 :type fixnum)
  (op nil :type symbol)
  (parents nil :type list)
  (primal 0.0d0 :type double-float)
  (adjoint 0.0d0 :type double-float))

(defstruct (ad-tape (:constructor make-ad-tape) (:conc-name ad-tape-))
  "Computational tape recording forward operations for subsequent reverse adjoint propagation."
  (nodes (make-array 64 :adjustable t :fill-pointer 0)
   :type vector)
  (last-output-id -1 :type fixnum))

(defun tape-push-node (tape op parents primal)
  "Record a newly computed node on the reverse tape."
  (let* ((nodes (ad-tape-nodes tape))
         (new-id (fill-pointer nodes)))
    ;; A reverse sweep visits only earlier nodes. Copy the parent list so
    ;; callers cannot mutate a valid topological edge after recording it.
    (unless (and (listp parents) (list-length parents)
                 (every (lambda (p) (and (typep p 'fixnum) (<= 0 p) (< p new-id))) parents))
      (error 'athanor-error :message "Tape parents must be earlier node IDs"))
    (let ((tn (make-tape-node :id new-id :op op :parents (copy-list parents)
                              :primal (coerce primal 'double-float))))
      (vector-push-extend tn nodes)
      new-id)))

(defun tape-backward (tape output-id)
  "Compute a fresh reverse gradient in reverse topological order from OUTPUT-ID."
  (let ((nodes (ad-tape-nodes tape)))
    (unless (and (typep output-id 'fixnum) (<= 0 output-id) (< output-id (length nodes)))
      (error 'athanor-error :message "Tape output must be a recorded node ID"))
    ;; Only the previously swept prefix can carry nonzero adjoints, since
    ;; all parents precede their nodes and appended nodes start at zero.
    ;; Clearing this prefix avoids scanning a potentially huge unused suffix.
    (loop for i from 0 to (ad-tape-last-output-id tape)
          do (setf (tape-node-adjoint (aref nodes i)) 0.0d0))
    ;; Record before the sweep so even a partially failed computation can be reset.
    (setf (ad-tape-last-output-id tape) output-id)
    ;; Seed the output adjoint with 1.0 (d(out)/d(out))
    (setf (tape-node-adjoint (aref nodes output-id)) 1.0d0)

    ;; Sweep backward from output down to inputs
    (loop for i from output-id downto 0
          for tn = (aref nodes i)
          for adj of-type double-float = (tape-node-adjoint tn)
          when (/= adj 0.0d0)
          do (let ((op (tape-node-op tn))
                   (parents (tape-node-parents tn)))
               (case op
                 (+
                  (dolist (p parents)
                    (incf (tape-node-adjoint (aref nodes p)) adj)))
                 (-
                  (unless parents
                    (error 'athanor-error :message "Subtraction requires an operand"))
                  (if (null (rest parents))
                      (decf (tape-node-adjoint (aref nodes (first parents))) adj)
                      (progn
                        (incf (tape-node-adjoint (aref nodes (first parents))) adj)
                        (dolist (p (rest parents))
                          (decf (tape-node-adjoint (aref nodes p)) adj)))))
                 (*
                  ;; The derivative at an occurrence is the product of all
                  ;; other occurrences. Prefix/suffix products use linear
                  ;; work and do not divide by an operand, including zero.
                  (let* ((n (length parents))
                         (prefix (make-array n :element-type 'double-float))
                         (product 1.0d0)
                         (suffix 1.0d0))
                    (loop for p in parents for i from 0 do
                      (setf (aref prefix i) product)
                      (when (< i (1- n))
                        (setf product (* product (tape-node-primal (aref nodes p))))))
                    (loop for p in (reverse parents) for i downfrom (1- n) do
                      (incf (tape-node-adjoint (aref nodes p))
                            (* adj (aref prefix i) suffix))
                      (when (> i 0)
                        (setf suffix (* suffix (tape-node-primal (aref nodes p))))))))
                 (sin
                  (let* ((p (first parents))
                         (v (tape-node-primal (aref nodes p))))
                    (incf (tape-node-adjoint (aref nodes p)) (* adj (cos v)))))
                 (cos
                  (let* ((p (first parents))
                         (v (tape-node-primal (aref nodes p))))
                    (incf (tape-node-adjoint (aref nodes p)) (* adj (- (sin v))))))
                 (exp
                  (let* ((p (first parents))
                         (v (tape-node-primal (aref nodes p))))
                    (incf (tape-node-adjoint (aref nodes p)) (* adj (exp v))))))))
    nodes))

(defun grad-reverse-counted (expr var-list env &key share-subexpressions)
  "Evaluate a scalar expression and return primal, gradient, and recorded node count.
The numeric gradient follows VAR-LIST order, with zero for absent variables.
Supports real constants, variables, variadic + - * and unary sin cos exp.
One native tape is recorded and swept; unsupported syntax is rejected.
Arithmetic uses double-float intermediates, not exact symbolic arithmetic."
  (unless (and (listp var-list) (list-length var-list) (every #'symbolp var-list))
    (error 'athanor-error :message "Gradient variables must be a list of symbols"))
  (let ((tape (make-ad-tape))
        (inputs (make-hash-table :test #'eq))
        (shared (when share-subexpressions (make-hash-table :test #'equal))))
    (labels ((primal (id)
               (tape-node-primal (aref (ad-tape-nodes tape) id)))
             (record (term)
               (if (and shared (consp term))
                   (multiple-value-bind (id present) (gethash term shared)
                     (if present id
                         (setf (gethash term shared) (record-new term))))
                   (record-new term)))
             (record-new (term)
               (cond
                 ((realp term) (tape-push-node tape 'constant nil term))
                 ((symbolp term)
                  (or (gethash term inputs)
                      (let ((binding (assoc term env :test #'eq)))
                        (unless (and binding (realp (cdr binding)))
                          (error 'athanor-error :message "Unbound or non-real gradient variable"))
                        (setf (gethash term inputs)
                              (tape-push-node tape 'input nil (cdr binding))))))
                 ((consp term)
                  (let ((op (car term)) (args (cdr term)))
                    (unless (and (listp args) (list-length args)
                                 (member op '(+ - * sin cos exp)))
                      (error 'athanor-error :message "Unsupported reverse-gradient expression"))
                    (when (or (and (eq op '-) (null args))
                              (and (member op '(sin cos exp)) (/= (length args) 1)))
                      (error 'athanor-error :message "Invalid reverse-gradient operator arity"))
                    (let* ((parents (mapcar #'record args))
                           (vals (mapcar #'primal parents))
                           (value (case op
                                    (+ (reduce #'+ vals :initial-value 0.0d0))
                                    (* (reduce #'* vals :initial-value 1.0d0))
                                    (- (if (rest vals) (reduce #'- vals) (- (first vals))))
                                    (sin (sin (first vals)))
                                    (cos (cos (first vals)))
                                    (exp (exp (first vals))))))
                      (tape-push-node tape op parents value))))
                 (t (error 'athanor-error :message "Invalid reverse-gradient term")))))
      (let* ((output (record expr))
             (nodes (tape-backward tape output)))
        (values (primal output)
                (mapcar (lambda (var)
                          (let ((id (gethash var inputs)))
                            (if id (tape-node-adjoint (aref nodes id)) 0.0d0)))
                        var-list)
                (length nodes))))))
 
(defun grad-reverse (expr var-list env &key (share-subexpressions nil))
  "Return the primal and gradient in VAR-LIST order. By default preserve the
original evaluation tape. With SHARE-SUBEXPRESSIONS, equal pure compound
expressions share a tape node; repeated adjoint edges accumulate normally.
The optional mode changes floating-point adjoint accumulation order and is
not a bit-identical numerical mode."
  (multiple-value-bind (value gradient count)
      (grad-reverse-counted expr var-list env :share-subexpressions share-subexpressions)
    (declare (ignore count))
    (values value gradient)))
