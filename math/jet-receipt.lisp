;;;; Detached canonical finite mathematical receipts; no Lisp reader on input.
(in-package #:athanor-finite-jet)

(defconstant +receipt-limit+ 1000000)

(defun decimal-rational (x)
  (if (integerp x) (format nil "~D" x)
      (format nil "~D/~D" (numerator x) (denominator x))))

(defun coefficient-line (coefficients)
  (format nil "~{~A~^ ~}" (map 'list #'decimal-rational coefficients)))

(defun split-field (text delimiter)
  (loop with start = 0
        for index = (position delimiter text :start start)
        collect (subseq text start index)
        while index do (setf start (1+ index))))

(defun parse-decimal (text)
  (unless (<= 1 (length text) 512) (error "Integer token exceeds receipt domain"))
  (let ((value (parse-integer text :radix 10 :junk-allowed nil)))
    (unless (string= text (format nil "~D" value))
      (error "Noncanonical decimal integer"))
    value))

(defun parse-rational-field (text)
  (let ((parts (split-field text #\/)))
    (case (length parts)
      (1 (parse-decimal (first parts)))
      (2 (let ((num (parse-decimal (first parts)))
               (den (parse-decimal (second parts))))
           (unless (> den 0) (error "Invalid denominator"))
           (let ((ratio (/ num den)))
             (unless (string= text (decimal-rational ratio))
               (error "Noncanonical ratio"))
             ratio)))
      (otherwise (error "Invalid rational token")))))

(defun parse-coefficients (line expected)
  (let ((fields (split-field line #\Space)))
    (unless (= (length fields) expected)
      (error "Unexpected coefficient count"))
    (map 'vector #'parse-rational-field fields)))

(defun reversion-receipt (forward inverse)
  (unless (jet-reversion-certificate-p forward inverse)
    (error "Invalid reversion witness"))
  (format nil "ATHANOR-FINITE-JET 1~%REVERSION~%~D~%~A~%~A~%"
          (jet-order forward)
          (coefficient-line (jet-coefficients forward))
          (coefficient-line (jet-coefficients inverse))))

(defun pade-receipt (jet numerator denominator n m)
  (unless (and (= (length numerator) (1+ n))
               (= (length denominator) (1+ m))
               (jet-pade-certificate-p jet numerator denominator n m))
    (error "Invalid finite Padé witness"))
  (format nil "ATHANOR-FINITE-JET 1~%PADE~%~D ~D ~D~%~A~%~A~%~A~%"
          (jet-order jet) n m
          (coefficient-line (jet-coefficients jet))
          (coefficient-line numerator) (coefficient-line denominator)))

(defun verify-jet-receipt (text)
  "Validate canonical text and exact finite identities from the supplied source.
   Does not invoke the inverse or Padé construction algorithm."
  (unless (and (stringp text) (<= (length text) +receipt-limit+))
    (error "Invalid or oversized finite receipt"))
  (let ((lines (split-field text #\Newline)))
    (unless (and (>= (length lines) 2)
                 (string= (first lines) "ATHANOR-FINITE-JET 1"))
      (error "Unknown receipt version"))
    (let ((canonical
            (cond
              ((and (string= (second lines) "REVERSION") (= (length lines) 6))
               (let* ((order (check-order (parse-decimal (third lines))))
                      (forward (make-jet order (parse-coefficients (fourth lines) (1+ order))))
                      (inverse (make-jet order (parse-coefficients (fifth lines) (1+ order)))))
                 (reversion-receipt forward inverse)))
              ((and (string= (second lines) "PADE") (= (length lines) 7))
               (let* ((header (split-field (third lines) #\Space)))
                 (unless (= (length header) 3) (error "Invalid degree header"))
                 (destructuring-bind (order n m) (mapcar #'parse-decimal header)
                   (check-order order)
                   (unless (and (<= 0 n) (<= 0 m 32) (<= (+ n m) order))
                     (error "Invalid finite Padé degree"))
                   (pade-receipt
                    (make-jet order (parse-coefficients (fourth lines) (1+ order)))
                    (parse-coefficients (fifth lines) (1+ n))
                    (parse-coefficients (sixth lines) (1+ m)) n m))))
              (t (error "Unknown receipt type or shape")))))
      (unless (string= text canonical) (error "Noncanonical receipt"))
      (second lines))))
