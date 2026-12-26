;;;; SBCL command-line entry point for standalone exact mathematical study.
(load (merge-pathnames "finite-jet.lisp" *load-truename*))
(load (merge-pathnames "jet-receipt.lisp" *load-truename*))
(in-package #:athanor-finite-jet)

(defun bounded-file-text (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (with-output-to-string (out)
      (loop for i from 0
            for ch = (read-char in nil nil)
            while ch
            do (when (>= i +receipt-limit+) (error "Receipt too large"))
               (write-char ch out)))))

(handler-case
    (let ((args (rest sb-ext:*posix-argv*)))
      (cond
        ((equal args '("demo-reversion"))
         (let ((f (make-jet 8 #(0 1 1))))
           (write-string (reversion-receipt f (jet-revert f)))))
        ((equal args '("demo-pade"))
         (let ((jet (make-jet 4 #(1 1 1/2 1/6 1/24))))
           (multiple-value-bind (p q) (jet-pade jet 2 2)
             (write-string (pade-receipt jet p q 2 2)))))
        ((and (= (length args) 2) (string= (first args) "verify"))
         (format t "verified finite ~A receipt~%"
                 (verify-jet-receipt (bounded-file-text (second args)))))
        (t (error "usage: jet-cli demo-reversion | demo-pade | verify FILE"))))
  (error (condition)
    (format *error-output* "Invalid finite receipt: ~A~%" condition)
    (sb-ext:exit :code 2)))
