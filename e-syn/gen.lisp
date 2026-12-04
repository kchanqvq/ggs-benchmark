(in-package :ggs-benchmark/e-syn)

;;; eqn/ holds the circuits of E-Syn (https://github.com/Gy-Hu/E-Syn, branch
;;; new, commit 72f5568), unchanged: every converted_circuit_strash/*/*.eqn.

(defun tokenize (string)
  "The tokens of STRING: each of !*+()=; and the words between them."
  (remove "" (uiop:split-string
              (with-output-to-string (s)
                (loop for c across string
                      do (if (find c "!*+()=;") (format s " ~a " c) (write-char c s))))
              :separator '(#\Space #\Tab #\Newline #\Return))
          :test #'equal))

(defun read-eqn (file)
  "The circuit in ABC eqn FILE as a term: its outputs, joined by a chain of OUTS
(NIL if it has no outputs). A signal used several times is one shared subterm."
  (let ((tokens (tokenize (format nil "~{~a~%~}"
                                  (remove-if (curry #'starts-with #\#)
                                             (uiop:read-file-lines file)))))
        (defs (make-hash-table :test 'equal))
        (terms (make-hash-table :test 'equal)))
    ;; NAME = token... ;
    (loop while tokens
          do (let ((name (pop tokens)))
               (assert (equal (pop tokens) "="))
               (setf (gethash name defs)
                     (loop for token = (pop tokens) until (equal token ";") collect token))))
    (labels ((signal-term (name)
               (cond ((equal name "0") 0)
                     ((equal name "1") 1)
                     (t (or (gethash name terms)
                            (setf (gethash name terms)
                                  (if-let ((def (gethash name defs)))
                                    (sum def)
                                    (intern (string-upcase name))))))))
             ;; sum := product {+ product}; product := factor {* factor};
             ;; factor := ! factor | ( sum ) | name
             (sum (tokens)
               (labels ((sum ()
                          (let ((a (product)))
                            (loop while (equal (car tokens) "+")
                                  do (pop tokens) (setq a `(+ ,a ,(product))))
                            a))
                        (product ()
                          (let ((a (factor)))
                            (loop while (equal (car tokens) "*")
                                  do (pop tokens) (setq a `(* ,a ,(factor))))
                            a))
                        (factor ()
                          (let ((token (pop tokens)))
                            (cond ((equal token "!") `(! ,(factor)))
                                  ((equal token "(") (prog1 (sum) (pop tokens)))
                                  (t (signal-term token))))))
                 (sum))))
      (when-let ((outputs (gethash "OUTORDER" defs)))
        (reduce (lambda (x y) `(outs ,x ,y)) (mapcar #'signal-term outputs))))))

(defun write-problems (file)
  "Write an instance SUITE/NAME for every eqn/SUITE/NAME.eqn that has outputs."
  (write-instance-file
   file (loop for eqn in (sort (directory (merge-pathnames
                                           "*/*.eqn" (asdf:system-relative-pathname
                                                      "ggs-benchmark" "e-syn/eqn/")))
                               #'string< :key #'namestring)
              for term = (read-eqn eqn)
              when term
                collect (list :name (intern (format nil "~:@(~a/~a~)"
                                                    (lastcar (pathname-directory eqn))
                                                    (pathname-name eqn)))
                              :lhs term))))

;;; instance.cpk was written by (write-problems "instance.cpk"). The deepest
;;; circuits need a large control stack, here and to run them
;;; (sbcl --control-stack-size 2000).
