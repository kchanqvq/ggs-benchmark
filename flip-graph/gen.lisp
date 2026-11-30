(in-package :ggs-benchmark/flip-graph)

(defun e-tensor (i j n)
  "Bit mask of the matrix with N columns whose only nonzero entry is (I, J)."
  (ash 1 (+ (* i n) j)))

(defun matmul-term (m n p)
  "The standard scheme, of rank M N P, for an M x N times N x P product."
  (let (tensors)
    (dotimes (i m)
      (dotimes (j n)
        (dotimes (k p)
          (push `(t ,(e-tensor i j n) ,(e-tensor j k p) ,(e-tensor k i m))
                tensors))))
    (reduce (lambda (x y) `(+ ,x ,y)) tensors)))

(defun write-problems (file sizes)
  "SIZES is a list of (M N P RANK), RANK being the best known rank over GF(2)."
  (with-open-file (s file :direction :output :if-exists :supersede)
    (loop for (m n p rank) in sizes
          do (write (list :name (symbolicate (format nil "M~aX~aX~a" m n p))
                          :lhs (matmul-term m n p) :target-cost rank)
                    :stream s :pretty nil)
             (terpri s))))

;;; instance.sexp was written by
#+nil
(write-problems "instance.sexp"
                '((2 2 2 7) (2 2 3 11) (2 2 4 14) (2 3 3 15) (2 3 4 20) (2 4 4 26)
                  (3 3 3 23) (3 3 4 29) (3 4 4 38) (4 4 4 47)))
