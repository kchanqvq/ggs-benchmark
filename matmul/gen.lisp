(in-package :ggs-benchmark/matmul)

(defun make-matmul-term (dims)
  "Right-associated chain of the (LENGTH DIMS) - 1 matrices DIMS describes."
  (if (cddr dims)
      `(matmul (mat ,(first dims) ,(second dims)) ,(make-matmul-term (cdr dims)))
      `(mat ,(first dims) ,(second dims))))

(defun optimal-cost (dims)
  "Least number of scalar multiplications, by dynamic programming."
  (let* ((d (coerce dims 'vector))
         (n (1- (length d)))
         (m (make-array (list n n) :initial-element 0)))
    (loop for len from 2 to n
          do (loop for i from 0 to (- n len)
                   for j = (+ i len -1)
                   do (setf (aref m i j)
                            (loop for k from i below j
                                  minimize (+ (aref m i k) (aref m (1+ k) j)
                                              (* (aref d i) (aref d (1+ k)) (aref d (1+ j))))))))
    (aref m 0 (1- n))))

(defun write-problems (file chains)
  "CHAINS is a list of (NAME DIMS)."
  (with-open-file (s file :direction :output :if-exists :supersede)
    (loop for (name dims) in chains
          do (write (list :name name :lhs (make-matmul-term dims)
                          :target-cost (optimal-cost dims))
                    :stream s :pretty nil)
             (terpri s))))
