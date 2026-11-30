(uiop:define-package :ggs-benchmark/matmul
    (:use #:cl #:ggs #:alexandria #:ggs-benchmark))

(in-package #:ggs-benchmark/matmul)

;;; Matrix chain multiplication. (mat R C) is an R x C matrix, (matmul X Y) a
;;; product; the cost is the number of scalar multiplications.

(defrw* assoc-matmul
  ((matmul ?x (matmul ?y ?z)) (matmul (matmul ?x ?y) ?z))
  ((matmul (matmul ?x ?y) ?z) (matmul ?x (matmul ?y ?z))))

(define-analysis (rows :merge #'max :bottom 0 :type fixnum)
  ((mat (?r) ?c) ?r)
  ((matmul ?x ?y) (rows ?x)))

(define-analysis (cols :merge #'max :bottom 0 :type fixnum)
  ((mat ?r (?c)) ?c)
  ((matmul ?x ?y) (cols ?y)))

(define-analysis (matmul-cost :merge #'min :bottom +inf-cost+ :type cost)
  ((mat ?r ?c) 0)
  ((matmul ?x ?y)
   (+ (* (rows ?x) (cols ?x) (cols ?y)) (matmul-cost ?x) (matmul-cost ?y))))

(defbenchmark :matmul assoc-matmul matmul-cost :analyses (rows cols)
  :soft-walk 10)
