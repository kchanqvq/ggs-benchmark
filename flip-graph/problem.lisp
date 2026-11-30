(uiop:define-package :ggs-benchmark/flip-graph
    (:use #:cl #:ggs #:alexandria #:ggs-benchmark))

(in-package #:ggs-benchmark/flip-graph)

;;; Flip graph search for matrix multiplication schemes over GF(2). A scheme
;;; is a sum of rank-one tensors (t A B C); A, B, C are matrices over GF(2)
;;; encoded as bit masks.

(defrw* flip
  ((+ ?a ?b) (+ ?b ?a))
  ((+ ?a (+ ?b ?c)) (+ (+ ?a ?b) ?c))
  ((+ (+ ?a ?b) ?c) (+ ?a (+ ?b ?c)))

  ((+ (t (?a) (?b) (?c)) (t (?a) (?d) (?e))) :eval
   (let ((?f (logxor ?c ?e))
         (?g (logxor ?b ?d)))
     (yield-rewrite (+ (t (?a) (?b) (?f)) (t (?a) (?g) (?e))))))

  ((+ (t (?b) (?a) (?c)) (t (?d) (?a) (?e))) :eval
   (let ((?f (logxor ?c ?e))
         (?g (logxor ?b ?d)))
     (yield-rewrite (+ (t (?b) (?a) (?f)) (t (?g) (?a) (?e))))))

  ((+ (t (?b) (?c) (?a)) (t (?d) (?e) (?a))) :eval
   (let ((?f (logxor ?c ?e))
         (?g (logxor ?b ?d)))
     (yield-rewrite (+ (t (?b) (?f) (?a)) (t (?g) (?e) (?a))))))

  ((+ (t 0 ?a ?b) ?x) ?x)
  ((+ (t ?a 0 ?b) ?x) ?x)
  ((+ (t ?a ?b 0) ?x) ?x))

;;; The rank of the scheme.
(define-analysis (rank-cost :merge #'min :bottom +inf-cost+ :type cost)
  ((+ ?x ?y) (+ (rank-cost ?x) (rank-cost ?y)))
  ((t ?x ?y ?z) 1))

(defbenchmark :flip-graph flip rank-cost
  :soft-stall nil :max-stall nil)
