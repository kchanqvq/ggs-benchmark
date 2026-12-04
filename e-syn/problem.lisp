(uiop:define-package :ggs-benchmark/e-syn
    (:use #:cl #:ggs #:alexandria #:ggs-benchmark))

(in-package #:ggs-benchmark/e-syn)

;;; Logic synthesis with the rewrite rules of E-Syn (Chen et al., DAC'24,
;;; arXiv:2403.14242). A circuit is built from AND (*), OR (+), NOT (!), the
;;; constants 0 and 1 and its inputs; OUTS joins its outputs.

(defrw* e-syn
  ((* ?b 0) 0)                                    ; null-element
  ((+ ?b 1) 1)
  ((* ?b (! ?b)) 0)                               ; complements
  ((+ ?b (! ?b)) 1)
  ((* ?b (+ ?b ?c)) ?b)                           ; covering
  ((+ ?b (* ?b ?c)) ?b)
  ((+ (* ?b ?c) (* ?b (! ?c))) ?b)                ; combining
  ((* (+ ?b ?c) (+ ?b (! ?c))) ?b)
  ((* ?b 1) ?b)                                   ; identity
  (?b (* ?b 1))
  ((+ ?b 0) ?b)
  (?b (+ ?b 0))
  ((* ?b ?b) ?b)                                  ; idempotency
  (?b (* ?b ?b))
  ((+ ?b ?b) ?b)
  (?b (+ ?b ?b))
  ((! (! ?b)) ?b)                                 ; involution
  (?b (! (! ?b)))
  ((* ?b ?c) (* ?c ?b))                           ; commutativity
  ((+ ?b ?c) (+ ?c ?b))
  ((* (* ?b ?c) ?d) (* ?b (* ?c ?d)))             ; associativity
  ((* ?b (* ?c ?d)) (* (* ?b ?c) ?d))
  ((+ (+ ?b ?c) ?d) (+ ?b (+ ?c ?d)))
  ((+ ?b (+ ?c ?d)) (+ (+ ?b ?c) ?d))
  ((+ (* ?b ?c) (* ?b ?d)) (* ?b (+ ?c ?d)))      ; distributivity
  ((* ?b (+ ?c ?d)) (+ (* ?b ?c) (* ?b ?d)))
  ((* (+ ?b ?c) (+ ?b ?d)) (+ ?b (* ?c ?d)))
  ((+ ?b (* ?c ?d)) (* (+ ?b ?c) (+ ?b ?d)))
  ((+ (+ (* ?b ?c) (* (! ?b) ?d)) (* ?c ?d))      ; consensus
   (+ (* ?b ?c) (* (! ?b) ?d)))
  ((+ (* ?b ?c) (* (! ?b) ?d))
   (+ (+ (* ?b ?c) (* (! ?b) ?d)) (* ?c ?d)))
  ((* (* (+ ?b ?c) (+ (! ?b) ?d)) (+ ?c ?d))
   (* (+ ?b ?c) (+ (! ?b) ?d)))
  ((* (+ ?b ?c) (+ (! ?b) ?d))
   (* (* (+ ?b ?c) (+ (! ?b) ?d)) (+ ?c ?d)))
  ((! (* ?b ?c)) (+ (! ?b) (! ?c)))               ; De Morgan
  ((+ (! ?b) (! ?c)) (! (* ?b ?c)))
  ((! (+ ?b ?c)) (* (! ?b) (! ?c)))
  ((* (! ?b) (! ?c)) (! (+ ?b ?c))))

;;; The number of gates on the longest path from an input to an output.
(define-analysis (depth :merge #'min :bottom +inf-cost+ :type cost)
  ((?x) 0)
  ((! ?x) (1+ (depth ?x)))
  ((* ?x ?y) (1+ (max (depth ?x) (depth ?y))))
  ((+ ?x ?y) (1+ (max (depth ?x) (depth ?y))))
  ((outs ?x ?y) (max (depth ?x) (depth ?y))))

;;; The stochastic backend does not keep the sharing of the circuits.
(defbenchmark :e-syn e-syn depth
  :backends (:eqsat-backoff :eqsat-pulsing))
