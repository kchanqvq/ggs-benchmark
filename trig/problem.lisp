(uiop:define-package :ggs-benchmark/trig
    (:use #:cl #:ggs #:alexandria #:ggs-benchmark))

(in-package #:ggs-benchmark/trig)

(declaim (inline merge-test-value))
(defun merge-test-value (x y)
  (if (= x x) x y))

(define-analysis (test-value :merge #'merge-test-value
                             :type single-float
                             :bottom float-features:single-float-nan)
  ((?a) (typecase ?a
          (number (float ?a 1.0))
          ((eql pi) #.(float pi 1.0))
          ((eql x) 1.0)
          ((eql y) #.(sqrt 2.0))
          ((eql a) #.(sqrt 3.0))
          ((eql b) #.(sqrt 5.0))
          ((eql c) #.(sqrt 7.0))
          (t #.(sqrt 11.0))))
  ((+ ?a ?b) (+ (test-value ?a) (test-value ?b)))
  ((- ?a ?b) (- (test-value ?a) (test-value ?b)))
  ((* ?a ?b) (* (test-value ?a) (test-value ?b)))
  ((pow ?a ?b)
   (let ((a (test-value ?a)))
     (if (plusp a) (expt a (test-value ?b))
         float-features:single-float-nan)))
  ((/ ?a ?b) (/ (test-value ?a) (test-value ?b)))
  ((sin ?a) (sin (test-value ?a)))
  ((cos ?a) (cos (test-value ?a)))
  ((tan ?a) (tan (test-value ?a)))
  ((cot ?a) (/ (tan (test-value ?a))))
  ((sec ?a) (/ (cos (test-value ?a))))
  ((csc ?a) (/ (sin (test-value ?a)))))

(defrw* const-fold
  ((+ (?a) (?b)) :eval
   (when (and (numberp ?a) (numberp ?b))
     (let ((?n (+ ?a ?b)))
       (yield-rewrite (?n)))))
  ((- (?a) (?b)) :eval
   (when (and (numberp ?a) (numberp ?b))
     (let ((?n (- ?a ?b)))
       (yield-rewrite (?n)))))
  ((* (?a) (?b)) :eval
   (when (and (numberp ?a) (numberp ?b))
     (let ((?n (* ?a ?b)))
       (yield-rewrite (?n)))))
  ((pow (?a) (?b)) :eval
   (when (and (numberp ?a) (numberp ?b))
     (let ((?n (expt ?a ?b)))
       (yield-rewrite (?n))))))

(defrw* assoc-comm
  ((+ ?a ?b) (+ ?b ?a))
  ((* ?a ?b) (* ?b ?a))
  ((+ (+ ?a ?b) ?c) (+ ?a (+ ?b ?c)))
  ((+ ?a (+ ?b ?c)) (+ (+ ?a ?b) ?c))
  ((* (* ?a ?b) ?c) (* ?a (* ?b ?c)))
  ((* ?a (* ?b ?c)) (* (* ?a ?b) ?c)))

(defrw* id-intro
  (?a (+ ?a 0))
  (?a (* ?a 1)))

(defrw* trig-all
  ((tan ?x) (/ (sin ?x) (cos ?x)))
  ((/ (sin ?x) (cos ?x)) (tan ?x))
  ((cot ?x) (/ (cos ?x) (sin ?x)))
  ((/ (cos ?x) (sin ?x)) (cot ?x))
  ((sec ?x) (/ 1 (cos ?x)))
  ((/ 1 (cos ?x)) (sec ?x))
  ((csc ?x) (/ 1 (sin ?x)))
  ((/ 1 (sin ?x)) (csc ?x))

  ((+ (pow (sin ?x) 2) (pow (cos ?x) 2)) 1)
  ((pow (sin ?x) 2) (- 1 (pow (cos ?x) 2)))
  ((- 1 (pow (cos ?x) 2)) (pow (sin ?x) 2))
  ((pow (cos ?x) 2) (- 1 (pow (sin ?x) 2)))
  ((- 1 (pow (sin ?x) 2)) (pow (cos ?x) 2))
  ((+ 1 (pow (tan ?x) 2)) (pow (sec ?x) 2))
  ((pow (sec ?x) 2) (+ 1 (pow (tan ?x) 2)))
  ((+ 1 (pow (cot ?x) 2)) (pow (csc ?x) 2))
  ((pow (csc ?x) 2) (+ 1 (pow (cot ?x) 2)))

  assoc-comm

  ((* ?a (+ ?b ?c)) (+ (* ?a ?b) (* ?a ?c)))
  ((+ (* ?a ?b) (* ?a ?c)) (* ?a (+ ?b ?c)))
  ((- (* ?a ?b) (* ?a ?c)) (* ?a (- ?b ?c)))

  id-intro

  ((+ ?a 0) ?a)
  ((* ?a 1) ?a)
  ((* ?a 0) 0)
  ((+ ?a (* -1 ?a)) 0)
  ((* ?a (/ 1 ?a)) 1)
  ((* -1 (* -1 ?a)) ?a)

  ((- ?a ?b) (+ ?a (* -1 ?b)))
  ((+ ?a (* -1 ?b)) (- ?a ?b))
  ((/ ?a ?b) (* ?a (/ 1 ?b)))
  ((* ?a (/ 1 ?b)) (/ ?a ?b))

  ((+ (/ ?a ?b) (/ ?c ?d)) (/ (+ (* ?a ?d) (* ?b ?c)) (* ?b ?d)))
  ((/ (+ (* ?a ?d) (* ?b ?c)) (* ?b ?d)) (+ (/ ?a ?b) (/ ?c ?d)))
  ((+ (/ ?a ?b) (/ ?c ?b)) (/ (+ ?a ?c) ?b))
  ((/ (+ ?a ?c) ?b) (+ (/ ?a ?b) (/ ?c ?b)))
  ((* (/ ?a ?b) (/ ?c ?d)) (/ (* ?a ?c) (* ?b ?d)))
  ((/ (* ?a ?c) (* ?b ?d)) (* (/ ?a ?b) (/ ?c ?d)))
  ((/ 1 (/ ?a ?b)) (/ ?b ?a))
  ((/ ?b ?a) (/ 1 (/ ?a ?b)) :guard (> (abs (test-value ?b)) 1e-3))
  ((/ (* ?a ?c) (* ?b ?c)) (/ ?a ?b))
  ((/ (+ ?a ?c) ?c) (+ (/ ?a ?c) 1))
  ((+ (/ ?a ?c) 1) (/ (+ ?a ?c) ?c))

  ((pow ?a 2) (* ?a ?a))
  ((* ?a ?a) (pow ?a 2))
  ((pow ?a 3) (* ?a (pow ?a 2)))
  ((* ?a (pow ?a 2)) (pow ?a 3))
  ((pow ?a 4) (pow (pow ?a 2) 2))
  ((pow (pow ?a 2) 2) (pow ?a 4))
  ((pow (* ?a ?b) ?n) (* (pow ?a ?n) (pow ?b ?n)))
  ((* (pow ?a ?n) (pow ?b ?n)) (pow (* ?a ?b) ?n))
  ((pow (/ ?a ?b) ?n) (/ (pow ?a ?n) (pow ?b ?n)))
  ((/ (pow ?a ?n) (pow ?b ?n)) (pow (/ ?a ?b) ?n))

  ((- (pow ?a 2) (pow ?b 2)) (* (+ ?a ?b) (- ?a ?b)))
  ((* (+ ?a ?b) (- ?a ?b)) (- (pow ?a 2) (pow ?b 2)))
  ((+ (pow ?a 3) (pow ?b 3)) (* (+ ?a ?b) (+ (- (pow ?a 2) (* ?a ?b)) (pow ?b 2))))
  ((* (+ ?a ?b) (+ (- (pow ?a 2) (* ?a ?b)) (pow ?b 2))) (+ (pow ?a 3) (pow ?b 3)))
  ((- (pow ?a 3) (pow ?b 3)) (* (- ?a ?b) (+ (+ (pow ?a 2) (* ?a ?b)) (pow ?b 2))))
  ((* (- ?a ?b) (+ (+ (pow ?a 2) (* ?a ?b)) (pow ?b 2))) (- (pow ?a 3) (pow ?b 3)))

  const-fold)

;;; FIXME: LLM rules below, vet them

;;; Rule groups that TRIG-ALL lacks. Each is a separate rule set, to be
;;; combined with TRIG-ALL (see the TRIG+... rule sets at the end).

;;; Even/odd. sec, csc, cot follow through the reciprocal/quotient rules.
(defrw* trig-parity
  ((sin (* -1 ?x)) (* -1 (sin ?x)))
  ((cos (* -1 ?x)) (cos ?x))
  ((tan (* -1 ?x)) (* -1 (tan ?x)))
  ((* -1 (sin ?x)) (sin (* -1 ?x)))
  ((* -1 (tan ?x)) (tan (* -1 ?x))))

;;; Angle addition. Differences go through (- a b) -> (+ a (* -1 b)) and
;;; TRIG-PARITY. The tan expansion is only applied when tan of both parts is
;;; defined at the test point, so that it never introduces tan(pi/2).
(defrw* trig-sum
  ((sin (+ ?a ?b)) (+ (* (sin ?a) (cos ?b)) (* (cos ?a) (sin ?b))))
  ((+ (* (sin ?a) (cos ?b)) (* (cos ?a) (sin ?b))) (sin (+ ?a ?b)))
  ((cos (+ ?a ?b)) (- (* (cos ?a) (cos ?b)) (* (sin ?a) (sin ?b))))
  ((- (* (cos ?a) (cos ?b)) (* (sin ?a) (sin ?b))) (cos (+ ?a ?b)))
  ((tan (+ ?a ?b)) (/ (+ (tan ?a) (tan ?b)) (- 1 (* (tan ?a) (tan ?b))))
   :guard (and (> (abs (cos (test-value ?a))) 1e-3)
               (> (abs (cos (test-value ?b))) 1e-3)))
  ((/ (+ (tan ?a) (tan ?b)) (- 1 (* (tan ?a) (tan ?b)))) (tan (+ ?a ?b))))

;;; Double angle, and splitting n*x (integer n > 2) under sin/cos/tan.
(defrw* trig-multiple
  ((sin (* 2 ?x)) (* 2 (* (sin ?x) (cos ?x))))
  ((* 2 (* (sin ?x) (cos ?x))) (sin (* 2 ?x)))
  ((cos (* 2 ?x)) (- (pow (cos ?x) 2) (pow (sin ?x) 2)))
  ((- (pow (cos ?x) 2) (pow (sin ?x) 2)) (cos (* 2 ?x)))
  ((tan (* 2 ?x)) (/ (* 2 (tan ?x)) (- 1 (pow (tan ?x) 2)))
   :guard (> (abs (cos (test-value ?x))) 1e-3))
  ((/ (* 2 (tan ?x)) (- 1 (pow (tan ?x) 2))) (tan (* 2 ?x)))
  ((sin (* (?n) ?x)) :eval
   (when (and (integerp ?n) (> ?n 2))
     (let ((?m (1- ?n)))
       (yield-rewrite (sin (+ ?x (* (?m) ?x)))))
     (when (evenp ?n)
       (let ((?m (/ ?n 2)))
         (yield-rewrite (sin (* 2 (* (?m) ?x))))))))
  ((cos (* (?n) ?x)) :eval
   (when (and (integerp ?n) (> ?n 2))
     (let ((?m (1- ?n)))
       (yield-rewrite (cos (+ ?x (* (?m) ?x)))))
     (when (evenp ?n)
       (let ((?m (/ ?n 2)))
         (yield-rewrite (cos (* 2 (* (?m) ?x))))))))
  ((tan (* (?n) ?x)) :eval
   (when (and (integerp ?n) (> ?n 2))
     (let ((?m (1- ?n)))
       (yield-rewrite (tan (+ ?x (* (?m) ?x)))))
     (when (evenp ?n)
       (let ((?m (/ ?n 2)))
         (yield-rewrite (tan (* 2 (* (?m) ?x)))))))))

;;; Half angle. The tan forms are guarded on the test value: unguarded, they
;;; equate (/ (sin x) (+ 1 (cos x))) with (/ (- 1 (cos x)) (sin x)) at x = 0,
;;; i.e. 0 with (/ 0 0), and eqsat then collapses 0 = 1.
(defrw* trig-half
  ((pow (sin (/ ?x 2)) 2) (/ (- 1 (cos ?x)) 2))
  ((/ (- 1 (cos ?x)) 2) (pow (sin (/ ?x 2)) 2))
  ((pow (cos (/ ?x 2)) 2) (/ (+ 1 (cos ?x)) 2))
  ((/ (+ 1 (cos ?x)) 2) (pow (cos (/ ?x 2)) 2))
  ((tan (/ ?x 2)) (/ (sin ?x) (+ 1 (cos ?x)))
   :guard (> (abs (+ 1 (cos (test-value ?x)))) 1e-3))
  ((/ (sin ?x) (+ 1 (cos ?x))) (tan (/ ?x 2))
   :guard (> (abs (+ 1 (cos (test-value ?x)))) 1e-3))
  ((tan (/ ?x 2)) (/ (- 1 (cos ?x)) (sin ?x))
   :guard (> (abs (sin (test-value ?x))) 1e-3))
  ((/ (- 1 (cos ?x)) (sin ?x)) (tan (/ ?x 2))
   :guard (> (abs (sin (test-value ?x))) 1e-3)))

;;; Values at multiples of pi. Only rational values; with TRIG-SUM these
;;; give the shift and cofunction identities.
(defrw* trig-pi
  ((sin pi) 0)
  ((cos pi) -1)
  ((sin (/ pi 2)) 1)
  ((cos (/ pi 2)) 0)
  ((sin (* 2 pi)) 0)
  ((cos (* 2 pi)) 1)
  ((sin (/ (* 3 pi) 2)) -1)
  ((cos (/ (* 3 pi) 2)) 0)
  ((tan (/ pi 4)) 1)
  ((sin (/ pi 4)) (cos (/ pi 4)))
  ((pow (cos (/ pi 4)) 2) (/ 1 2))
  ((sin (/ pi 6)) (/ 1 2))
  ((cos (/ pi 3)) (/ 1 2))
  ((cos (/ pi 6)) (sin (/ pi 3)))
  ((pow (sin (/ pi 3)) 2) (/ 3 4)))

;;; Multiply numerator and denominator by the conjugate of the denominator.
(defrw* trig-conjugate
  ((/ ?a (- ?b ?c)) (/ (* ?a (+ ?b ?c)) (- (pow ?b 2) (pow ?c 2)))
   :guard (> (abs (+ (test-value ?b) (test-value ?c))) 1e-3))
  ((/ ?a (+ ?b ?c)) (/ (* ?a (- ?b ?c)) (- (pow ?b 2) (pow ?c 2)))
   :guard (> (abs (- (test-value ?b) (test-value ?c))) 1e-3)))

;;; Integer powers beyond the 2, 3, 4 that TRIG-ALL handles.
(defrw* pow-general
  ((pow ?a 1) ?a)
  ((* (pow ?a (?m)) (pow ?a (?n))) :eval
   (when (and (integerp ?m) (integerp ?n) (plusp ?m) (plusp ?n))
     (let ((?k (+ ?m ?n)))
       (yield-rewrite (pow ?a (?k))))))
  ((* ?a (pow ?a (?n))) :eval
   (when (and (integerp ?n) (plusp ?n))
     (let ((?k (1+ ?n)))
       (yield-rewrite (pow ?a (?k))))))
  ((pow (pow ?a (?m)) (?n)) :eval
   (when (and (integerp ?m) (integerp ?n) (plusp ?m) (plusp ?n))
     (let ((?k (* ?m ?n)))
       (yield-rewrite (pow ?a (?k))))))
  ((pow ?a (?n)) :eval
   (when (and (integerp ?n) (> ?n 4))
     (let ((?m (- ?n 2)))
       (yield-rewrite (* (pow ?a 2) (pow ?a (?m)))))
     (when (evenp ?n)
       (let ((?m (/ ?n 2)))
         (yield-rewrite (pow (pow ?a (?m)) 2)))))))

(defrw* trig-extended
  trig-all trig-parity trig-sum trig-multiple trig-half trig-pi trig-conjugate pow-general)

(define-analysis (ast-size :merge #'min :type cost :bottom +inf-cost+)
  ((?f ?x ?y)
   (when-let ((s1 (ast-size ?x))
              (s2 (ast-size ?y)))
     (+ 1 s1 s2)))
  ((?f ?x)
   (when-let ((s (ast-size ?x)))
     (+ 1 s)))
  ((?f) 1))

(defbenchmark :trig trig-extended ast-size :analyses test-value
  :soft-walk 10)
