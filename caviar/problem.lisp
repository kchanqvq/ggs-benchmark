(uiop:define-package :ggs-benchmark/caviar
    (:use #:cl #:ggs #:alexandria #:ggs-benchmark))

(in-package #:ggs-benchmark/caviar)

(declaim (inline is-const-pos is-const-neg))
(defun is-const-pos (x)
  (and (numberp x) (plusp x)))
(defun is-const-neg (x)
  (and (numberp x) (minusp x)))

(defmacro defrw2 (name &body clauses)
  "Like `defrw*', but each (LHS RHS [:guard G] [:bidir B]) clause also gets
the reverse rule (RHS LHS [:guard G]) when B is true.

A leaf variable (?v) repeated in LHS is renamed apart and checked with EQL in
the guard: ggs/stochastic does not check repeated leaf variables (as of ggs
e2d6777), so (/ (?a) (?a)) would match (/ 3 5)."
  (labels ((leaf-var-p (pat)
             (and (consp pat) (null (cdr pat))
                  (symbolp (car pat)) (starts-with #\? (symbol-name (car pat)))))
           (rename-leaves-apart (lhs rhs &key (guard t))
             (let ((seen '()) (checks '()) (n 0))
               (labels ((walk (pat)
                          (cond ((leaf-var-p pat)
                                 (let ((var (car pat)))
                                   (if (member var seen)
                                       (let ((new (symbolicate var "." (princ-to-string (incf n)))))
                                         (push `(eql ,var ,new) checks)
                                         (list new))
                                       (progn (push var seen) pat))))
                                ((consp pat) (cons (car pat) (mapcar #'walk (cdr pat))))
                                (t pat))))
                 (let ((lhs (walk lhs)))
                   `(,lhs ,rhs :guard ,(if checks `(and ,@(reverse checks) ,guard) guard)))))))
    `(defrw* ,name
       ,@(mapcan (lambda (clause)
                   (destructuring-bind (lhs rhs &key (guard t) bidir) clause
                     (cons (rename-leaves-apart lhs rhs :guard guard)
                           (when bidir
                             (list (rename-leaves-apart rhs lhs :guard guard))))))
                 clauses))))

(defmacro compare (c c1 op)
  `(and (typep ,c 'fixnum) (typep ,c1 'fixnum)
        ,(cond ((equal op "<=a") `(<= ,c (abs ,c1)))
               ((equal op "<=-a") `(<= ,c (- (abs ,c1))))
               ((equal op "<=-a+1") `(<= ,c (1+ (- (abs ,c1)))))
               ((equal op ">=a") `(>= ,c (abs ,c1)))
               ((equal op ">=a-1") `(>= ,c (1- (abs ,c1))))
               ((equal op "<=+1") `(<= ,c (1+ ,c1)))
               ((equal op "<") `(< ,c ,c1))
               ((equal op "<=") `(<= ,c ,c1))
               ((equal op "!=") `(not (= ,c ,c1)))
               ((equal op "%0")
                `(and (not (zerop ,c1)) (zerop (mod ,c ,c1))))
               ((equal op "!%0")
                `(and (not (zerop ,c1)) (not (zerop (mod ,c ,c1)))))
               ((equal op "%0<")
                `(and (plusp ,c1) (zerop (mod ,c ,c1))))
               ((equal op "%0>")
                `(and (minusp ,c1) (zerop (mod ,c ,c1))))
               (t (error "Unknown compare op ~a" op)))))
(defrw2 add
    ((+ ?a ?b) (+ ?b ?a))
  ((+ ?a (+ ?b ?c)) (+ (+ ?a ?b) ?c) :bidir t)
  ((+ ?a 0) ?a :bidir t)
  ((* ?a (+ ?b ?c)) (+ (* ?a ?b) (* ?a ?c)))
  ((+ (* ?a ?b) (* ?a ?c)) (* ?a (+ ?b ?c)))
  ((+ (/ ?a ?b) ?c) (/ (+ ?a (* ?b ?c)) ?b))
  ((/ (+ ?a (* ?b ?c)) ?b) (+ (/ ?a ?b) ?c))
  (( + ( / ?x 2 ) ( % ?x 2 ) ) ( / ( + ?x 1 ) 2 ) :bidir t)
  (( + (* ?x (?a)) (* ?y (?b))) ( * (+ (* ?x (/ (?a) (?b))) ?y) (?b)) :guard (compare ?a ?b "%0") :bidir nil))

(defrw2 andor
    ((&& ?a (|| ?b ?c)) (|| (&& ?a ?b) (&& ?a ?c)))
  ((|| ?a (&& ?b ?c)) (&& (|| ?a ?b) (|| ?a ?c)))
  ((|| ?x (&& ?x ?y)) ?x))

(defrw2 and
    ((&& ?y ?x) (&& ?x ?y))
  ((&& ?a (&& ?b ?c)) (&& (&& ?a ?b) ?c) :bidir t)
  ((&& 1 ?x) ?x) ; cannot bidir
  ((&& ?x ?x) ?x) ; cannot bidir
  ((&& ?x (! ?x)) 0)
  (( && ( == ?x (?c0) ) ( == ?x (?c1) ) ) 0 :guard (compare ?c0 ?c1 "!="))
  (( && ( != ?x (?c0) ) ( == ?x (?c1) ) ) ( == ?x (?c1) ) :guard (compare ?c0 ?c1 "!="))
  ((&& (< ?x ?y) (< ?x ?z)) (< ?x (min ?y ?z)))
  ((< ?x (min ?y ?z)) (&& (< ?x ?y) (< ?x ?z)))
  ((&& (<= ?x ?y) (<= ?x ?z)) (<= ?x (min ?y ?z)))
  ((<= ?x (min ?y ?z)) (&& (<= ?x ?y) (<= ?x ?z)))
  ((&& (< ?y ?x) (< ?z ?x)) (< (max ?y ?z) ?x))
  ((> ?x (max ?y ?z)) (&& (< ?z ?x) (< ?y ?x)))
  ((&& (<= ?y ?x) (<= ?z ?x)) (<= (max ?y ?z) ?x))
  ((>= ?x (max ?y ?z)) (&& (<= ?z ?x) (<= ?y ?x)))
  (( && ( < (?c0) ?x ) ( < ?x (?c1) ) ) 0 :guard (compare ?c1 ?c0 "<=+1"))
  (( && ( <= (?c0) ?x ) ( <= ?x (?c1) ) ) 0 :guard (compare ?c1 ?c0 "<"))
  (( && ( <= (?c0) ?x ) ( < ?x (?c1) ) ) 0 :guard (compare ?c1 ?c0 "<=")))

(defrw2 div
    ((/ 0 ?x) (0))
  ((/ (?a) (?a)) 1 :guard (and (typep ?a 'fixnum) (not (zerop ?a))))
  ;; Caviar's div-minus-* rules assume truncating division. These are their
  ;; counterparts for Halide's division (see CONST-FOLD).
  ((/ ?a (* -1 ?b)) (* -1 (/ ?a ?b)) :bidir t)
  ((* -1 (/ ?a (?b))) (/ (+ (* -1 ?a) (- (?b) 1)) (?b)) :guard (is-const-pos ?b))
  ((/ (* -1 ?a) (?b)) (* -1 (/ (+ ?a (- (?b) 1)) (?b))) :guard (is-const-pos ?b))
  (( / ( * ?x (?a) ) (?b) ) ( / ?x ( / (?b) (?a) ) ) :guard (compare ?b ?a "%0<") :bidir t)
  (( / ( * ?x (?a) ) (?b) ) ( * ?x ( / (?a) (?b) ) ) :guard (compare ?a ?b "%0<") :bidir t)
  (( / ( + ( * ?x (?a) ) ?y ) (?b) ) ( + ( * ?x ( / (?a) (?b) ) ) ( / ?y (?b) ) ) :guard (compare ?a ?b "%0<") :bidir t)
  (( / ( + ?x (?a) ) (?b) ) ( + ( / ?x (?b) ) ( / (?a) (?b) ) ) :guard (compare ?a ?b "%0<") :bidir t))

(defrw2 eq
    ((== ?x ?y) (== ?y ?x))
  ((== ?x ?y) (== (- ?x ?y) 0) :bidir t)
  ((== (+ ?x ?y) ?z) (== ?x (- ?z ?y)) :bidir t)
  #+nil ((== (/ ?x ?y) ?z) (== ?x (* ?z ?y)) :guard (and (typep ?y 'fixnum) (not (zerop ?y))))
  ((== ?x ?x) 1)
  ((== (* ?x ?y) 0) (|| (== ?x 0) (== ?y 0)) :bidir t)
  (( == (max ?x ?y) ?y) (<= ?x ?y) :bidir t)
  (( == (min ?x ?y) ?y) (<= ?y ?x) :bidir t)
  ((<= ?y ?x) ( == (min ?x ?y) ?y) :bidir t)
  ((== (* (?a) ?x) (?b)) 0 :guard (compare ?b ?a "!%0"))
  ((== (max ?x (?c)) 0) 0 :guard (is-const-pos ?c))
  ((== (max ?x (?c)) 0) (== ?x 0) :guard (is-const-neg ?c))
  ((== (min ?x (?c)) 0) 0 :guard (is-const-neg ?c))
  ((== (min ?x (?c)) 0) (== ?x 0) :guard (is-const-pos ?c)))

(defrw2 ineq
    ((!= ?x ?y) (! (== ?x ?y))))

(defrw2 lt
    ((> ?x ?z) (< ?z ?x))
  ((< ?x ?y) (< (* -1 ?y) (* -1 ?x)) :bidir t)
  ((< ?a ?a) 0)
  ((< (+ ?x ?y) ?z) (< ?x (- ?z ?y)) :bidir t)
  ((< ?z (+ ?x ?y)) (< (- ?z ?y) ?x) :bidir t)
  ((< (- ?a (?y)) ?a ) 1 :guard (is-const-pos ?y))
  ((< 0 (?y) ) 1 :guard (is-const-pos ?y))
  ((< (?y) 0 ) 1 :guard (is-const-neg ?y))
  (( < ( min ?x ?y ) ?x ) ( < ?y ?x ))
  (( < ( min ?z ?y ) ( min ?x ?y ) ) ( < ?z ( min ?x ?y ) ) :bidir t)
  (( < ( max ?z ?y ) ( max ?x ?y ) ) ( < ( max ?z ?y ) ?x ) :bidir t)
  (( < ( min ?z ?y ) ( min ?x ( + ?y (?c0) ) ) )
   ( < ( min ?z ?y ) ?x )
   :guard (is-const-pos ?c0))
  (( < ( max ?z ( + ?y (?c0) ) ) ( max ?x ?y ) )
   ( < ( max ?z ( + ?y (?c0) ) ) ?x )
   :guard (is-const-pos ?c0)
   :bidir t)
  (( < ( min ?z ( + ?y (?c0) ) ) ( min ?x ?y ) )
   ( < ( min ?z ( + ?y (?c0) ) ) ?x )
   :guard (is-const-neg ?c0)
   :bidir t)
  (( < ( max ?z ?y ) ( max ?x ( + ?y (?c0) ) ) )
   ( < ( max ?z ?y ) ?x )
   :guard (is-const-neg ?c0))
  (( < ( min ?x ?y ) (+ ?x (?c0)) ) 1 :guard (is-const-pos ?c0))
  ((< (max ?a ?c) (min ?a ?b)) 0)
  ((< (* ?x (?y)) ?z)
   (< ?x ( / (- ( + ?z (?y) ) 1 ) (?y) ) )
   :guard (is-const-pos ?y)
   :bidir t)
  ((< ?y (/ ?x (?z)))
   ( < ( - ( * ( + ?y 1 ) (?z) ) 1 ) ?x )
   :guard (is-const-pos ?z)
   :bidir t)
  ((< (?a) (% ?x (?b))) 1 :guard (compare ?a ?b "<=-a"))
  ((< (?a) (% ?x (?b))) 0 :guard (compare ?a ?b ">=a")))

(defrw2 max
    ((max ?a ?b) (* -1 (min (* -1 ?a) (* -1 ?b)))))

(defrw2 min
    ((min ?a ?b) (min ?b ?a))
  ((min (min ?x ?y) ?z) (min ?x (min ?y ?z)) :bidir t)
  ((min ?x ?x) ?x)
  ((min (max ?x ?y) ?x) ?x)
  ((min (max ?x ?y) (max ?x ?z)) (max (min ?y ?z) ?x) :bidir t)
  ((min (max (min ?x ?y) ?z) ?y) (min (max ?x ?z) ?y) :bidir t)
  ((min (+ ?a ?b) ?c) (+ (min ?b (- ?c ?a)) ?a) :bidir t)
  ((+ (min ?x ?y) ?z) (min (+ ?x ?z) (+ ?y ?z)) :bidir t)
  ((min ?x (+ ?x (?a))) ?x :guard (is-const-pos ?a))
  ((min ?x (+ ?x (?a))) (+ ?x (?a)) :guard (is-const-neg ?a) :bidir t)
  ((* (min ?x ?y) (?z)) (min (* ?x (?z)) (* ?y (?z))) :guard (is-const-pos ?z))
  ((min (* ?x (?z)) (* ?y (?z))) (* (min ?x ?y) (?z)) :guard (is-const-pos ?z))
  ((* (min ?x ?y) (?z)) (max (* ?x (?z)) (* ?y (?z))) :guard (is-const-neg ?z))
  ((max (* ?x (?z)) (* ?y (?z))) (* (min ?x ?y) (?z)) :guard (is-const-neg ?z))
  ((/ (min ?x ?y) (?z)) (min (/ ?x (?z)) (/ ?y (?z))) :guard (is-const-pos ?z))
  ((min (/ ?x (?z)) (/ ?y (?z))) (/ (min ?x ?y) (?z)) :guard (is-const-pos ?z))
  ((/ (max ?x ?y) (?z)) (min (/ ?x (?z)) (/ ?y (?z))) :guard (is-const-neg ?z))
  ((min (/ ?x (?z)) (/ ?y (?z))) (/ (max ?x ?y) (?z)) :guard (is-const-neg ?z))
  (( min ( max ?x (?c0) ) (?c1) ) (?c1) :guard (compare ?c1 ?c0 "<="))
  (( min ( * ( / ?x (?c0) ) (?c0) ) ?x ) ( * ( / ?x (?c0) ) (?c0) ) :guard (is-const-pos ?c0) :bidir t)
  ((min (% ?x (?c0)) (?c1)) (% ?x (?c0)) :guard (compare ?c1 ?c0 ">=a-1"))
  ((min (% ?x (?c0)) (?c1)) (?c1) :guard (compare ?c1 ?C0 "<=-a+1"))
  (( min ( max ?x (?c0) ) (?c1) ) ( max ( min ?x (?c1) ) (?c0) ) :guard (compare ?c0 ?c1 "<="))
  (( max ( min ?x (?c1) ) (?c0) ) ( min ( max ?x (?c0) ) (?c1) ) :guard (compare ?c0 ?c1 "<="))
  (( < ( min ?y ?c0 ) ?c1 ) ( || ( < ?y ?c1 ) ( < ?c0 ?c1 ) ) :bidir t)
  (( < ( max ?y ?c0 ) ?c1 ) ( && ( < ?y ?c1 ) ( < ?c0 ?c1 ) ) :bidir t)
  (( < ?c1 ( max ?y ?c0 ) ) ( || ( < ?c1 ?y ) ( < ?c1 ?c0 ) ) :bidir t)
  (( min ( * ?x (?a) ) (?b) ) ( * ( min ?x ( / (?b) (?a) ) ) (?a) ) :guard (compare ?b ?a "%0<") :bidir t)
  (( min ( * ?x (?a) ) ( * ?y (?b) ) ) ( * ( min ?x ( * ?y ( / (?b) (?a) ) ) ) (?a) ) :guard (compare ?b ?a "%0<") :bidir t)
  (( min ( * ?x (?a) ) (?b) ) ( * ( max ?x ( / (?b) (?a) ) ) (?a) ) :guard (compare ?b ?a "%0>") :bidir t)
  (( min ( * ?x (?a) ) ( * ?y (?b) ) ) ( * ( max ?x ( * ?y ( / (?b) (?a) ) ) ) (?a) ) :guard (compare ?b ?a "%0>") :bidir t))

(defrw2 modulo
    ((% 0 ?x) 0)
  ((% ?x ?x) 0)
  ((% ?x 1) 0)
  ((% (?x) (?c1)) (% (+ (?x) (?c1)) (?c1)) :guard (compare ?c1 ?x "<=a") :bidir t)
  ((% (?x) (?c1)) (% (- (?x) (?c1)) (?c1)) :guard (compare ?c1 ?x "<=a") :bidir t)
  ;; Caviar's mod-minus-* rules are dropped: they assume truncating remainder.
  ((% (- ?x ?y) 2) (% (+ ?x ?y) 2) :bidir t)
  (( % ( + ( * ?x (?c0) ) ?y ) (?c1) ) ( % ?y (?c1) ) :guard (compare ?c0 ?c1 "%0"))
  ((% (* (?c0) ?x) (?c1)) 0 :guard (compare ?c0 ?c1 "%0")))

(defrw2 mul
    ((* ?a ?b) (* ?b ?a))
  ((* ?a (* ?b ?c)) (* (* ?a ?b) ?c) :bidir t)
  ((* ?a 0) 0)
  ((* ?a 1) ?a :bidir t)
  ((* (/ ?a ?b) ?b) (- ?a (% ?a ?b)) :bidir t)
  ((* (max ?a ?b) (min ?a ?b)) (* ?a ?b) :bidir t)
  ((/ (* ?y ?x) ?x) ?y))

(defrw2 not
    ((<= ?x ?y) (! (< ?y ?x)))
  ((! (< ?y ?x)) (<= ?x ?y))
  ((>= ?x ?y) (! (< ?x ?y)))
  ((! (== ?x ?y)) (!= ?x ?y))
  ((! (! ?x)) ?x) ; cannot bidir
  )

(defrw2 or
    ((|| ?x ?y) (! (&& (! ?x) (! ?y))) :bidir t)
  ((|| ?y ?x) (|| ?x ?y)))

(defrw2 sub
    ((- ?a ?b) (+ ?a (* -1 ?b)))  )

;;; Caviar's ConstantFold analysis (trs/mod.rs) as rewrite rules, but with
;;; Halide's (Euclidean) / and % instead of Rust's truncating ones, which
;;; contradict the rules taken from Halide: a = (a/b)*b + a%b, 0 <= a%b < |b|.
;;; As in Caviar, x/0 is not folded and x%0 folds to 0. Booleans are 0/1.
(defrw* const-fold
  ((+ (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (+ ?a ?b))) (yield-rewrite (?n)))))
  ((- (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (- ?a ?b))) (yield-rewrite (?n)))))
  ((* (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (* ?a ?b))) (yield-rewrite (?n)))))
  ((/ (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b) (not (zerop ?b)))
     (let ((?n (* (signum ?b) (floor ?a (abs ?b))))) (yield-rewrite (?n)))))
  ((% (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (zerop ?b) 0 (mod ?a (abs ?b))))) (yield-rewrite (?n)))))
  ((max (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (max ?a ?b))) (yield-rewrite (?n)))))
  ((min (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (min ?a ?b))) (yield-rewrite (?n)))))
  ((! (?a)) :eval
   (when (integerp ?a)
     (let ((?n (if (zerop ?a) 1 0))) (yield-rewrite (?n)))))
  ((< (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (< ?a ?b) 1 0))) (yield-rewrite (?n)))))
  ((> (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (> ?a ?b) 1 0))) (yield-rewrite (?n)))))
  ((<= (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (<= ?a ?b) 1 0))) (yield-rewrite (?n)))))
  ((>= (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (>= ?a ?b) 1 0))) (yield-rewrite (?n)))))
  ((== (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (= ?a ?b) 1 0))) (yield-rewrite (?n)))))
  ((!= (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (= ?a ?b) 0 1))) (yield-rewrite (?n)))))
  ((&& (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (or (zerop ?a) (zerop ?b)) 0 1))) (yield-rewrite (?n)))))
  ((|| (?a) (?b)) :eval
   (when (and (integerp ?a) (integerp ?b))
     (let ((?n (if (or (= ?a 1) (= ?b 1)) 1 0))) (yield-rewrite (?n))))))

(defrw* caviar-all
  add andor and div eq ineq lt max min modulo mul not or sub
  const-fold)

(define-analysis (ast-size :merge #'min :type cost :bottom +inf-cost+)
  ((?f ?x ?y)
   (when-let ((s1 (ast-size ?x))
              (s2 (ast-size ?y)))
     (+ 1 s1 s2)))
  ((?f ?x)
   (when-let ((s (ast-size ?x)))
     (+ 1 s)))
  ((?f) 1))

(defbenchmark :caviar caviar-all ast-size :target-cost 1
  :soft-stall 500 :soft-walk 3 :max-stall 48000 :hard-walk 20)
