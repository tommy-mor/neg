#lang racket/base
;; semantics.rkt -- one term language, four sets of reduction rules.
;;
;;                    A: evaluation contexts        B: structural rules
;;                    (Felleisen & Friedman)        (Plotkin)
;;   1 concord        A1                            (step concord e e')
;;   2 standard       A2                            (step standard e e')
;;
;; A value (val c x (w ...)) carries two bits and the words with negators removed:
;;   c  "a concord NEG has been registered"   (only dialect 1 sets it)
;;   x  parity of the independent negations   (dialect 2 flips it; privatives flip it in both)
;; The sentence is negative exactly when c and x differ.
;; A privative word leaves its positive counterpart behind and flips x:
;; "is mythical" = "is not real", "is a knave" = "is not a knight".
;;
;; The whole difference between the two dialects is one rule:
;;   standard:  (neg m (val c x ws)) -> (val c (flip x) ws)   every negative counts; two cancel
;;   concord:   (neg m (val c x ws)) -> (val #t x ws)         every negative is a copy of one NEG
;; Flip is XOR (the group Z/2). Concord is OR (an idempotent semilattice).
(require redex/reduction-semantics racket/bool
         (only-in "lexicon.rkt" privative-counterpart))
(provide NEG A1 A2 step run-A run-B step-A step-B negative? value-words)

(define-language NEG
  [e ::= v (neg m e) (lex m e) (cat w e) (clause e e)]
  [v ::= (val c x (w ...))]
  [c x ::= boolean]
  [m w ::= string]
  [d ::= concord standard]
  ;; A: the evaluation context. Exactly one hole; its position fixes what
  ;; reduces next: innermost-rightmost first, embedded clause before remainder.
  [E ::= hole (neg m E) (lex m E) (cat w E) (clause E e) (clause v E)])

(define-metafunction NEG
  flip : boolean -> boolean
  [(flip #t) #f] [(flip #f) #t])
(define-metafunction NEG
  counterpart : m -> w
  [(counterpart m) ,(privative-counterpart (term m))])
(define-metafunction NEG
  either : boolean boolean -> boolean
  [(either #f #f) #f] [(either boolean_1 boolean_2) #t])
(define-metafunction NEG
  differ : boolean boolean -> boolean
  [(differ boolean_1 boolean_1) #f] [(differ boolean_1 boolean_2) #t])

;; ---------------------------------------------------------------- column A
;; Reduction semantics: each rule names a redex, and "in-hole E" says the
;; redex may sit anywhere an evaluation context allows. No congruence rules.
(define common
  (reduction-relation
   NEG
   (--> (in-hole E (cat w (val c x (w_1 ...))))
        (in-hole E (val c x (w w_1 ...)))
        word)
   (--> (in-hole E (lex m (val c x (w ...))))
        (in-hole E (val c (flip x) ((counterpart m) w ...)))
        privative)
   (--> (in-hole E (clause (val c_1 x_1 (w_1 ...)) (val c_2 x_2 (w_2 ...))))
        (in-hole E (val (either c_1 c_2) (differ x_1 x_2) (w_1 ... w_2 ...)))
        clause)))

(define A1 ; concord
  (extend-reduction-relation
   common NEG
   (--> (in-hole E (neg m (val c x (w ...))))
        (in-hole E (val #t x (w ...)))
        concord)))

(define A2 ; standard
  (extend-reduction-relation
   common NEG
   (--> (in-hole E (neg m (val c x (w ...))))
        (in-hole E (val c (flip x) (w ...)))
        cancel)))

;; ---------------------------------------------------------------- column B
;; Structural operational semantics: the same axioms, but "where the step
;; happens" is spelled out as one inference rule per syntactic position,
;; each with a transition of a subterm as its premise.
(define-judgment-form NEG
  #:mode (step I I O)
  #:contract (step d e e)
  ;; axioms
  [--------------------------------------------------------------- "word"
   (step d (cat w (val c x (w_1 ...))) (val c x (w w_1 ...)))]
  [--------------------------------------------------------------- "privative"
   (step d (lex m (val c x (w ...))) (val c (flip x) ((counterpart m) w ...)))]
  [--------------------------------------------------------------- "clause"
   (step d (clause (val c_1 x_1 (w_1 ...)) (val c_2 x_2 (w_2 ...)))
         (val (either c_1 c_2) (differ x_1 x_2) (w_1 ... w_2 ...)))]
  [--------------------------------------------------------------- "concord"
   (step concord (neg m (val c x (w ...))) (val #t x (w ...)))]
  [--------------------------------------------------------------- "cancel"
   (step standard (neg m (val c x (w ...))) (val c (flip x) (w ...)))]
  ;; structural rules
  [(step d e e_1)
   --------------------------------------------------------------- "in-neg"
   (step d (neg m e) (neg m e_1))]
  [(step d e e_1)
   --------------------------------------------------------------- "in-lex"
   (step d (lex m e) (lex m e_1))]
  [(step d e e_1)
   --------------------------------------------------------------- "in-cat"
   (step d (cat w e) (cat w e_1))]
  [(step d e_1 e_3)
   --------------------------------------------------------------- "in-clause-left"
   (step d (clause e_1 e_2) (clause e_3 e_2))]
  [(step d e_2 e_3)
   --------------------------------------------------------------- "in-clause-right"
   (step d (clause v e_2) (clause v e_3))])

;; ---------------------------------------------------------------- drivers
(define (step-A dialect t)
  (apply-reduction-relation (if (eq? dialect 'concord) A1 A2) t))
(define (step-B dialect t)
  (judgment-holds (step ,dialect ,t e_1) e_1))

(define ((run stepper) dialect t)
  (let loop ([t t] [n 0])
    (define next (stepper dialect t))
    (cond [(null? next) (values t n)]
          [(null? (cdr next)) (loop (car next) (add1 n))]
          [else (error 'neg "nondeterministic step at ~s" t)])))
(define run-A (run step-A))
(define run-B (run step-B))

(define (negative? v) (xor (cadr v) (caddr v)))
(define (value-words v) (cadddr v))
