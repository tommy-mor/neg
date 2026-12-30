#lang racket/base
;; test.rkt -- A and B must be the same relation; 1 and 2 must differ where expected.
(require rackunit redex/reduction-semantics "semantics.rkt" "lexicon.rkt")

(define (polarity run dialect str)
  (define-values (v n) (run dialect (parse-sentence str)))
  (if (negative? v) 'neg 'pos))

;; Labov's sentence: negative under concord, affirmative when negatives cancel
(define labov "It ain't no cat [can't get in no coop]")
(check-equal? (polarity run-A 'concord labov) 'neg)
(check-equal? (polarity run-A 'standard labov) 'pos)
(check-equal? (polarity run-B 'concord labov) 'neg)
(check-equal? (polarity run-B 'standard labov) 'pos)

;; one negative: the dialects agree
(check-equal? (polarity run-A 'concord "I didn't see anybody") 'neg)
(check-equal? (polarity run-A 'standard "I didn't see anybody") 'neg)
;; two: they part
(check-equal? (polarity run-A 'concord "I didn't see nobody") 'neg)
(check-equal? (polarity run-A 'standard "I didn't see nobody") 'pos)
;; three: they meet again
(check-equal? (polarity run-A 'standard "Nobody doesn't like nothing") 'neg)
;; privatives are not absorbed by concord
(check-equal? (polarity run-A 'concord "The unicorn is not mythical") 'pos)
(check-equal? (polarity run-A 'concord "The unicorn ain't never mythical") 'pos)

;; a privative leaves "real" behind
(let-values ([(v n) (run-A 'standard (parse-sentence "The unicorn is mythical"))])
  (check-equal? (value-words v) '("the" "unicorn" "is" "real"))
  (check-true (negative? v)))

;; On 2000 random terms per dialect, a context step and a structural step
;; produce exactly the same set of successors.
(for ([d '(concord standard)])
  (redex-check NEG e
               (equal? (step-A d (term e)) (step-B d (term e)))
               #:attempts 2000 #:print? #f))
;; ... and every term is a value or takes exactly one step (unique decomposition).
(redex-check NEG e
             (let ([n (length (step-A 'standard (term e)))])
               (if (redex-match? NEG v (term e)) (= n 0) (= n 1)))
             #:attempts 2000 #:print? #f)
(displayln "all tests passed")
