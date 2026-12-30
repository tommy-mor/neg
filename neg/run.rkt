#lang racket/base
;; run.rkt -- evaluate one sentence in all four quadrants and print the square.
(require racket/list racket/string racket/format "semantics.rkt" "realize.rkt")
(provide run-sentence negators)

;; negators : term -> (values grammatical lexical), in sentence order
(define (negators t)
  (let loop ([t t] [g '()] [l '()])
    (case (car t)
      [(val) (values (reverse g) (reverse l))]
      [(cat) (loop (caddr t) g l)]
      [(neg) (loop (caddr t) (cons (cadr t) g) l)]
      [(lex) (loop (caddr t) g (cons (cadr t) l))]
      [(clause)
       (define-values (g1 l1) (negators (cadr t)))
       (define-values (g2 l2) (negators (caddr t)))
       (values (append (reverse g) g1 g2) (append (reverse l) l1 l2))])))

(define (verdict v) (if (negative? v) "NEGATIVE" "affirmative"))

(define (run-sentence src t)
  (define-values (g l) (negators t))
  (define-values (a1 na1) (run-A 'concord t))
  (define-values (a2 na2) (run-A 'standard t))
  (define-values (b1 nb1) (run-B 'concord t))
  (define-values (b2 nb2) (run-B 'standard t))
  (unless (and (equal? a1 b1) (equal? a2 b2) (= na1 nb1) (= na2 nb2))
    (error 'neg "columns A and B disagree on ~s" src))
  (define (cell v n) (~a (verdict v) " in " n " steps" #:min-width 26))
  (printf "~a\n" src)
  (printf "  negators: ~a grammatical ~s, ~a privative ~s\n"
          (length g) g (length l) l)
  (printf "  term: ~s\n" t)
  (printf "               A: contexts                 B: structural rules\n")
  (printf "  1 concord    ~a  ~a\n" (cell a1 na1) (cell b1 nb1))
  (printf "  2 standard   ~a  ~a\n" (cell a2 na2) (cell b2 nb2))
  (printf "  read as 1, said with concord:     ~a\n"
          (realize (value-words a1) (negative? a1) 'concord))
  (printf "  read as 2, said with attraction:  ~a\n\n"
          (realize (value-words a2) (negative? a2) 'attraction)))
