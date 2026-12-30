#lang racket/base
;; realize.rkt -- put the negative back on the surface, two ways.
;; This is a rough generator, enough to show where the negative lands.
;;
;; attraction (standard English, after Labov): the single NEG is realized once.
;;   If an indeterminate (any, anybody, ever ...) comes before the first
;;   auxiliary, the negative MUST attach to it:  anybody does ... -> nobody does ...
;;   Otherwise it attaches to the auxiliary as "not" and later indeterminates stay any-.
;; concord: the NEG is also copied onto the first auxiliary and onto every
;;   indeterminate:  ... is any ... any ... -> ... ain't no ... no ...
(require racket/list racket/string "lexicon.rkt")
(provide realize)

(define (index-where lst pred)
  (for/first ([w (in-list lst)] [i (in-naturals)] #:when (pred w)) i))

(define some-words
  (hash "any" "some" "anybody" "somebody" "anyone" "someone"
        "anything" "something" "anywhere" "somewhere" "ever" "once"))

(define (realize words negative? style)
  (define ws
    (cond
      [(not negative?) (for/list ([w (in-list words)]) (hash-ref some-words w w))]
      [(eq? style 'attraction)
       (define i (index-where words indeterminate?))
       (define a (index-where words aux?))
       (cond [(and i (or (not a) (< i a)))
              (list-set words i (any->n-word (list-ref words i)))]
             [a (append (take words (add1 a)) '("not") (drop words (add1 a)))]
             [else (append '("it" "is" "not" "so" "that") words)])]
      [else ; concord
       (define a (index-where words aux?))
       (define with-aux
         (if a (list-set words a (negate-aux (list-ref words a))) words))
       (define spread
         (for/list ([w (in-list with-aux)]) (or (any->n-word w) w)))
       (if (or a (ormap indeterminate? words))
           spread
           (append '("it" "ain't" "so" "that") spread))]))
  (string-join ws " "))
