#lang racket/base
;; #lang neg -- English sentences in, negation structure out.
;;
;; Write plain sentences, one or more per line, ending in . ! or ?
;; Mark an embedded clause with [square brackets]. Lines starting with ; are comments.
;; You can also write terms by hand with:  #lang s-exp neg
(require "run.rkt")
(provide (rename-out [neg-module-begin #%module-begin])
         sentence #%datum #%app #%top #%top-interaction)

(define-syntax-rule (neg-module-begin form ...)
  (#%module-begin form ...))

;; (sentence "source text" term) : the negators are syntax inside `term`
(define-syntax-rule (sentence src term)
  (run-sentence src 'term))

(module reader racket/base
  (require "lexicon.rkt")
  (provide read-syntax read)
  (define (read-syntax src in)
    (datum->syntax #f `(module neg-program neg ,@(parse-port in))))
  (define (read in) (syntax->datum (read-syntax #f in))))
