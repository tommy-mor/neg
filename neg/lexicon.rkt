#lang racket/base
;; lexicon.rkt -- turn an English sentence into a term whose negators are syntax.
;;
;; A sentence becomes a right-nested chain. Every negator takes scope over
;; everything to its right (a crude stand-in for c-command):
;;
;;   (cat w e)        an ordinary word w, then the rest
;;   (neg m e)        a GRAMMATICAL negative m: not, n't, no, nobody, never ...
;;   (lex m e)        a PRIVATIVE word m: mythical, fake, imaginary ...
;;   (clause e1 e2)   a bracketed embedded clause e1, then the rest e2
;;   (val #f #f ())   end of sentence
;;
;; Following Labov's analysis, an n-word is NEG fused with an indeterminate:
;; nobody = NEG + anybody. So "nobody" parses to (neg "nobody" (cat "anybody" ...)).
(require racket/string racket/list racket/port)
(provide parse-port parse-sentence n-word->any any->n-word aux? privative?
         indeterminate? negate-aux privative-counterpart)

(define n-words
  (hash "no" "any" "nobody" "anybody" "nothing" "anything" "never" "ever"
        "nowhere" "anywhere" "none" "any" "neither" "either" "nor" "or"))
(define any-words
  (hash "any" "no" "anybody" "nobody" "anyone" "no one" "anything" "nothing"
        "ever" "never" "anywhere" "nowhere" "either" "neither"))
(define irregular-contractions
  (hash "ain't" "is" "can't" "can" "cannot" "can" "won't" "will" "shan't" "shall"))
(define auxiliaries
  '("is" "are" "am" "was" "were" "be" "do" "does" "did" "can" "could" "will"
    "would" "shall" "should" "have" "has" "had" "must" "might" "may"))
;; A privative word names the absence of something. It maps to the thing it denies:
;; "a knave" = "not a knight", "lying" = "not truthful", "different" = "not same".
(define privatives
  (hash "mythical" "real" "fake" "real" "imaginary" "real" "fictional" "real"
        "fictitious" "real" "nonexistent" "real" "counterfeit" "real"
        "pretend" "real" "bogus" "real" "phony" "real" "apocryphal" "real"
        "false" "true" "untrue" "true" "falsely" "truly"
        "lying" "truthful" "liar" "truth-teller" "lies" "tells-truth"
        "knave" "knight" "knaves" "knights" "hunter" "noble" "hunters" "nobles"
        "different" "same"))
(define (privative-counterpart w) (hash-ref privatives w "real"))

(define (n-word->any w) (hash-ref n-words w #f))
(define (any->n-word w) (hash-ref any-words w #f))
(define (indeterminate? w) (and (any->n-word w) #t))
(define (aux? w) (and (member w auxiliaries) #t))
(define (privative? w) (hash-has-key? privatives w))
(define (negate-aux w)
  (cond [(member w '("is" "are" "am")) "ain't"]
        [(equal? w "can") "can't"]
        [(equal? w "will") "won't"]
        [else (string-append w "n't")]))

;; contraction-stem : string -> (or/c string #f)
(define (contraction-stem w)
  (cond [(hash-ref irregular-contractions w #f)]
        [(and (> (string-length w) 3) (string-suffix? w "n't"))
         (substring w 0 (- (string-length w) 3))]
        [else #f]))

(define (clean tok)
  (define t (string-downcase (regexp-replace* #rx"[\u2018\u2019]" tok "'")))
  (regexp-replace* #px"^[^a-z'\\[\\]]+|[^a-z'\\[\\]]+$" t ""))

(define (tokenize str)
  (filter (lambda (s) (not (string=? s "")))
          (map clean (regexp-match* #px"\\[|\\]|[^\\s\\[\\]]+" str))))

;; split-clause : (listof string) -> (values inner rest), toks begins after "["
(define (split-clause toks)
  (let loop ([ts toks] [depth 0] [acc '()])
    (cond [(null? ts) (error 'neg "unclosed [ in sentence")]
          [(equal? (car ts) "[") (loop (cdr ts) (add1 depth) (cons (car ts) acc))]
          [(equal? (car ts) "]")
           (if (zero? depth)
               (values (reverse acc) (cdr ts))
               (loop (cdr ts) (sub1 depth) (cons (car ts) acc)))]
          [else (loop (cdr ts) depth (cons (car ts) acc))])))

(define (build toks)
  (cond
    [(null? toks) '(val #f #f ())]
    [(equal? (car toks) "[")
     (define-values (inner rest) (split-clause (cdr toks)))
     `(clause ,(build inner) ,(build rest))]
    [(equal? (car toks) "]") (error 'neg "stray ] in sentence")]
    [else
     (define w (car toks))
     (define rest (build (cdr toks)))
     (cond [(equal? w "not") `(neg ,w ,rest)]
           [(equal? w "without") `(neg ,w (cat "with" ,rest))]
           [(n-word->any w) => (lambda (any) `(neg ,w (cat ,any ,rest)))]
           [(contraction-stem w) => (lambda (stem) `(cat ,stem (neg ,w ,rest)))]
           [(privative? w) `(lex ,w ,rest)]
           [else `(cat ,w ,rest)])]))

(define (parse-sentence str) (build (tokenize str)))

;; parse-port : input-port -> (listof `(sentence ,source ,term))
(define (parse-port in)
  (define text
    (string-join
     (for/list ([line (in-lines in)]
                #:unless (regexp-match? #px"^\\s*;" line))
       line)
     " "))
  (for/list ([s (regexp-split #px"(?<=[.!?])\\s+" (string-trim text))]
             #:unless (string=? (string-trim s) ""))
    `(sentence ,(string-trim s) ,(parse-sentence s))))
