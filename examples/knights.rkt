#lang racket/base
;; knights.rkt -- the Knights and Knaves examples, encoded as negation chains.
;;
;; Encoding. A knave is a privative: "knave" = "not knight". So the word itself
;; is a negator, and a knave's speech is one flip around whatever it reports:
;;     the knight says [S]   leaves S alone
;;     the knave says [S]    flips S
;; A sentence's polarity is then what the world must be like for the utterance
;; to have been made. A hypothesis about who is what is consistent when that
;; polarity matches the hypothesis.
;;
;; What the language cannot do: "and", "both", "same as". Those are computed
;; here in Racket and marked (outside).
(require racket/format racket/list racket/string neg/semantics neg/lexicon)

(define all-sentences '())

;; four : string -> (list 1A 1B 2A 2B) each 'neg or 'pos
(define (four str)
  (set! all-sentences (cons str all-sentences))
  (define t (parse-sentence str))
  (for*/list ([d '(concord standard)] [run (list run-A run-B)])
    (define-values (v n) (run d t))
    (if (negative? v) 'neg 'pos)))

(define (show str)
  (define r (four str))
  (printf "  ~a\n      1A ~a  1B ~a  2A ~a  2B ~a\n" str
          (first r) (second r) (third r) (fourth r))
  r)
(define (show! str) (void (show str)))
(define (row1 r) (first r))
(define (row2 r) (third r))
(define (heading s) (printf "\n== ~a\n" s))
(define (says type s) (format "the ~a says [~a]" type s))

;; ------------------------------------------------------------------ lemma
(heading "Lemma: nobody can say \"I am a knave\"")
(for ([type '("knight" "knave")])
  (define r (show (says type "I am a knave")))
  (for ([row (list row1 row2)] [name '("concord" "standard")])
    (define world-says-knight? (eq? (row r) 'pos))
    (printf "      ~a: utterance requires speaker ~a; hypothesis says ~a -> ~a\n"
            name (if world-says-knight? "IS a knight" "is NOT a knight") type
            (if (eq? world-says-knight? (equal? type "knight")) "consistent" "CONTRADICTION"))))

;; ------------------------------------------------------------------ Smullyan
(heading "Smullyan: B says \"A said they are a knave\"; C says \"Don't believe B; they are lying\"")
(printf "  By the lemma B's report is false, so B is a knave (outside).\n")
(for ([type '("knight" "knave")])
  (define r (show (says type "B is lying")))
  (printf "      C as ~a requires B ~a -> ~a\n" type
          (if (eq? (row2 r) 'neg) "not truthful" "truthful")
          (if (eq? (row2 r) 'neg) "consistent" "CONTRADICTION")))
(printf "  C's line as ONE sentence (juxtaposed, not nested):\n")
(show! "Don't believe B they are lying")
(printf "  and as two sentences:\n")
(show! "Don't believe B")
(show! "They are lying")

;; ------------------------------------------------------------------ both knaves
(define (atom-truth str knight?) ; does the atomic claim hold in this world?
  (eq? (eq? (row2 (four str)) 'pos) knight?))
(heading "Alice says \"We are both knaves\"")
(show! "Alice is a knave")
(show! "Bob is a knave")
(for* ([a '(#t #f)] [b '(#t #f)])
  (define claim (and (atom-truth "Alice is a knave" a) (atom-truth "Bob is a knave" b))) ; (outside): and
  (printf "  Alice ~a, Bob ~a: claim is ~a -> ~a\n"
          (if a "knight" "knave ") (if b "knight" "knave ") (if claim "true " "false")
          (if (eq? claim a) "CONSISTENT" "contradiction")))

;; ------------------------------------------------------------------ same / different
(heading "Alice: \"We are the same kind\"  Bob: \"We are of different kinds\"")
(define same-r (show "We are the same kind"))
(define diff-r (show "We are of different kinds"))
(for* ([a '(#t #f)] [b '(#t #f)])
  (define same? (eq? a b))                                   ; (outside): same as
  (define alice-true (eq? (eq? (row2 same-r) 'pos) same?))
  (define bob-true (eq? (eq? (row2 diff-r) 'pos) same?))
  (printf "  Alice ~a, Bob ~a -> ~a\n"
          (if a "knight" "knave ") (if b "knight" "knave ")
          (if (and (eq? alice-true a) (eq? bob-true b)) "CONSISTENT" "contradiction")))

;; ------------------------------------------------------------------ tree frog
(heading "Identity alone: \"Are you a tree frog?\" (he is not)")
(show! (says "knight" "I am not a tree frog"))
(show! (says "knave" "I am not a tree frog"))
(printf "  A knave who lies with a grammatical double negative instead:\n")
(show! "I am not not a tree frog")

;; ------------------------------------------------------------------ fork
(heading "Fork in the road (suppose this door does lead to the castle)")
(printf "  Labyrinth question: would the other guard say this door leads to the castle?\n")
(show! (says "knight" (says "knave" "this door leads to the castle")))
(show! (says "knave" (says "knight" "this door leads to the castle")))
(printf "  Self question: would you say this door leads to the castle?\n")
(show! (says "knight" (says "knight" "this door leads to the castle")))
(show! (says "knave" (says "knave" "this door leads to the castle")))
(printf "  Same self question, lying written as grammatical negation:\n")
(show! "the guard doesn't truly say [the guard doesn't truly say [this door leads to the castle]]")
(printf "  Labyrinth question, lying written as grammatical negation:\n")
(show! "the guard truly says [the guard doesn't truly say [this door leads to the castle]]")

;; ------------------------------------------------------------------ Goodman
(heading "Goodman 1931: B: \"A said 'I am a hunter'\"; B: \"C is a hunter\"; C: \"A is noble\"")
(for ([type '("noble" "hunter")]) (show! (says type "I am a hunter")))
(printf "  Neither can say it, so B's report is false and B is a hunter (outside).\n")
(show! (says "hunter" "C is a hunter"))
(show! (says "noble" "A is noble"))

;; write every sentence out as a #lang neg program
(with-output-to-file "knights-and-knaves.rkt" #:exists 'replace
  (lambda ()
    (printf "#lang neg\n; generated by knights.rkt: every sentence used above\n")
    (for ([s (remove-duplicates (reverse all-sentences))]) (printf "~a.\n" s))))
