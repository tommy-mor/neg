# neg: a Racket #lang where negation is syntax

Write English sentences. The reader turns every negator into a syntactic form,
then each sentence is reduced four ways and the 2x2 is printed.

## Run it

Needs Racket (tested on 9.3; Redex ships with the full distribution).

    raco link -n neg neg        # once, from this folder
    racket examples/labov.rkt   # run the examples
    racket neg/test.rkt         # run the tests

## Write it

    #lang neg
    ; brackets mark an embedded clause
    It ain't no cat [can't get in no coop].
    I didn't see nobody.

Or write terms by hand with `#lang s-exp neg`:

    (sentence "not fake" (neg "not" (lex "fake" (val #f #f ()))))

## The term language

    e ::= (cat w e)       ordinary word, then the rest
        | (neg m e)       grammatical negative: not, n't, no, nobody, never, without ...
        | (lex m e)       privative word: mythical, fake, imaginary, counterfeit ...
        | (clause e e)    embedded clause, then the rest
        | (val c x (w ...))   a value

An n-word is NEG fused with an indeterminate, as in Labov's analysis:
`nobody` reads as `(neg "nobody" (cat "anybody" ...))`.

A value carries two bits. `c`: a concord NEG was registered. `x`: parity of
independent negations. The sentence is negative when they differ.

## The four rule sets

                   A: evaluation contexts      B: structural rules
    1 concord      A1                          (step concord e e')
    2 standard     A2                          (step standard e e')

Rows differ by ONE rule:

    standard:  (neg m (val c x ws)) -> (val c (flip x) ws)    two negatives cancel (XOR)
    concord:   (neg m (val c x ws)) -> (val #t x ws)          all are copies of one NEG (OR)

Columns differ in how they say WHERE a step happens:

- A has one grammar of contexts `E` with a single hole, and every rule is
  written `(in-hole E redex) -> (in-hole E result)`.
- B has no contexts. It has one inference rule per syntactic position, each
  with a step of a subterm as its premise (`in-neg`, `in-cat`, `in-clause-left` ...).

`neg/test.rkt` checks on random terms that A and B give exactly the same
successors, and that every non-value term has exactly one next step.

## Files

- `neg/main.rkt`       the #lang: reader and `sentence` form
- `neg/lexicon.rkt`    word lists and the sentence-to-term parser
- `neg/semantics.rkt`  the Redex language and the four rule sets
- `neg/realize.rkt`    puts the negative back on the surface (attraction vs concord)
- `neg/run.rkt`        runs one sentence through all four and prints the square
- `neg/test.rkt`       tests
- `examples/labov.rkt` examples

## Known limits

- No real parser. Scope is "everything to the right", and you mark clauses by hand.
- A sentence gets ONE polarity bit. That cannot express "no cat can't" = "every cat can",
  and it merges negatives that sit at different depths of embedding.
- Concord here crosses clause boundaries, which Labov reports for AAVE. A dialect
  where concord stops at the clause would need a third rule set.
- Privatives are modelled as a plain flip ("mythical" = "not real"). That is crude.
- The surface generator does not re-inflect verbs ("nobody does sit there").

## Knights and Knaves

`examples/knights.rkt` encodes the classic puzzles. "Knave" is a privative
("not knight"), so the word is itself a negator and a knave's speech is one flip:

    the knave says [the knight says [this door leads to the castle]].

Run `racket examples/knights.rkt` for the puzzle-by-puzzle results. It also
writes `examples/knights-and-knaves.rkt`, the same sentences as a `#lang neg` program.
"And", "both" and "same as" are not in the language; the script computes those in
Racket and says so.
