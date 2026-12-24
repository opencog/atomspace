;
; split-string.scm -- Splitting strings into parts.
;
; The SplitLink breaks a string into parts at the whitespace.  This
; demo shows the two input forms, and the output form that matches
; each of them:
;
; * A scalar string -- a StringValue holding a single component --
;   splits into a bare StringValue of the parts.  There is no wrapper,
;   because there is only one string to report on.
;
; * A batch of strings -- a StringValue holding several components --
;   is split "in batch": each component is split independently, and the
;   result is a LinkValue holding one StringValue per component.  The
;   LinkValue wrapper is present exactly because the input was a vector.
;
; A Value cannot sit inside a Link, so the string to be split is placed
; in the AtomSpace where it can be found by reference, and is fetched
; with the ValueOfLink.  (See flow-string.scm for the general idea.)
;
(use-modules (opencog))

; -------------------------------------------------------------
; A scalar string splits into a bare StringValue of the parts.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "this is a test"))

(define splitter
	(Split (ValueOf (Anchor "rock") (Predicate "blab"))))

(define words (cog-execute! splitter))
(format #t "Split into words: ~A" words)

; -------------------------------------------------------------
; Excess whitespace is eaten.  The same sentence, padded with extra
; whitespace, splits to the very same parts.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "  this  \t\t   is  a  test  "))

(define words (cog-execute! splitter))
(format #t "Excess whitespace: ~A" words)

; -------------------------------------------------------------
; A batch of strings is split independently, one StringValue per
; component.  Here the two components "this is a test" and
; "and so is this" each split into their own parts.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "this is a test" "and so is this"))

(define words (cog-execute! splitter))
(format #t "Batch split: ~A" words)

; -------------------------------------------------------------
; Splitting a Node.  The name of a Node is split, and the parts are
; returned as Nodes of the same type.

(define splatter
	(Split (Concept "  this  \t\t   is  a  test  and so  \r\n\t  is this  ")))

(define parts (cog-execute! splatter))
(format #t "Node split: ~A" parts)

; ----------------- That's all, Folks! The End! -----------------