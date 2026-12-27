#! /usr/bin/env guile
-s
!#
;
; paste-test.scm -- Verify that PasteLink works.
;
; PasteLink is the inverse of SplitLink: it joins a collection of
; strings into a single string, inserting an optional delimiter (or a
; cycling vector of delimiters) between them. The input is flattened
; fully recursively; nodes and numbers are stringified.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "paste-test")
(test-begin tname)

; -------------------------------------------------------------
; Concatenate several components into one string.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "a" "b" "c"))

(define paster (Paste (ValueOf (Anchor "rock") (Predicate "blab"))))
(define glued (Trigger paster))
(format #t "Paste a b c: ~A" glued)

(test-assert "concat-plain"
	(equal? glued (StringValue "abc")))

; -------------------------------------------------------------
; A space held as one of the components survives the concatenation.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "hello" " " "world"))

(define glued2 (Trigger (Paste (ValueOf (Anchor "rock") (Predicate "blab")))))
(format #t "Paste hello-space-world: ~A" glued2)

(test-assert "concat-space"
	(equal? glued2 (StringValue "hello world")))

; -------------------------------------------------------------
; A single-component StringValue pastes to itself.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "solo"))

(define glued3 (Trigger (Paste (ValueOf (Anchor "rock") (Predicate "blab")))))
(format #t "Paste solo: ~A" glued3)

(test-assert "concat-single"
	(equal? glued3 (StringValue "solo")))

; -------------------------------------------------------------
; A single delimiter is inserted between the components.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "a" "b" "c"))

(define glued4 (Trigger
	(Paste (ValueOf (Anchor "rock") (Predicate "blab")) (Item "/"))))
(format #t "Paste a b c with slash: ~A" glued4)

(test-assert "delim-single"
	(equal? glued4 (StringValue "a/b/c")))

; -------------------------------------------------------------
; Several delimiters are used in turn, cycling back to the first once
; the end is reached; there is no trailing delimiter.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "a" "b" "c" "d"))

(define glued5 (Trigger
	(Paste (ValueOf (Anchor "rock") (Predicate "blab"))
		(List (Item "x") (Item "y")))))
(format #t "Paste a b c d with x,y cycling: ~A" glued5)

(test-assert "delim-cycle"
	(equal? glued5 (StringValue "axbycxd")))

; -------------------------------------------------------------
; Atom input: a List of Nodes is pasted from their names.

(define glued6 (Trigger (Paste (List (Item "a") (Item "b") (Item "c")))))
(format #t "Paste list of nodes: ~A" glued6)

(test-assert "atom-list"
	(equal? glued6 (StringValue "abc")))

; -------------------------------------------------------------
; Nested lists are flattened fully recursively, and the flattened
; parts take the delimiters in turn.

(define glued7 (Trigger
	(Paste (List (Item "a") (List (Item "b") (Item "c"))))))
(format #t "Paste nested list: ~A" glued7)

(test-assert "atom-nested"
	(equal? glued7 (StringValue "abc")))

(define glued8 (Trigger
	(Paste (List (Item "a") (List (Item "b") (Item "c"))) (Item "/"))))
(format #t "Paste nested list with slash: ~A" glued8)

(test-assert "atom-nested-delim"
	(equal? glued8 (StringValue "a/b/c")))

; -------------------------------------------------------------
; Numbers are pasted in text form.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(FloatValue 42))

(define glued9 (Trigger (Paste (ValueOf (Anchor "rock") (Predicate "blab")))))
(format #t "Paste number: ~A" glued9)

(test-assert "number"
	(equal? glued9 (StringValue "42")))

; -------------------------------------------------------------
; A nested LinkValue, as produced by a Glob match, is flattened fully
; recursively; an empty LinkValue contributes nothing.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(LinkValue
		(StringValue "https:")
		(LinkValue (StringValue "wiki"))
		(LinkValue)
		(StringValue "Atomese")))

(define glued10 (Trigger
	(Paste (ValueOf (Anchor "rock") (Predicate "blab")) (Item "/"))))
(format #t "Paste nested LinkValue: ~A" glued10)

(test-assert "linkvalue-nested"
	(equal? glued10 (StringValue "https:/wiki/Atomese")))

; -------------------------------------------------------------
; LinkValue members may be atoms as well as values; the atoms
; contribute their names.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(LinkValue (Item "PRIVMSG") (StringValue "hello") (Item "world")))

(define glued11 (Trigger
	(Paste (ValueOf (Anchor "rock") (Predicate "blab")) (Item " "))))
(format #t "Paste LinkValue with atoms: ~A" glued11)

(test-assert "linkvalue-atoms"
	(equal? glued11 (StringValue "PRIVMSG hello world")))

; -------------------------------------------------------------
(test-end tname)
(opencog-test-end)
