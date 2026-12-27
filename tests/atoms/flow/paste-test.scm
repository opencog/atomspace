#! /usr/bin/env guile
-s
!#
;
; paste-test.scm -- Verify that PasteLink works.
;
; PasteLink is the inverse of SplitLink: it concatenates the components
; of a StringValue into a single string. (Stage 3: no delimiter yet.)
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
(test-end tname)
(opencog-test-end)
