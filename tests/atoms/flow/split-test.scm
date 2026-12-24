#! /usr/bin/env guile
-s
!#
;
; split-test.scm -- Verify that SplitLink works.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "split-test")
(test-begin tname)

; -------------------------------------------------------------
; Base function: split on whitespace.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "this is a test" "and so is this"))

(define splitter
	(Split (ValueOf (Anchor "rock") (Predicate "blab"))))

(define words (Trigger splitter))
(format #t "Split into words: ~A" words)

(define expected
	(LinkValue
		(StringValue "this" "is" "a" "test")
		(StringValue "and" "so" "is" "this")))

(test-assert "word-list" (equal? words expected))

; -------------------------------------------------------------
; Eat excess whitespace.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "  this  \t\t   is  a  test  " " and so  \r\n\t  is this  "))

(define words (Trigger splitter))
(format #t "Excess whitespace words: ~A" words)

(test-assert "eat-list" (equal? words expected))

; -------------------------------------------------------------
; Scalar input: a StringValue with a single component splits to a
; bare StringValue of the parts, with no LinkValue wrapper.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "this is a test"))

(define words (Trigger splitter))
(format #t "Scalar split: ~A" words)

(define expected
	(StringValue "this" "is" "a" "test"))

(test-assert "scalar-list" (equal? words expected))

; -------------------------------------------------------------
; Like above, but for a node

(define splatter
	(Split (Concept "  this  \t\t   is  a  test  and so  \r\n\t  is this  ")))

(define words (Trigger splatter))
(format #t "Splatter into words: ~A" words)

(define expected
	(LinkValue
		(Concept "this")
		(Concept "is")
		(Concept "a")
		(Concept "test")
		(Concept "and")
		(Concept "so")
		(Concept "is")
		(Concept "this")))

(test-assert "splatter-list" (equal? words expected))

; -------------------------------------------------------------
; Like above, but specifying the output type.

(define splutter
	(Split
		(Type 'ListLink)
		(Concept "  this  \t\t   is  a  test  and so  \r\n\t  is this  ")))

(define words (Trigger splutter))
(format #t "Splutter into words: ~A" words)

(define expected
	(ListLink
		(Concept "this")
		(Concept "is")
		(Concept "a")
		(Concept "test")
		(Concept "and")
		(Concept "so")
		(Concept "is")
		(Concept "this")))

(test-assert "splutter-list" (equal? words expected))

; -------------------------------------------------------------
(test-end tname)

(opencog-test-end)
