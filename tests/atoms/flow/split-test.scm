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
; Splitting on a delimiter: the delimiter is the name of the second
; arg. It is matched as a substring, so "is" is found both inside
; "this" and as a standalone word; both occurrences are consumed,
; and the whitespace between them is kept. (This is Example F of
; the Split directive language plan.)

(define delim-splitter
	(Split (Concept "this is a test") (Concept "is")))

(define parts (Trigger delim-splitter))
(format #t "Delimiter split: ~A" parts)

(test-assert "delim-list"
	(equal? parts (LinkValue (Concept "th") (Concept " ") (Concept " a test"))))

; -------------------------------------------------------------
; Several delimiters: a StringValue with several components gives
; several distinct delimiters, and the string splits wherever any
; of them occurs. A Value cannot sit inside a Link, so the
; StringValue is fetched with ValueOf.

(cog-set-value! (Anchor "rock") (Predicate "delims")
	(StringValue "a" "sd" "f"))

(define multi-splitter
	(Split (Concept "1a2sd3f4") (ValueOf (Anchor "rock") (Predicate "delims"))))

(define parts (Trigger multi-splitter))
(format #t "Multi-delimiter split: ~A" parts)

(test-assert "multi-delim-list"
	(equal? parts (LinkValue (Concept "1") (Concept "2") (Concept "3") (Concept "4"))))

; -------------------------------------------------------------
; A delimiter replaces whitespace entirely: with the delimiter "/",
; spaces are ordinary characters and are kept.

(define nospace-splitter
	(Split (Concept "x y z") (Concept "/")))

(define parts (Trigger nospace-splitter))
(format #t "Delimiter vs whitespace: ~A" parts)

(test-assert "delim-keeps-spaces"
	(equal? parts (LinkValue (Concept "x y z"))))

; -------------------------------------------------------------
; Batch input with a delimiter: each component is split
; independently, one StringValue per component.

(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "a/b/c" "x y z"))

(define batch-splitter
	(Split (ValueOf (Anchor "rock") (Predicate "blab")) (Concept "/")))

(define parts (Trigger batch-splitter))
(format #t "Batch delimiter split: ~A" parts)

(test-assert "batch-delim-list"
	(equal? parts
		(LinkValue
			(StringValue "a" "b" "c")
			(StringValue "x y z"))))

; -------------------------------------------------------------
; Typespec with a delimiter: (Split (Type T) <string> <delimiter>)
; splits the Node's name on the delimiter, and the parts become
; Nodes of the input's type, wrapped into type T.

(define typespec-delim
	(Split (Type 'ListLink) (Concept "a/b/c") (Concept "/")))

(define parts (Trigger typespec-delim))
(format #t "Typespec delimiter split: ~A" parts)

(test-assert "typespec-delim-list"
	(equal? parts (ListLink (Concept "a") (Concept "b") (Concept "c"))))

; -------------------------------------------------------------
; Delimiters as a List of Nodes: each Node's name is a delimiter.

(define list-splitter
	(Split (Concept "1a2sd3f4") (List (Item "a") (Item "sd") (Item "f"))))

(define parts (Trigger list-splitter))
(format #t "List-delimiter split: ~A" parts)

(test-assert "list-delim"
	(equal? parts (LinkValue (Concept "1") (Concept "2") (Concept "3") (Concept "4"))))

; -------------------------------------------------------------
; Delimiters as a Set of Nodes: same as a List; a Set is unordered,
; but the split does not depend on the order of the delimiters.

(define set-splitter
	(Split (Item "1a2sd3šį4žė")
		(Set (Item "a") (Item "sd") (Item "šį") (Item "žė"))))

(define parts (Trigger set-splitter))
(format #t "Set-delimiter split: ~A" parts)

(test-assert "set-delim"
	(equal? parts (LinkValue (Item "1") (Item "2") (Item "3") (Item "4"))))

; -------------------------------------------------------------
(cog-set-value! (Anchor "rock") (Predicate "blab")
	(StringValue "1a9sd8šį4žė"))

(cog-set-value! (Anchor "rock") (Predicate "delulu")
		(Set (Item "a") (Item "sd") (Item "šį") (Item "žė")))

(define fun-splitter
	(Split
		(ValueOf (Anchor "rock") (Predicate "blab"))
		(ValueOf (Anchor "rock") (Predicate "delulu"))))

(define farts (Trigger fun-splitter))
(format #t "Functional delimiter split: ~A" farts)

(test-assert "fun-delim"
	(equal? farts (StringValue "1" "9" "8" "4")))

; -------------------------------------------------------------
(test-end tname)

(opencog-test-end)
