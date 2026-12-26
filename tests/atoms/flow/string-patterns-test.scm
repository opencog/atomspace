#! /usr/bin/env guile
-s
!#
;
; string-patterns-test.scm -- Unit test for the string-patterns.scm demo.
;
; Tests the demo at examples/flow/string-patterns.scm.  The demo wires
; a rewrite rule for three-field messages through several filters: one
; reading a message stream directly, one reading TransposeColumn-ified
; string vectors, and one reading messages split from single strings.
; Each stage of the demo is verified here.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "string-patterns-test")
(test-begin tname)

; -----------
; The boilerplate, identical to the demo.
(Pipe
	(Name "message source")
	(ValueOf (Anchor "some where") (Predicate "some key")))

(define (set-input VAL)
	(cog-set-value! (Anchor "some where") (Predicate "some key") VAL))

(Define
	(DefinedProcedure "my rewrite rule")
	(Rule
		(VariableList
			(Variable "$from") (Variable "$to") (Variable "$msg"))
		(LinkSignature (Type 'LinkValue)
			(Variable "$from") (Variable "$to") (Variable "$msg"))
		(LinkSignature (Type 'LinkValue)
			(Item "PRIVMSG")
			(Variable "$from")
			(Item "you said: ")
			(Variable "$msg"))))

(Define
	(DefinedProcedure "three field matcher")
	(Filter
		(DefinedProcedure "my rewrite rule")
		(Name "message source")))

; -----------
; A single message.  The VoidValue terminator is discarded, for it
; does not match the rule.
(set-input
	(LinkValue
		(LinkValue
			(StringValue "first") (StringValue "second") (StringValue "third"))
		(VoidValue)))

(test-assert "single-message"
	(equal? (TriggerLink (DefinedProcedure "three field matcher"))
		(LinkValue
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "first")
				(Item "you said: ")
				(StringValue "third")))))

; -----------
; A multi-message stream.  The first and the last message do not have
; three fields, and so they are discarded; the middle two are
; re-written.  ItemNodes and StringValues are mixed freely, for the
; variables of the rule are untyped.
(set-input
	(LinkValue
		(LinkValue (StringValue "the one and only"))
		(LinkValue (Item "little old me") (Item "oh hey") (StringValue "okay then"))
		(LinkValue (StringValue "first") (StringValue "second") (StringValue "third"))
		(LinkValue
			(StringValue "first") (StringValue "second") (StringValue "third")
			(StringValue "fourth") (StringValue "fifth"))))

(test-assert "multi-message"
	(equal? (TriggerLink (DefinedProcedure "three field matcher"))
		(LinkValue
			(LinkValue
				(Item "PRIVMSG")
				(Item "little old me")
				(Item "you said: ")
				(StringValue "okay then"))
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "first")
				(Item "you said: ")
				(StringValue "third")))))

; -----------
; The TransposeColumn variant.  First, validate the transpose rule:
; a message arriving as a string vector is transposed into a
; LinkValue of scalar StringValues.
(Pipe
	(Name "transposed messages")
	(Filter
		(Rule
			(Variable "$msg")
			(Variable "$msg")
			(TransposeColumn (Variable "$msg")))
		(Name "message source")))

(set-input (LinkValue (LinkValue (StringValue "aaa" "bbb" "ccc"))))

(test-assert "transpose-rule"
	(equal? (TriggerLink (Name "transposed messages"))
		(LinkValue
			(LinkValue
				(StringValue "aaa")
				(StringValue "bbb")
				(StringValue "ccc")))))

; The rewrite rule, applied to the transposed source.
(Define
	(DefinedProcedure "transpose matcher")
	(Filter
		(DefinedProcedure "my rewrite rule")
		(Name "transposed messages")))

(test-assert "transpose-matcher"
	(equal? (TriggerLink (DefinedProcedure "transpose matcher"))
		(LinkValue
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "aaa")
				(Item "you said: ")
				(StringValue "ccc")))))

; Messages that do not fit the pattern of triples are discarded.
(set-input
	(LinkValue
		(LinkValue (StringValue "alpha" "bravo" "charlie"))
		(LinkValue (StringValue "delta" "echo" "foxtrot"))
		(LinkValue (StringValue "fail"))
		(LinkValue (StringValue "fail" "harder" "and" "more"))
		(LinkValue (StringValue "golf" "hotel" "india"))))

(test-assert "transpose-many"
	(equal? (TriggerLink (DefinedProcedure "transpose matcher"))
		(LinkValue
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "alpha")
				(Item "you said: ")
				(StringValue "charlie"))
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "delta")
				(Item "you said: ")
				(StringValue "foxtrot"))
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "golf")
				(Item "you said: ")
				(StringValue "india")))))

; -----------
; The Split variant.  Messages arrive as single strings.  Split
; breaks them into word vectors, and TransposeColumn turns each
; vector into a LinkValue of scalar StringValues.
(set-input
	(LinkValue
		(StringValue "hello cousin charlie")
		(StringValue "not going so well, eh?")
		(StringValue "how about now?")))

(test-assert "split-rule"
	(equal? (TriggerLink (Split (Name "message source")))
		(LinkValue
			(StringValue "hello" "cousin" "charlie")
			(StringValue "not" "going" "so" "well," "eh?")
			(StringValue "how" "about" "now?"))))

(Pipe
	(Name "split messages")
	(Filter
		(Rule
			(Variable "$msg")
			(Variable "$msg")
			(TransposeColumn (Split (Variable "$msg"))))
		(Name "message source")))

(test-assert "split-messages"
	(equal? (TriggerLink (Name "split messages"))
		(LinkValue
			(LinkValue
				(StringValue "hello")
				(StringValue "cousin")
				(StringValue "charlie"))
			(LinkValue
				(StringValue "not")
				(StringValue "going")
				(StringValue "so")
				(StringValue "well,")
				(StringValue "eh?"))
			(LinkValue
				(StringValue "how")
				(StringValue "about")
				(StringValue "now?")))))

; The rewrite rule, applied to the split messages; the five-word
; message is discarded.
(Define
	(DefinedProcedure "split matcher")
	(Filter
		(DefinedProcedure "my rewrite rule")
		(Name "split messages")))

(test-assert "split-matcher"
	(equal? (TriggerLink (DefinedProcedure "split matcher"))
		(LinkValue
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "hello")
				(Item "you said: ")
				(StringValue "charlie"))
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "how")
				(Item "you said: ")
				(StringValue "now?")))))

; -----------
(test-end tname)
(opencog-test-end)
