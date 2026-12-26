#! /usr/bin/env guile
-s
!#
;
; string-filter-test.scm -- Unit test for the simplified demo
; at examples/flow/string-patterns.scm.
;
; The simplified demo drops the TransposeColumn stages entirely:
; messages may arrive as string vectors, which the three-field rewrite
; rule matches directly.  Split batches can be fed into the filter,
; and the splitter can also be moved into the filter input.  The final
; stage splits URL's on slashes and matches them with a GlobNode
; guarded to absorb zero or more path tokens.  Each stage of the demo
; is verified here.
;
; The older demo, which used TransposeColumn to explode string vectors,
; is still tested by string-patterns-test.scm.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "string-filter-test")
(test-begin tname)

; -----------
; The boilerplate, identical to the demo.
(Pipe
	(Name "message source")
	(ValueOf (Anchor "some where") (Predicate "some key")))

(define (set-input VAL)
	(cog-set-value! (Anchor "some where") (Predicate "some key") VAL))

; -----------
; The rewrite rule, identical to the demo.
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
; A single message, void-terminated.  The VoidValue is discarded, for
; it does not match the rule.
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
; A single message arriving as a string vector.  The vector is matched
; directly; no TransposeColumn stage is needed.
(set-input
	(LinkValue
		(StringValue "one" "two" "three")
		(VoidValue)))

(test-assert "single-vector"
	(equal? (TriggerLink (DefinedProcedure "three field matcher"))
		(LinkValue
			(LinkValue
				(Item "PRIVMSG")
				(StringValue "one")
				(Item "you said: ")
				(StringValue "three")))))

; -----------
; A multi-message stream.  The arity-one message and the arity-five
; string vector are discarded; the rest are re-written.  This example
; freely mixes ItemNodes, ConceptNodes, NumberNodes and StringValues,
; and string vectors as well, because the variables of the rule are
; untyped.
(set-input
	(LinkValue
		(LinkValue (StringValue "the one and only"))
		(LinkValue (Item "little old me") (Item "oh hey") (StringValue "okay then"))
		(StringValue "first" "second" "third")
		(StringValue "first" "second" "third" "fourth" "fifth")
		(LinkValue (Concept "dog") (Item "horse") (Number 42))))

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
				(StringValue "third"))
			(LinkValue
				(Item "PRIVMSG")
				(Concept "dog")
				(Item "you said: ")
				(Number 42)))))

; -----------
; The Split variant.  Messages arrive as single strings.  Split breaks
; them into word vectors, which the filter matches directly.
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

; The splitter can split entire batches of strings; the whole batch can
; then be fed into the filter.
(set-input (TriggerLink (Split (Name "message source"))))

(test-assert "split-matcher"
	(equal? (TriggerLink (DefinedProcedure "three field matcher"))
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
; The location of the splitter can be moved into the filter input.
(set-input
	(LinkValue
		(StringValue "alpha bravo charlie")
		(StringValue "delta echo foxtrot")
		(StringValue "golf hotel india")))

(Define
	(DefinedProcedure "split matcher")
	(Filter
		(DefinedProcedure "my rewrite rule")
		(Split (Name "message source"))))

(test-assert "split-in-filter"
	(equal? (TriggerLink (DefinedProcedure "split matcher"))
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
; The URL variation.  The strings are split on slashes instead of
; whitespace, and a GlobNode absorbs the intervening path tokens.  The
; Glob is guarded by an Interval of 0..-1, so it matches zero or more
; tokens; it is greedy, taking as much of the middle as it can while
; still leaving the file name.
(Define
	(DefinedProcedure "url matcher")
	(Filter
		(Rule
			(VariableList
				(Variable "$proto") (Variable "$host")
				(TypedVariable (Glob "$path") (Interval (Number 0) (Number -1)))
				(Variable "$filename"))
			(LinkSignature (Type 'LinkValue)
				(Variable "$proto") (Variable "$host")
				(Glob "$path")
				(Variable "$filename"))
			(LinkSignature (Type 'LinkValue)
				(Variable "$host") (Glob "$path") (Variable "$filename")))
		(Split (Name "message source") (Item "/"))))

(set-input
	(LinkValue
		(StringValue "file://localhost/music/beatles/revolver.mp3")
		(StringValue "http://opencog.org/wiki/About")
		(StringValue "https://en.wikipedia.org/wiki/Atomese")
		(StringValue "https://linas.org/blog/")
		(StringValue "not a url at all")))

; The matched path comes back as a sub-vector of the tokens the Glob
; absorbed.  The blog URL has no path tokens: the zero-or-more glob
; matches nothing, and an empty LinkValue is echoed.  The trailing
; entry is not a URL: a single token cannot fit the pattern, so it is
; discarded.
(test-assert "url-matcher"
	(equal? (TriggerLink (DefinedProcedure "url matcher"))
		(LinkValue
			(LinkValue
				(StringValue "localhost")
				(LinkValue
					(StringValue "music")
					(StringValue "beatles"))
				(StringValue "revolver.mp3"))
			(LinkValue
				(StringValue "opencog.org")
				(LinkValue
					(StringValue "wiki"))
				(StringValue "About"))
			(LinkValue
				(StringValue "en.wikipedia.org")
				(LinkValue
					(StringValue "wiki"))
				(StringValue "Atomese"))
			(LinkValue
				(StringValue "linas.org")
				(LinkValue)
				(StringValue "blog")))))

; -----------
(test-end tname)
(opencog-test-end)
