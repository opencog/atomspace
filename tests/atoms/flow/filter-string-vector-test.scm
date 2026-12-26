#! /usr/bin/env guile
-s
!#
;
; filter-string-vector-test.scm -- Verify that FilterLink can pattern-
; match streams of multi-string StringValues directly.  Each string
; vector is exploded into a LinkValue of scalar StringValues before
; matching, so that a LinkSignature rule can match it, without needing
; a TransposeColumn stage in the pipeline.  See also the demo at
; examples/flow/string-patterns.scm.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "filter-string-vector-test")
(test-begin tname)

; Place a stream of messages at a well-known location.  The messages
; arrive as string vectors: the first and the last match the rule
; below, the scalar one and the arity-four one are discarded.
(cog-set-value!
	(Node "strvec place") (Predicate "strvec key")
	(LinkValue
		(StringValue "one" "two" "three")
		(StringValue "solo")
		(StringValue "four" "five" "six" "seven")
		(StringValue "a" "b" "c")))

; A rewrite rule matching a triple of strings, echoing them back
; reversed, tagged.  The rule needs no TransposeColumn stage: the
; string vectors are matched directly.
(define strvec-filter
	(Filter
		(Rule
			(VariableList
				(Variable "$aaa") (Variable "$bbb") (Variable "$ccc"))
			(LinkSignature (Type 'LinkValue)
				(Variable "$aaa") (Variable "$bbb") (Variable "$ccc"))
			(LinkSignature (Type 'LinkValue)
				(Item "got:")
				(Variable "$ccc") (Variable "$aaa") (Variable "$bbb")))
		(ValueOf (Node "strvec place") (Predicate "strvec key"))))

(test-assert "string-vector match"
	(equal? (TriggerLink strvec-filter)
		(LinkValue
			(LinkValue
				(Item "got:")
				(StringValue "three") (StringValue "one") (StringValue "two"))
			(LinkValue
				(Item "got:")
				(StringValue "c") (StringValue "a") (StringValue "b")))))

; A bare-variable pattern matches the raw StringValue, so the vectors
; are passed through unchanged; they are not exploded.  The retry only
; happens after a match failure, so pre-existing matching behavior is
; preserved.
(define strvec-passthru-filter
	(Filter
		(Variable "$msg")
		(ValueOf (Node "strvec place") (Predicate "strvec key"))))

(test-assert "string-vector passthru"
	(equal? (TriggerLink strvec-passthru-filter)
		(LinkValue
			(StringValue "one" "two" "three")
			(StringValue "solo")
			(StringValue "four" "five" "six" "seven")
			(StringValue "a" "b" "c"))))

; A scalar string is unaffected: it matches a bare variable and is
; passed through unchanged.
(cog-set-value!
	(Node "strvec place") (Predicate "strvec key")
	(LinkValue (StringValue "just one")))

(test-assert "scalar passthru"
	(equal? (TriggerLink strvec-passthru-filter)
		(LinkValue (StringValue "just one"))))

(test-end tname)
(opencog-test-end)
