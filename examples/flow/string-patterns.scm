;
; string-patterns.scm -- Pattern-matching and filtering StringValues.
;
; RuleLinks define rewrite rules; FilterLinks apply them to an input
; stream. A common task is to match and filter a stream of input strings.
; This demo shows how this can be done.
;
(use-modules (opencog))

; Set up some boilerplate that all examples will use.
; First -- a source for the strings.
(Pipe
	(Name "string source")
	(ValueOf (Anchor "some where") (Predicate "some key")))

; Next -- a tool for placing different demo strings at the source.
(define (set-input VAL)
	(cog-set-value! (Anchor "some where") (Predicate "some key") VAL))

; -----------
; The filter rule.  It matches a LinkValue vector of three strings,
; re-writes it into a vector of four strings.
(Define
	(DefinedProcedure "three field matcher")
	(Filter
		(Rule
			; Declaration of the variables that will hold the message parts.
			(VariableList
				(Variable "$from") (Variable "$to") (Variable "$msg"))

			; Messages that match this pattern will be accepted;
			; anything else will be rejected.
			(LinkSignature (Type 'LinkValue)
				(Variable "$from") (Variable "$to") (Variable "$msg"))

			; Mesages will be rewritten into this form. The first and
			; third part of the incoming message will be echoed.
			(LinkSignature (Type 'LinkValue)
				(Item "PRIVMSG")
				(Variable "$from")
				(Item "you said: ")
				(Variable "$msg")))

		; The source of strings to which the Rule will be applied.
		(Name "string source")))

; -----------
; Place a message at the source. Or, more precisely, place a
; void-terminated string stream at the source. The VoidValue
; is not strictly neccessary; it just helps illustrate that the
; first LinkValue wraps a message stream, and the second wraps
; the message itself.
(set-input
	(LinkValue
		(LinkValue
			(StringValue "first") (StringValue "second") (StringValue "third"))
		(VoidValue)))

(Trigger (DefinedProcedure "three field matcher"))

; A multi-message example. The first and last message fail to match
; the Guard protecting the input to the rule, and so are discarded.
; The second and third messages have three parts, and thus pass through
; the rewrite rule, generating output.
;
; This example also freely mixes ItemNodes and StringValues. The filter
; accepts either, because the VariableNodes are untyped.
(set-input
	(LinkValue
		(LinkValue
			(StringValue "the one and only"))
		(LinkValue
			(Item "little old me") (Item "oh hey") (StringValue "okay then"))
		(LinkValue
			(StringValue "first") (StringValue "second") (StringValue "third"))
		(LinkValue
			(StringValue "first") (StringValue "second") (StringValue "third")
			(StringValue "fourth") (StringValue "fifth"))))

(Trigger (DefinedProcedure "three field matcher"))

; ----------------- That's all, Folks! The End! -----------------
