;
; string-patterns.scm -- Filtering LinkValues of StringValues.
;
; The FilterLink, when given a RuleLink, will filter a stream of data:
; each item in the stream is matched against the rule's pattern, and
; the matching items are re-written.  This demo shows how to filter
; LinkValues of StringValues.  A message arrives as a LinkValue of
; StringValues, and the rule re-writes it, labelling the message and
; echoing its text.
;
; Note that a string cannot be placed directly into a Link, because
; StringValues are Values, and Links can hold only Atoms.  To use a
; string as a literal within the rule, the LinkSignatureLink is used:
; (LinkSignature (Type 'StringValue) (Node "blah")) takes the name of
; the Node that it contains, and constructs a StringValue from it.
;
(use-modules (opencog))

; Set up some boilerplate that all examples will use.
; First -- a source for the strings.  The LinkSignature wraps the
; message into a LinkValue, so that the filter sees the whole message
; as a single item of the stream.
(Pipe
	(Name "string patterns")
	(LinkSignature (Type 'LinkValue)
		(ValueOf (Anchor "rock") (Predicate "blab"))))

; Next -- a tool for placing different demo strings at the source.
(define (set-input VAL)
	(cog-set-value! (Anchor "rock") (Predicate "blab") VAL))

; -----------
; The filter rule.  It matches a LinkValue of three StringValues, and
; re-writes it into a LinkValue of four StringValues, labelling the
; message and prefixing the message text with "you said: ".
(define string-rule
	(Filter
		(Rule
			(VariableList
				(Variable "$from") (Variable "$to") (Variable "$msg"))
			(LinkSignature (Type 'LinkValue)
				(Variable "$from") (Variable "$to") (Variable "$msg"))
			(LinkSignature (Type 'LinkValue)
				(LinkSignature (Type 'StringValue) (Node "PRIVMSG"))
				(Variable "$from")
				(LinkSignature (Type 'StringValue) (Node "you said: "))
				(Variable "$msg")))
		(Name "string patterns")))

; -----------
; Put a message at the source, and run the filter over it.  The first
; and the third StringValues of the message are kept; the second one
; is discarded.
(set-input
	(LinkValue (StringValue "first") (StringValue "sec") (StringValue "third")))

(define filtered (Trigger string-rule))
(format #t "The re-written message is: ~A\n" filtered)

; ----------------- That's all, Folks! The End! -----------------
