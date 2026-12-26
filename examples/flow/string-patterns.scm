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
	(Name "message source")
	(ValueOf (Anchor "some where") (Predicate "some key")))

; Next -- a tool for placing different demo strings at the source.
(define (set-input VAL)
	(cog-set-value! (Anchor "some where") (Predicate "some key") VAL))

; -----------
; The rewrite rule.  It matches a LinkValue vector of three strings,
; re-writes it into a vector of four strings.
(Define
	(DefinedProcedure "my rewrite rule")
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
			(Variable "$msg"))))

; The filter that applies the rewrite rule. The above Rule could
; have been inlined into the Filter, instead of wiring indirectly
; through the DefinedProcedure. But installing it indirectly makes
; later parts of this demo simpler.
(Define
	(DefinedProcedure "three field matcher")
	(Filter
		; The rule definition.
		(DefinedProcedure "my rewrite rule")
		; The source of strings to which the Rule will be applied.
		(Name "message source")))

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

; -----------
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

; -----------

; Define a new rewrite rule. This one accepts string vectors,
; and transposes them into columns.
(Pipe
	(Name "transposed messages")
	(Filter
		(Rule
			(Variable "$msg")  ; The variable declaration.
			(Variable "$msg")  ; The input -- match anything.
			(TransposeColumn (Variable "$msg"))) ; The output: transpose.
		(Name "message source"))) ; The message feed for above.

; Place a message at the source.
(set-input
	(LinkValue
		(LinkValue (StringValue "aaa" "bbb" "ccc"))))

; Validate the transpose rule. Just to be clear about what it does.
(Trigger (Name "transposed messages"))

; Define a new pipeline emplying the old message rewrite rule.
; This pipeline differs only in specifying a different meesage
; source.
(Define
	(DefinedProcedure "transpose matcher")
	(Filter
		; The rule definition -- same as before.
		(DefinedProcedure "my rewrite rule")
		; The source of strings -- the transposed messages.
		(Name "transposed messages")))

; Run the old rule on the new message source.
(Trigger (DefinedProcedure "transpose matcher"))

; The point of the TransposeColumn variant of this demo was to allow
; messages arriving as string vectors. These are more compact, more
; convenient. Note how some messages fail to fit the pattern of triples.
(set-input
	(LinkValue
		(LinkValue (StringValue "alpha" "bravo" "charlie"))
		(LinkValue (StringValue "delta" "echo" "foxtrot"))
		(LinkValue (StringValue "fail"))
		(LinkValue (StringValue "fail" "harder" "and" "more"))
		(LinkValue (StringValue "golf" "hotel" "india"))))

(Trigger (DefinedProcedure "transpose matcher"))

; -----------
; A sequence of messages, now presented as single strings.
(set-input
	(LinkValue
		(StringValue "hello cousin charlie")
		(StringValue "not going so well, eh?")
		(StringValue "how about now?")))

; The string splitter will split these along whitespace, by default.
(Trigger (Split (Name "message source")))

; Use Split to split the messages on whitespace. Use transpose to
; turn each one into a column, suitable for pattern matching.
(Pipe
	(Name "split messages")
	(Filter
		(Rule
			(Variable "$msg")  ; The variable declaration.
			(Variable "$msg")  ; The input -- match anything.
			(TransposeColumn (Split (Variable "$msg")))) ; The output.
		(Name "message source"))) ; The message feed for above.

; Run it. Verify that the output is as exxpected.
(Trigger (Name "split messages"))

; Wire in this brand new message source to the old rewrite rule.
(Define
	(DefinedProcedure "split matcher")
	(Filter
		(DefinedProcedure "my rewrite rule")
		(Name "split messages")))

; Watch it run. Whee!
(Trigger (DefinedProcedure "split matcher"))

; -----------
; A collection of URLs. Each URL is split on its slashes, and the
; resulting vector is matched by a pattern in which a GlobNode
; absorbs the middle region -- the file path. The protocol and the
; host are matched by plain variables; the Glob stands for the
; directory run between the host and the file name.

(Pipe
	(Name "split URLs")
	(Filter
		(Rule
			(Variable "$url")	; The variable declaration.
			(Variable "$url")	; The input -- match anything.
			(TransposeColumn	; The output: split into a column.
				(Split (Variable "$url") (Item "/"))))
		(Name "message source")))	; The message feed for above.

(Define
	(DefinedProcedure "url matcher")
	(Filter
		(Rule
			; The URL parts: protocol, host, path, file name.
			(VariableList
				(Variable "$proto") (Variable "$host")
				(Glob "$path")
				(Variable "$filename"))

			; The body accepts vectors of four or more parts; the
			; Glob absorbs one or more middle parts, which is the
			; file path.
			(LinkSignature (Type 'LinkValue)
				(Variable "$proto") (Variable "$host")
				(Glob "$path")
				(Variable "$filename"))

			; The rewrite echoes the host, the path, and the file
			; name. The path comes back as a sub-vector, holding
			; whatever run of directories the Glob absorbed. Note
			; that the rewrite must refer to the declared Glob
			; itself; a plain (Variable "$path") would be a
			; different atom, and would not be substituted.
			(LinkSignature (Type 'LinkValue)
				(Variable "$host") (Glob "$path") (Variable "$filename")))
		(Name "split URLs")))

; Place a collection of URLs at the source.
(set-input
	(LinkValue
		(StringValue "file://localhost/music/beatles/revolver.mp3")
		(StringValue "http://opencog.org/wiki/About")
		(StringValue "https://en.wikipedia.org/wiki/Atomese")
		(StringValue "not a url at all")))

; Watch it run. The Glob matches the middle region of each URL.
; The last entry has no slashes, so it yields a one-part column,
; which cannot fit the pattern, and is discarded. Whee!
(Trigger (DefinedProcedure "url matcher"))

; ----------------- That's all, Folks! The End! -----------------
