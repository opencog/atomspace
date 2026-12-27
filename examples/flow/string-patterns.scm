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
; String vectors work too, and can often provide a simpler way of working.
(set-input
	(LinkValue
		(StringValue "one" "two" "three")
		(VoidValue)))

(Trigger (DefinedProcedure "three field matcher"))

; -----------
; A multi-message example. The first and last message fail to match
; the Guard protecting the input to the rule, and so are discarded.
; The second and third messages have three parts, and thus pass through
; the rewrite rule, generating output.
;
; This example also freely mixes ItemNodes, StringValues, ConceptNodes
; and NumberNodes. The filter any of these, because the VariableNodes
; are untyped. The TypedVariable could be used in the match pattern to
; provide stricter typing, e.g. by rejecting numbers.
(set-input
	(LinkValue
		(LinkValue
			(StringValue "the one and only"))
		(LinkValue
			(Item "little old me") (Item "oh hey") (StringValue "okay then"))
		(StringValue "first" "second" "third")
		(StringValue "first" "second" "third" "fourth" "fifth")
		(LinkValue
			(Concept "dog") (Item "horse") (Number 42))))

(Trigger (DefinedProcedure "three field matcher"))

; -----------
; The SplitLink can split strings according to whitespace or other
; delimiters. This can be even more convenient for text processing.
(set-input
	(LinkValue
		(StringValue "hello cousin charlie")
		(StringValue "not going so well, eh?")
		(StringValue "how about now?")))

; The default string splitter splits along whitespace.
(Trigger (Split (Name "message source")))

; Since the splitter can split entire batches of strings, that entire
; batch can be fed into the filter. Here's one easy way of doing it:
(set-input (Trigger (Split (Name "message source"))))
(Trigger (DefinedProcedure "three field matcher"))

; -----------
; The location of the splitter can be moved into the filter input.
; This might be more appropriate for stream sources.
; But first, reset the input.
(set-input
	(LinkValue
		(StringValue "alpha bravo charlie")
		(StringValue "delta echo foxtrot")
		(StringValue "golf hotel india")))

; Split the inputs as they arrive:
(Define
	(DefinedProcedure "split matcher")
	(Filter
		(DefinedProcedure "my rewrite rule")
		(Split (Name "message source"))))

; Watch it run. Whee!
(Trigger (DefinedProcedure "split matcher"))

; -----------
; A variation on the above demo. Here, the strings will be split on
; slashes, instead of whitespace, and a GlobNode will be used to perform
; greedy matching to zero or more intervening strings.

; A pipeline to extract URL components from a stream of URL's.
(Define
	(DefinedProcedure "url matcher")
	(Filter
		(Rule
			; The URL parts: protocol, host, path, file name.
			; By default, Globs match one or more. Here, we specialize
			; to indicate that zero or more components can be matched.
			(VariableList
				(Variable "$proto") (Variable "$host")
				(TypedVariable (Glob "$path") (Interval (Number 0) (Number -1)))
				(Variable "$filename"))

			; The Glob is greedy and matches everything in the middle.
			(LinkSignature (Type 'LinkValue)
				(Variable "$proto") (Variable "$host")
				(Glob "$path")
				(Variable "$filename"))

			; The rewrite echoes back the split, dropping the proto
			(LinkSignature (Type 'LinkValue)
				(Variable "$host") (Glob "$path") (Variable "$filename")))

		; The input will be pre-processed by the splitter, before matching.
		(Split (Name "message source") (Item "/"))))

; Place a collection of URLs at the source.
(set-input
	(LinkValue
		(StringValue "file://localhost/music/beatles/revolver.mp3")
		(StringValue "http://opencog.org/wiki/About")
		(StringValue "https://en.wikipedia.org/wiki/Atomese")
		(StringValue "https://linas.org/blog/")
		(StringValue "not a url at all")))

; Run it. The Glob matches the middle region of each URL, collecting
; up and wrapping all of the matched tokens in a LinkValue.
(Trigger (DefinedProcedure "url matcher"))

; Reassemble, using PasteLink to insert slashes between path components.
(Trigger
	(Filter
		(Rule
			(Variable "$bdy") ; vardecl -- match anything
			(Variable "$bdy") ; match the entire body
			(Paste (Variable "$bdy") (Item "/"))) ; insert slashes
		(DefinedProcedure "url matcher")))

; ----------------- That's all, Folks! The End! -----------------
