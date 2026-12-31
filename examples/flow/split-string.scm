;
; split-string.scm -- Splitting strings into parts.
;
; The SplitLink can be used to break strings into parts. This demo
; shows a variety of different styles that can be used to achieve various
; effects.
;
(use-modules (opencog))

; Set up some boilerplate that all examples will use.
; First -- a source for the strings.
(Pipe
	(Name "string source")
	(ValueOf (Anchor "rock") (Predicate "blab")))

; Next -- a tool for placing different demo strings at the source.
(define (set-input VAL)
	(cog-set-value! (Anchor "rock") (Predicate "blab") VAL))

; -------------------------------------------------------------
; Split a scalar StringValue on whitespace.

(set-input (StringValue "this is a test"))

; Run the splitter. The result is a StringValue vector.
(Trigger (Split (Name "string source")))

; Reassemble it, without intervening spaces.
(Trigger (Paste (Split (Name "string source"))))

; Reassemble it, glueing with a hash mark.
(Trigger (Paste (Split (Name "string source")) (Item " #")))

; It is often convenient to have a list of scalars, rather than a
; vector. The TransposeColumnLink can be used to achieve this.
(Trigger (TransposeColumn (Split (Name "string source"))))

; Doing it twice turns it back into a vector:
(Trigger (TransposeColumn
	(TransposeColumn (Split (Name "string source")))))

; Rewriting rules can be applied with a FilterLink. The following
; Re-writes a list of StringValues to a list of ItemNodes.
; Note that the TransposeColumn was used to provide an input sequence.
(Trigger
	(Filter
		(Rule (Variable "$x") (Variable "$x")
			(LinkSignature (Type 'Item) (Variable "$x")))
		(TransposeColumn
			(Split (Name "string source")))))

; The above returned the collection of strings in a LinkValue.
; It can be convenient to have actual Links, instead of Values
; to hold the result. The CollectionOfLink can be used to change
; the type of a container.
(Trigger
	(CollectionOf (Type 'List)
	(Filter
		(Rule (Variable "$x") (Variable "$x")
			(LinkSignature (Type 'Item) (Variable "$x")))
		(TransposeColumn
			(Split (Name "string source"))))))

; -------------------------------------------------------------
; Split a vector StringValue on whitespace.

(set-input (StringValue "some words" "and even more of them"))

; Splitting a vector will return a list of vectors.
(Trigger (Split (Name "string source")))

; It is reasonable to ask that the list of vectors be concatenated
; into one long vector. Currently, there aren't any Atom types that
; can do this in one gulp. but it can be done by transposing the
; vectors into lists, concatenating the lists, and then transposing
; the final list back into a a vector. Not efficient, but it works.
(Trigger
	(TransposeColumn
		(Concatenate
			(Filter
				(Rule (Variable "$x") (Variable "$x")
					(TransposeColumn (Variable "$x")))
				(Split (Name "string source"))))))

; -------------------------------------------------------------
; Splitting Nodes.  Node names are always scalars; they can never be
; vectors. Thus, the result cannot be a "Node vector"; instead, a
; LinkValue of the same Node type is returned.

(set-input (Concept "a phrase describing a concept"))

(Trigger (Split (Name "string source")))

; The SplitLink is a type of CollectionOfLink, and thus can be used to
; specify an output type. If the default ListValue output is not wanted,
; a different type can be specified:
(Trigger (Split (Type 'ListLink) (Name "string source")))

; SetLinks are UnorderedLinks, and store contents based on a hash.
(Trigger (Split (Type 'SetLink) (Name "string source")))

; -------------------------------------------------------------
; Explicitly setting a delimiter; the default above was whitespace.

(set-input (StringValue "this/is/a/test"))

; A single Node specifies one delimiter. It can be any utf-8
; single character or string.
(Trigger (Split (Name "string source") (Item "/")))

; Convert it back to a backslash
(Trigger (Paste (Split (Name "string source") (Item "/")) (Item "\\")))

; Multiple delimiters; the list is disjoined, any one will do.
(set-input (StringValue "one,two;three,four"))
(Trigger (Split (Name "string source")
	(List (Item ",") (Item ";"))))

; Same as above, using a SetLink. Sets are unordered Links.
(Trigger (Split (Name "string source")
	(Set (Item ",") (Item ";"))))

; ----------------- That's all, Folks! The End! -----------------
