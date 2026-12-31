;
; count-pipeline.scm -- multi-stage pipeline that counts things
;
; Named pipes allow long data processing systems to be constructed.
; This demo creates a multi-stage pipeline that counts how often
; different Atom types appear in the AtomSpace, sorting the counts,
; and finally printing the results in a form suitable for graphing.
;
; The pipeline processing stages are written in "pure" Atomese,
; avoiding scheme as much as (currently) possible.  Each stage of the
; pipeline is a small individual step. Many of these stages could have
; been combined to create a shorter pipeline which larger more complex
; steps. It seems better, however, to leave that as an exercise to the
; reader, so as to make the demo as easy to understand as possible.
;
(use-modules (opencog))

; The start of the pipeline. Define a MeetLink that, when executed,
; will return a list of all Atoms in the AtomSpace. Executing the
; NameNode will cause the MeetLink to run. That is, the NameNode
; assigns a name to the output of the MeetLink.
(PipeLink
	(Name "get-all-atoms")
	(Meet
		(Variable "$atom") ; vardecl
		(Variable "$atom") ; match anything, everything
	))

; Execute, if desired, to visually verify that the expected results
; can be obtained. Note: the results are NOT cached: each execution
; will return the AtomSpace contents, at the time of execution.
; (TriggerLink (Name "get-all-atoms"))
; ---------------------------------------------------------

; Define a rewrite rule that will convert the list of all Atoms to a
; list of the Type of each Atom. This rule is chained to the end of the
; getter, above, so that when this rule is run, it will run the earlier
; step in the chain (to get it's input data.)
;
; The rule itself is presumably self-explanatory: it accepts any Atom,
; and then applies TypeOfLink to it.
(PipeLink
	(Name "get-types")
	(Filter
		(Rule
			(TypedVariable (Variable "$atom") (Type 'Atom)) ; vardecl
			(Variable "$atom") ; body - accept everything
			(TypeOf (DontExec (Variable "$atom")))) ; rewrite
		(Name "get-all-atoms")))

; Execute, if desired, to visually verify the results. Executing this
; will run the full pipeline: A fresh copy of the AtomSpace contents
; will be fetched before applying the TypeOf rewrite rule.
; (TriggerLink (Name "get-types"))
; ---------------------------------------------------------

; Chain a rewrite that counts each Type as it occurs. As before, this
; is chained onto the end of the previous pipe. The variable declaration
; for the rewrite rule accepts only TypeNodes; this is not really needed
; here but is illustrative. The count attaches a vector to the
; TypeNode itself, and increments this by the vector "0 0 1". Why this?
; No particular reason; it serves only to illustrate that the increments
; are themselves vectors (of arbitrary length).
;
(Pipe
	(Name "count-types")
	(Filter
		(Rule
			(TypedVariable (Variable "$typ") (Type 'Type)) ; vardecl
			(Variable "$typ") ; body - accept everything
			(IncrementValue (Variable "$typ") (Predicate "cnt") (Number 0 0 1)))
		(Name "get-types")))

; This is the end of the line: nothing else makes use of the output of
; this stage. Thus, in order to force the counting to be done, to run
; the whole pipeline, it must be manually executed/triggered.  One word
; of caution: this will run the pipeline each time that it is executed,
; and so will double-count, triple-count, etc. when run more than once.

(Trigger (Name "count-types"))
; ---------------------------------------------------------
; ---------------------------------------------------------

; The start of a second data-graphing pipeline. This takes the list of
; types, and de-duplicates it, creating a set in which each Type appears
; only once.  The CollectionOfLink is a container-rewriting tool. It
; accepts as input, any list or set (the (Name "get-types") returns a
; LinkValue) and places that input into a different container: here, a
; UnisetValue, which performs deduplication on its contents.
(Pipe
	(Name "unique-types")
	(CollectionOf (TypeNode 'UnisetValue)
		(Name "get-types")))

; Run the pipeline, if you are curious about what it generates.
; (TriggerLink  (Name "unique-types"))
; ---------------------------------------------------------

; Create a pipeline stage that will sort the set of unique types into
; order by count, with the most frequently-occuring types first. This
; requires creating a comparison relation that will determine the sort
; order.
;
; The order relation is presumably obvious: more or less.
; * It takes two inputs, left and right.
; * It gets the Value attached at the key (Predicate "cnt") on each.
; * This value was a vector, of the form (0 0 N) for some count N..
; * The ElementOf extracts the third number, zero-based.
; * The LessThan compares the left and right counts.
; * The NotLink is a trick, to make sure that N <> N, so that two
;   different types, having the same count, compare as not-equal.
;   Were they treated as equal, then one of the two would have been
;   discarded.
; * The DefineLink is used, instead of PipeLink, because this is a
;   function definition, not a pipeline stage. The function has two
;   free-floating inputs: left and right, that are not attached to
;   anything. The VariableNodes assign names to the inputs, and are
;   used in the "internal wiring" of the function. The Define is used
;   to give a name the function.

(DefineLink
	(DefinedPredicate "count-order")
	(Lambda
		(VariableList (Variable "left") (Variable "right"))
		(Not
			(LessThan
				(ElementOf (Number 2)
					(ValueOf (Variable "left") (Predicate "cnt")))
				(ElementOf (Number 2)
					(ValueOf (Variable "right") (Predicate "cnt")))))))

; A pipeline stage that converts the input set into a sorted set.
; Previously, that conversion was done with a `CollectionOfLink`;
; here, the `LinkSignatureLink` is used. The difference between the
; two hinges on a technicality.
(Pipe
	(Name "sorted-types")
	(LinkSignature
		(TypeNode 'SortedValue)
		(DefinedPredicate "count-order")
		(Name "unique-types")))

; ---------------------------------------------------------
; Print (output) the counts in a format such that some graphing
; system can graph them.
;
; Perhaps the most interesting part is that the filter guards against
; printing TypeNodes without a count on them.  The reason that not
; everything has a count yet is because we ran
; `(TriggerLink (Name "count-types"))` a long long time ago, and added
; many new types to the AtomSpace since then. We could fix this by
; running the counter again. But we can also use a guard.
;
; Accessing a missing count would cause an exception to be thrown.
; To guard against this, a predicate, the EqualLink, is used to
; validate expected signature.
;
(Pipe
	(Name "list of structures")
	(Filter
		(Rule
			; The basic vardecl
			(TypedVariable (Variable "$typ") (Type 'Type))

			; Specify a body that rejects types without counts.
			; The guard explicitly checks that a count is present.
			(And
				(Present (Variable "$typ"))
				(Equal
					(Type 'FloatValue)
					(TypeOf (ValueOf (Variable "$typ") (Predicate "cnt")))))

			; Package up the results into a "structure" consisting
			; Values of various types -- some strings interleaved
			; with some numbers.
			(LinkSignature (Type 'LinkValue)
				(Node "Usage count of type: ")
				(Variable "$typ")
				(Node " is equal to ")
				(ElementOf (Number 2)
					(ValueOf (Variable "$typ") (Predicate "cnt")))
				(Node "\n")))
		(Name "sorted-types")))

; Run this pipeline.
(Trigger (Name "list of structures"))

; The above is a structured Atomese blob. It can be converted to one
; long string using PasteLink.  The PasteLink will flatten the nested
; structures, stringifying the Nodes and the count, and then glue
; everything together into one string.

(Trigger (Paste (Name "list of structures")))

; -------------------------------------------------------------
; Use the TextFileNode from the sensory subsystem to write the above
; out to a file. This part of the demo requires the sensory subsystem
; to be installed.

(use-modules (opencog sensory))

(define outfile (TextFile "file:///tmp/count-pipeline.txt"))

(Trigger
	(SetValue outfile (Predicate "*-open-*") (Type 'StringValue)))

(Trigger
	(SetValue outfile (Predicate "*-write-*") (Paste (Name "list of structures"))))

(Trigger
	(SetValue outfile (Predicate "*-close-*") (Node "")))

; Take a look: cat /tmp/count-pipeline.txt
;
; The End! That's All, Folks!
; -------------------------------------------------------------
