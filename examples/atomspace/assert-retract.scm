;
; assert-retract.scm -- Asserting and retracting facts.
;
; A knowledgebase is rarely static. one needs to be able to assert
; new facts, and retract old ones.  Of course, one can always do this
; directly: just write some Atoms at the guile prompt, or just delete
; them (using the `cog-delete` function). But what if you do not yet
; know what these facts are? What if they are the result of logical
; reasoning?
;
; Rather than writing a procedural program that performs reasoning,
; and then just performs the insertion/deletion "manually" (by calling
; some function "procedurally"), one can also maintain the knowledgebase
; with knowledge-snippets themselves. That is, the tools for maintaining
; the data can be a part of the data itself.
;
; The MeetLink and PutLink provide the tools needed to work with facts
; being deduced on the fly. They allow facts to be asserted and retracted,
; even though their specific present form is not yet known.
;
; The `TriggerLink` Atom is the primary driver for affecting state
; change. Every time it is specified, the state of the AtomSpace will
; (usually) change. The `TriggerLink` forces a single time-step of
; an Atomese knowledgebase into it's next form.  In this sense, the
; knowledgebase is a dynamical system. It is not just a static
; collection of facts. It is also a collection of rules that determine
; how the state changes over time.
;
; The idea of asserting and retracting facts is taken from ProLog, where
; the collection of facts, as a whole, behaves like a database (this is
; sometimes called the "DataLog" subset of ProLog). There must be a way
; of adding records, or removing them from the database.  So, likewise,
; in the AtomSpace: the AtomSpace is a database, a knowledgebase.
;
; In this example, PutLink is used to assert new knowledge. The
; DeleteLink is used to remove it. The DeleteLink is quite special:
; it is one of a collection of Link types that MUST have a VariableNode
; in it.  That is, DeleteLinks can NEVER be "ground terms", as, by
; definition, grounding it causes it to vanish.

(use-modules (opencog))

; A utility function to print all Edges in the AtomSpace.
; Very handy to see what is in the AtomSpace. Don't worry about the
; scheme code used to implement this: it's just a black box, and is
; not really a part of this example. Just know that it prints all
; Edges.
(define (show-eval-links)
	(cog-map-type (lambda (h) (display h) #f) 'Edge))

; Verify that the AtomSpace contains no Edges:
(show-eval-links)

; Define a beta-reduction, using the PutLink. The Edge won't
; be added until this is reduced. When it is reduced, the ListLink will
; be substituted for the variable $x, creating the fully-assembled
; Edge.
;
(define to-be-added
	(Put
		(Edge
		    (Predicate "some property") (Variable "$x"))
		(ListLink
			(Concept "thing A")
			(Concept "B-dom-ness"))))

; The AtomSpace now contains one ungrounded Edge.
; (Its called "ungrounded" because it has a free variable in it).
(show-eval-links)

; Now, actually create the Edge.
(Trigger to-be-added)

; Take a look again:
(show-eval-links)

; Whatever the PutLink does, the MeetLink can un-do.  The MeetLink
; below has a satisfying set that corresponds to the PutLink above.
; (This means that Meet and Put are "adjoint functors".)

(define get-property
	(Meet (Edge (Predicate "some property") (Variable "$x"))))

; After triggering the run, a UnisetValue will be returned, holding
; all of the Atoms that the MeetLink finds.
(Trigger get-property)

; The PutLink below causes the PutLink above to be un-done.
; It explicitly specifies the same parts as were specified before,
; but when these parts are assembled into a whole, they materialize
; inside of a DeleteLink, which causes them to disappear. That is,
; it is impossible to insert a fully-grounded DeleteLink into the
; AtomSpace. A DeleteLink must ALWAYS have at least one variable in
; it, otherwise, it cannot exist. Attempting such an insertion will
; cause the body of the DeleteLink to be removed.
;
; (This shows that PutLink and DeleteLink are also adjoint functors.)
;
(define remove-thing-ab
	(Put
		(Delete
			(Edge (Predicate "some property") (Variable "$x")))
		(ListLink (Concept "thing A") (Concept "B-dom-ness"))))

; Force its removal.
(Trigger remove-thing-ab)

; Look for it; it should be absent.
(Trigger get-property)
; Double-check it's absence.
(show-eval-links)

; Add it back in:
(Trigger to-be-added)
(Trigger get-property)

; ... and so on. We can now continue to remove it and add it
; back in repeatedly.
(Trigger remove-thing-ab)
(Trigger get-property)
(Trigger to-be-added)
(Trigger get-property)


; It is also useful to generically remove any atom matching
; a pattern description. This can be done by combining the
; PutLink with a MeetLink performing a query. The below uses
; the MeetLink to find groundings for the variable $x, and then
; passes those groundings to the PutLink/DeleteLink combination,
; which removes them.
;
(define remove-some-property
	(PutLink
		(DeleteLink
			(Edge
				(PredicateNode "some property")
				(VariableNode "$x")))
		(MeetLink
			(Edge
				(PredicateNode "some property")
				(VariableNode "$x")))))

; Now, remove the Edge
(Trigger remove-some-property)
(Trigger get-property)

; We can now add and remove over and over:
(Trigger to-be-added)
(Trigger get-property)

(Trigger remove-some-property)
(Trigger get-property)

; And do it again, for good luck:
(Trigger to-be-added)
(Trigger get-property)
(Trigger remove-some-property)
(Trigger get-property)


; ------------------------------------------------
; The simplest way to combine Delete/Get/Put to maintain state is to
; use the StateLink.  StateLinks do not even have to be executed;
; simply using them changes the state. See the `state.scm` example
; for details.
;
; StateLinks can be thought of as a combined Delete+Put. Whenever the
; state is set, the old state is deleted, first. Computationally, this
; is an atomic operation: it is protected by a mutex lock (so you can
; safely use it in multi-threaded Atomese programs).
;
; The StateLink can be thought of as a key-value pair.  For any given
; key, there is a corresponding value. It is kind of UniqueLink: the
; StateLink can only ever correspond to one value at a time, never two.
; Compare to Edge: you can create as many of those as you
; want; but there can ever be only one state. States are necessarily
; single-valued. (They are fermions to Edge's bosons.)
;
(StateLink
	(PredicateNode "some property")
	(ListLink
		(ConceptNode "thing A")
		(ConceptNode "alternative B")))

(define get-state
	(MeetLink
		(StateLink
			(PredicateNode "some property")
			(VariableNode "$x"))))

(Trigger get-state)

(StateLink
	(PredicateNode "some property")
	(ListLink
		(ConceptNode "thing A")
		(ConceptNode "The V alternative")))

(Trigger get-state)

(StateLink
	(PredicateNode "some property")
	(ListLink
		(ConceptNode "thing A")
		(ConceptNode "first alternative again")))

(Trigger get-state)

; ------------------------------------------------
; The beta-reduction done by PutLink can be emulated with a combination
; of FilterLink and RuleLink, as shown below. This Filter+Rule combo
; will usually be more useful in stream processing, in that it can be
; used to rewrite (beta-reduce) streams of elements, instead of doing
; them oone-at-a-time the way PutLink does.
;
; To make this precise: given
;      (Put (FoobarLink (Variable "$X")) (Atom A))
; the result of triggering the Put is
;      (FoobarLink (Atom A))
; This same result can be acheived with
;      (Filter
;          (Rule
;              (Variable "$X")  ;; The variable declaration for the rule.
;              (Variable "$X")  ;; Rule accepts anything as input.
;              (FoobarLink (Variable "$X"))) ;; Rewrite performed by rule.
;          (Atom A)) ;; The input to the rule. Attaches to the variable.
;
; The notable differences between these two forms are:
; * The PutLink tracks down all free variables in it's body. It will
;   find all free variables; there is no particular control as to which
;   ones will get used during beta reduction: they all will.
; * The RuleLink requires an explicit Variable declaration; only the
;   variables in the declaration become bound.
; * The PutLink will plug anything into the Variable slot.
;   No typechecking is done.
; * The Variable(s) declared in a RuleLink can be typed. The type
;   declaration acts as a guard: if the Atom to be inserted does not
;   match, the rewrite never fires.
; * If there are multiple free variables, the PutLink will note them in
;   sequential order, and then plug into them in that order. The items
;   being plugged in must appear in the same order.
; * The RuleLink expects arguments to match the order given in the
;   variable declaration; these can appear anywhere (or nowhere) in the
;   rule body.
;
; To conclude: the FilterLink+RuleLink is more flexible and powerful
; than the PutLink. But it is also more verbose and harder to use.
;
; --- That's all, Folks! Thanks for Listening! ---
; ------------------------------------------------
