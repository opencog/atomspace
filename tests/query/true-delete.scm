#! /usr/bin/env guile
-s
!#
;
; true-delete.scm - Test the (True (Delete ...)) idiom inside query
; patterns.  It runs the second stage of examples/query/query.scm:
; a query matches results at an anchor, detaches them with a Delete,
; and re-attaches them to a new anchor.
;
; Adding a closed DeleteLink to an AtomSpace fails by design:
; DeleteLink::setAtomSpace() throws a DeleteException, which
; AtomSpace::add_atom() swallows, returning UNDEFINED. exec_or_eval()
; used to dereference that null handle and segfault.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "true-delete")
(test-begin tname)

; -------------
; The demo data: three bits of "knowledge".
(Edge
	(Predicate "foobar")
	(List (Concept "funny") (Concept "thing")))
(Edge
	(Predicate "foobar")
	(List (Concept "funny") (Concept "story")))
(Edge
	(Predicate "foobar")
	(List (Concept "funny") (Concept "joke")))

; -------------
; The first query: find the funny stuff, and attach the results to
; an anchor.
(define query
	(Query
		(TypedVariable (Variable "$x") (Type 'ConceptNode))
		(Edge
			(Predicate "foobar")
			(List (Concept "funny") (Variable "$x")))
		(ListLink
			(Anchor "*-query results-*")
			(Implication (Variable "$x") (Concept "laughable")))))

(Trigger query)

; Three grounded results at the anchor, plus the query's own pattern
; ListLink, which lives in the AtomSpace as part of the query.
(test-assert "three results attached to the anchor"
	(equal? 4 (length (cog-incoming-set (Anchor "*-query results-*")))))

; -------------
; The second stage: match at the anchor, detach the results with a
; Delete, and re-attach them to a new anchor. The (True (Delete ...))
; clause is evaluated here -- this is where exec_or_eval() used to
; segfault.
(define absurd
	(Query
		(TypedVariable (Variable "$x") (Type 'ConceptNode))
		(And
			; Search at the earlier anchor point.
			(Present (ListLink
				(Anchor "*-query results-*")
				(Implication (Variable "$x") (Concept "laughable"))))

			; Immediately detach from that anchor, by deleting the
			; ListLink that couples the two together.
			(True (Delete (ListLink
				(Anchor "*-query results-*")
				(Implication (Variable "$x") (Concept "laughable"))))))

		; After matching the above, create an attachment to the
		; second stage anchor point.
		(ListLink
			(Anchor "*-risible results-*")
			(Implication (Variable "$x") (Concept "ludicrous")))))

(Trigger absurd)

; The grounded results have been deleted from the old anchor: only the
; query's own pattern ListLink remains there.
(test-assert "old anchor vacated"
	(equal? 1 (length (cog-incoming-set (Anchor "*-query results-*")))))

; The results have been re-attached to the new anchor: three grounded
; results, plus the absurd query's own pattern ListLink.
(test-assert "new anchor populated"
	(equal? 4 (length (cog-incoming-set (Anchor "*-risible results-*")))))

(test-end tname)
(opencog-test-end)