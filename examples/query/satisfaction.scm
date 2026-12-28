;
; satisfaction.scm -- Determining satisfiability of a query.
;
; SatisfactionLink usage example.
;
; Using the SatisfactionLink is fairly straightforward.
;

(use-modules (opencog))

; Define a very simple satisfaction link.
(define satlink
	(Satisfaction
		(Edge
			(Predicate "foobar")
			(List
				(Concept "funny")
				(Variable "$x")))))

; Create something that will satisfy the above.
(Edge
	(Predicate "foobar")
	(List
		(Concept "funny")
		(Concept "thing")))

; Actually run it - this should return `#t`
; because the SatisfactionLink is satisfiable.
(Trigger satlink)

; The SatisfactionLink halts at the first grounding it finds,
; and returns #t; if nothing is found, it returns #f. In order
; to find out what the actual groundings were, use MeetLink.
(define get-grnds
	(Meet
		(VariableList
			(Variable "$p")
			(Variable "$x"))
		(Edge
			(Variable "$p")
			(List
				(Concept "funny")
				(Variable "$x")))))

; Run it.
(Trigger get-grnds)

; ---------------- The End! That's All, Folks! ---------------
