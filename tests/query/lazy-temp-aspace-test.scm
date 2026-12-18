#! /usr/bin/env guile
-s
!#
;
; lazy-temp-aspace-test.scm
;
; Regression guard for the lazy creation of the pattern matcher's
; temporary atomspace (TermMatchMixin::get_temp_aspace()).
;
; The pattern matcher evaluates on-demand (virtual / evaluatable) clauses
; inside eval_term(), running them in a temporary atomspace.  That
; atomspace is now created on first use rather than in the engine
; constructor, so the many queries that contain no evaluatable clauses
; never build one at all.  This test drives the path that does need it:
; a Meet whose nested Satisfaction is an evaluatable clause, evaluated on
; demand for each grounding.  If the lazy temp atomspace were missing or
; mis-parented, these evaluations would fail.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "lazy-temp-aspace")
(test-begin tname)

(Inheritance (Concept "mouse") (Concept "animal"))
(Inheritance (Concept "mouse") (Concept "mammal"))
(Inheritance (Concept "snail") (Concept "animal"))
(Inheritance (Concept "snail") (Concept "gastropod"))
(Inheritance (Concept "rock")  (Concept "mineral"))

; Find the animals that are also mammals.  The nested Satisfaction is an
; evaluatable clause: for each candidate animal the matcher evaluates on
; demand whether it inherits from "mammal", using the temp atomspace.
; Only "mouse" inherits from "mammal", so exactly one result is expected.
(define get-mammal
	(Meet
		(TypedVariable (Variable "x") (Type 'ConceptNode))
		(And
			(Present (Inheritance (Variable "x") (Concept "animal")))
			(Satisfaction
				(Variable "y")
				(And
					(Present (Inheritance (Variable "x") (Variable "y")))
					(Equal (Variable "y") (Concept "mammal")))))))

(test-assert "one mammal"
	(equal? 1 (length (cog-value->list (cog-execute! get-mammal)))))

; Running it again builds a fresh engine and a fresh, lazily created temp
; atomspace; the answer must be the same.
(test-assert "one mammal again"
	(equal? 1 (length (cog-value->list (cog-execute! get-mammal)))))

(test-end tname)
(opencog-test-end)