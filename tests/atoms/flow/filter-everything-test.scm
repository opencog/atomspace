#! /usr/bin/env guile
-s
!#
;
; filter-everything-test.scm -- Filter everything in the AtomSpace.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "filter-everything-test")
(test-begin tname)

; -----------
(define get-all-atoms
	(Meet
		(Variable "$atom") ; vardecl
		(Variable "$atom") ; match anything
	))

; ---------------------------------------
; XXX FIXME The RuleLink logic for extracting the body
; is currently broken. Should be fixed.
(define mis-id-body
	(Filter
		(Rule
			(Variable "$atom") ; rule body, mis-identified as vardecl
			(TypeOf (DontExec (Variable "$atom"))))
		get-all-atoms))

; ---------------------------------------
; This works fine, at this time.
(define vardecl-unconstrained
	(Filter
		(Rule
			(Variable "$atom") ; vardel, unconstained
			(Variable "$atom") ; rule body
			(TypeOf (DontExec (Variable "$atom"))))
		get-all-atoms))

;; The search result is a set of atoms; the order in which the
;; atoms come back is not significant.  CollectionOf re-wraps the
;; FilterLink's LinkValue, in bulk, into a SetLink (which is
;; unordered), and Equal then compares the two sets order-independently.
;; The search runs once, up front, and is bound to `uncon`; the
;; expected set is built only afterwards, so the unconstrained search
;; does not also sweep up TypeNodes created by the comparison itself.
;; A SetLink keeps repeated members, so the expected set lists the
;; types exactly as the search yields them -- including the
;; CollectionOfLink's own TypeNode.
(define uncon (Trigger (CollectionOf vardecl-unconstrained)))
(format #t "Unconstrained ~A~%" uncon)
(test-assert "unconstrained search"
	(equal? (Trigger (Equal uncon
			(Set (Type 'DontExec)
				(Type 'Filter)
				(Type 'Filter)
				(Type 'Meet)
				(Type 'Predicate)
				(Type 'Rule)
				(Type 'Rule)
				(Type 'TypeOf)
				(Type 'CollectionOf))))
		(BoolValue #t)))

; ---------------------------------------
; This works fine, at this time.
; The returns list is long.
(define vardecl-atoms
	(Filter
		(Rule
			(TypedVariable (Variable "$atom") (Type 'Atom)) ; atom only
			(Variable "$atom") ; rule body
			(TypeOf (DontExec (Variable "$atom"))))
		get-all-atoms))

(define vatoms (Trigger vardecl-atoms))
; (format #t "vardecl atoms: ~A\n" vatoms)

; ---------------------------------------
; Works
(define count-types
	(Filter
		(Rule
			(TypedVariable (Variable "$typ") (Type 'Type)) ; vardecl
			(Variable "$typ") ; body - accept everything
			(IncrementValue (Variable "$typ") (Predicate "cnt") (Number 0 0 1)))
		vardecl-atoms))

(define count-list (Trigger count-types))
(format #t "List length: ~A\n" (length (cog-value->list count-list)))

; The actual count will change if the above is changed, but this gets
; us into the general ballpark, for now. Sloppy, but whatever.
(test-assert "num counts"
	(equal? 31 (length (cog-value->list count-list))))

; ---------------------------------------
; Finally, fire the mis-identified filter; it throws, and we accept
; the exception.  (It would be best if it did NOT throw, and understood
; that the accept-everything body was indeed the body. But in the
; interest of expedience, we accept the exception.)
; This must run AFTER the search and count sections above: executing
; it leaves side effects in the AtomSpace -- TypeNodes created by the
; TypeOf clause evaluated during pattern matching, plus the IsKeyFlag
; marker -- and which side effects are left behind depends on the
; order in which the search iterates its results. Running it last
; keeps the sections above stable against that ordering.
(test-assert "Mis-identified body"
	(catch #t
		(lambda () (Trigger mis-id-body) #f)
		(lambda (key . args) #t)))

; -----------

(test-end tname)
(opencog-test-end)
