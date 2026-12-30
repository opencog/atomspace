#! /usr/bin/env guile
-s
!#
;
; rewrite-delete.scm - Test that a Query rewrite that is a List
; containing a DeleteLink does not crash the pattern matcher.
;
; A Query rewrite that is a List is not executable, so RewriteMixin
; adds the grounded List to the AtomSpace rather than executing it.
; The recursive add then encounters the grounded DeleteLink among
; the children: DeleteLink::setAtomSpace() deletes its target and
; throws a DeleteException, which AtomSpace::add_atom() absorbs,
; returning an undefined Handle for. RewriteMixin::propose_grounding()
; used to pass that null handle on to insert_result(), which
; dereferenced it and segfaulted.
;
; Same bug class as true-delete.scm (which covers the exec_or_eval()
; path); the real-world trigger was the "chain mover" query in
; examples/query/markov-chain.scm.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "rewrite-delete")
(test-begin tname)

; -------------
; The rewrite is a List containing a single grounded DeleteLink.
(define source (Concept "rewrite-delete source"))
(define victim (List source (Concept "victim")))

(define deleter-query
	(Query
		(Variable "$item")
		(List source (Variable "$item"))
		(List
			(Delete (List source (Variable "$item"))))))

; This used to segfault inside RewriteMixin::insert_result().
(Trigger deleter-query)

; The process survived the trigger. The DeleteLink fired as a side
; effect of the failed rewrite insertion, so its target is gone ...
(test-assert "delete side effect happened"
	(not (cog-atom? victim)))

; ... but the rewrite List itself could not be added to the
; AtomSpace, so no result was recorded for the grounding.
(test-end tname)
(opencog-test-end)
