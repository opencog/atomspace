#! /usr/bin/env guile
-s
!#
;
; state-of-test.scm -- Verify that StateOfLink works.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "state-of-test")
(test-begin tname)

; The room state, managed by StateLinks.
(define room-state (Anchor "Room State"))
(define room-empty (Concept "room empty"))
(define room-nonempty (Concept "room nonempty"))
(State room-state room-empty)

; StateOf returns the current state.
(test-assert "state-empty"
	(equal? (Trigger (StateOf room-state)) room-empty))

; Adding a new StateLink replaces the old one, per uniqueness.
(State room-state room-nonempty)
(test-assert "state-nonempty"
	(equal? (Trigger (StateOf room-state)) room-nonempty))

; A StateLink with variables (a search template) is ignored;
; the closed state is still returned.
(State room-state (Variable "$x"))
(test-assert "state-ignores-template"
	(equal? (Trigger (StateOf room-state)) room-nonempty))

(test-end tname)