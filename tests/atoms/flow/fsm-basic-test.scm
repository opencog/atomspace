#! /usr/bin/env guile
-s
!#
;
; fsm-basic-test.scm -- Verify the FSM stepping of the fsm-basic demo.
; A Pipe-named next-state Query is driven by a Put whose argument is
; that Name: the Put resolves the name, runs the Query, and stores the
; result, so the state advances exactly one transition per step.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "fsm-basic-test")
(test-begin tname)

; A four-state cycle: initial -> green -> yellow -> red -> green.
(State (Anchor "Current State") (Concept "initial state"))
(List (Concept "initial state") (Concept "green"))
(List (Concept "green")         (Concept "yellow"))
(List (Concept "yellow")        (Concept "red"))
(List (Concept "red")           (Concept "green"))

; Bind a name to the Query that finds the next state.
(Pipe (Name "next-state-query")
	(Query (VariableList (Variable "$curr-state") (Variable "$next-state"))
		(And (Equal (Variable "$curr-state")
		         (StateOf (Anchor "Current State")))
		     (List (Variable "$curr-state") (Variable "$next-state")))
		(Variable "$next-state")))

; The step function: a Put whose argument is the Name.
(Pipe (Name "take-one-step")
	(Put (State (Anchor "Current State") (Variable "$next-state"))
	     (Name "next-state-query")))

(define (current-state) (Trigger (StateOf (Anchor "Current State"))))

(test-assert "initial" (equal? (current-state) (Concept "initial state")))
(Trigger (Name "take-one-step"))
(test-assert "step-to-green" (equal? (current-state) (Concept "green")))
(Trigger (Name "take-one-step"))
(test-assert "step-to-yellow" (equal? (current-state) (Concept "yellow")))
(Trigger (Name "take-one-step"))
(test-assert "step-to-red" (equal? (current-state) (Concept "red")))
(Trigger (Name "take-one-step"))
(test-assert "cycle-back-to-green" (equal? (current-state) (Concept "green")))

(test-end tname)