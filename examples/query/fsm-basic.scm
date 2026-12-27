;
; fsm-basic.scm -- Very Simple Finite State Machine (FSM) Demo.
;
; This defines a very simple four-state finite state machine: an initial
; state, and state transition rules to cycle through three states: green,
; yellow, red. The cycling is done by using a QueryLink to find an
; appropriate state transition, and then a PutLink to effect the state
; transition.
;
; This demo is written in a minimalist fashion; the `fsm-full.scm` demo
; shows a fully generalized FSM.
;
(use-modules (opencog))

;; Set of possible states of the state machine.
;; The definition of this set is not strictly needed;
;; it is not actually used for anything below.
;; It is here entirely for documentation.
(Set
	(Concept "initial state")
	(Concept "green")
	(Concept "yellow")
	(Concept "red")
)

;; The initial state of the FSM
(State (Anchor "Current State") (Concept "initial state"))

;; The set of allowed state transitions.  Its a triangular cycle,
;; of green going to yellow going to red going back to green.
;; The initial state transitions into green (and is never visited again).
(List (Concept "initial state") (Concept "green"))
(List (Concept "green")         (Concept "yellow"))
(List (Concept "yellow")        (Concept "red"))
(List (Concept "red")           (Concept "green"))


;;; Take one step of a finite state machine.
;;; The QueryLink is used to fin the appropriate state transition rule,
;;; and then return the next state.
;;;
;;; To define two or more machines that run at the same time, each
;;; should use a different AnchorNode, so that the states of the
;;; various machines would not get confused with one-another.
;;; It would also probably be a good idea to include the machine name
;;; (i.e. the AnchorNode) as part of the transition rules, so that
;;; the transition rules for one machine would not get used accidentally
;;; for another machine.
(Pipe
	(Name "next-state-query")
	(Query
		;; We will need to find the current and the next state
		(VariableList
			(Variable "$curr-state")
			(Variable "$next-state"))
		(And
			;; If we are in the current state ...
			(Equal
				(Variable "$curr-state")
				(StateOf (Anchor "Current State")))
			;; ... and there is a transition to another state...
			(List
				(Variable "$curr-state")
				(Variable "$next-state")))

		;; ... then return the next state.
		(Variable "$next-state"))
)

; Take a look at the current state:
(Trigger (StateOf (Anchor "Current State")))

; Take a look at what it will transtion to:
(Trigger (Name "next-state-query"))

; Define the function that performs the state transition.
(Pipe
	(Name "take-one-step")
	(Put
		(State (Anchor "Current State") (Variable "$next-state"))
		(Name "next-state-query")))

;; Take one step of the FSM, and take a look at what we got.
(Trigger (Name "take-one-step"))
(Trigger (StateOf (Anchor "Current State")))
;
;;; Take more steps;
;;; Try it!  See what happens!
;(Trigger take-one-step)
;(Trigger take-one-step)
;(Trigger take-one-step)
