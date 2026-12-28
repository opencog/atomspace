;
; fsm-mealy.scm -- Mealy Finite State Machine (FSM) Demo.
;
; Based on fsm-full.scm, this alters the general FSM definition to
; include a dependency on the external state.
;
; To run this demo, load this file:
; (add-to-load-path ".")
; (load-from-path "fsm-mealy.scm")
;
; Then, scroll to the bottom, and try some of the commented-out examples.

(use-modules (opencog))

(define my-trans (Concept "My FSM's Transition Rule"))
(define my-state (Anchor  "My FSM's Current State"))

(define halt-state (Concept "halt state"))
(define red-state (Concept "red state"))
(define green-state (Concept "green state"))
(define blue-state (Concept "blue state"))
(define cyan-state (Concept "cyan state"))
(define magenta-state (Concept "magenta state"))
(define yellow-state (Concept "yellow state"))

; External state will control the behavior of the FSM.
(define extern-anchor (Predicate "External State"))

; External, environmental commands.
(define go-forward (Concept "forward"))
(define go-reverse (Concept "reverse"))
(define halt (Concept "halt"))

;; The initial state of the FSM
(State my-state halt-state)

;; The current environment
(State extern-anchor halt)

;; The set of allowed state transitions.  The transitions depend on
;; both the current state, and the external state; thus, this is
;; effectively a Mealy machine.
;;
;; Three cycles are implemented: a unit-length no-op cycle, a "forward"
;; cycle going through red-green-blue, and a "reverse" cycle going
;; through cyan-magenta-yellow.
;;
;; Each rule is labelled with the "my-trans", so that rules for
;;

; All states transition to halt upon halt.
(ShapeLink (Connector halt-state halt)  (List my-trans halt-state))
(ShapeLink (Connector red-state halt)   (List my-trans halt-state))
(ShapeLink (Connector green-state halt) (List my-trans halt-state))
(ShapeLink (Connector blue-state halt)  (List my-trans halt-state))
(ShapeLink (Connector cyan-state halt)  (List my-trans halt-state))
(ShapeLink (Connector magenta-state halt) (List my-trans halt-state))
(ShapeLink (Connector yellow-state halt) (List my-trans halt-state))

; The forward cycle
(ShapeLink (Connector halt-state go-forward)  (List my-trans red-state))
(ShapeLink (Connector red-state go-forward)   (List my-trans green-state))
(ShapeLink (Connector green-state go-forward) (List my-trans blue-state))
(ShapeLink (Connector blue-state go-forward)  (List my-trans red-state))

; A reversed state halts before moving forward
(ShapeLink (Connector cyan-state go-forward)    (List my-trans halt-state))
(ShapeLink (Connector magenta-state go-forward) (List my-trans halt-state))
(ShapeLink (Connector yellow-state go-forward)  (List my-trans halt-state))

; The reverse cycle
(ShapeLink (Connector halt-state go-reverse) (List my-trans cyan-state))
(ShapeLink (Connector cyan-state go-reverse) (List my-trans magenta-state))
(ShapeLink (Connector magenta-state go-reverse) (List my-trans yellow-state))
(ShapeLink (Connector yellow-state go-reverse) (List my-trans cyan-state))

; Stop before reversing.
(ShapeLink (Connector red-state go-reverse) (List my-trans halt-state))
(ShapeLink (Connector green-state go-reverse) (List my-trans halt-state))
(ShapeLink (Connector blue-state go-reverse) (List my-trans halt-state))

;;; A Universal Deterministic Finite State Machine Constructor.
;;;
;;; This will create a deterministic FSM; that is, a rule that will
;;; transition any arbitrary deterministic FSM from state to state,
;;; given only its name, and the name given to the transition rules.
;;;
;;; Create a QueryLink that takes an FSM with the name `fsm-name`,
;;; whose state is stored in `fsm-state`, and whose external state is
;;; stored in `extern-state`.  Each invocation returns the next state.
;;;
(define (create-fsm fsm-name fsm-state extern-state)
	(QueryLink
		;; We will need to find the current and the next state
		(VariableList
			(Variable "$extern-state")
			(Variable "$curr-state")
			(Variable "$next-state")
		)
		(And
			;; If we are in the current state ...
			(Equal
				(Variable "$curr-state")
				(StateOf fsm-state))
			;; ... and the external environment is in the given state
			(Equal
				(Variable "$extern-state")
				(StateOf extern-state))
			;; ... and there is a transition to another state...
			(ShapeLink
				(Connector
					(Variable "$curr-state")
					(Variable "$extern-state")
				)
				(List
					fsm-name
					(Variable "$next-state")
				)
			)
		)
		;; ... then return the next state.
		(Variable "$next-state")
	)
)

;;; Create "my-fsm"
(define my-fsm (create-fsm my-trans my-state extern-anchor))

;;; Take one step of the FSM: run the query, and store the next state.
(Pipe
	(Name "take-one-step")
	(Put
		(State my-state (Variable "$next-state"))
		my-fsm))

;;; A utility to take a step, and display the new state
(define (take-step)
	(Trigger (Name "take-one-step"))
	(show-fsm-state))

;;; A utility to show the current FSM state
(define (show-fsm-state) (Trigger (StateOf my-state)))

;;; As above, but show the environment
(define (show-environment-state) (Trigger (StateOf extern-anchor)))

; Set the direction
(define (move-dir dir) (State extern-anchor dir))

; Set the direction
(define (move-forward) (move-dir go-forward))
(define (move-reverse) (move-dir go-reverse))
(define (move-halt) (move-dir halt))

;;; Take one step.
;(take-step)

; View the current state:
(show-fsm-state)

;;; Take three steps.
;;; Try it!
; (take-step)
; (take-step)
; (take-step)
; (move-forward)
; (take-step)
; (take-step)
; (take-step)
; (move-reverse)
; (take-step)
; (take-step)
; (take-step)
; (move-halt)
