#! /usr/bin/env guile
-s
!#
;
; float-vector-test.scm -- Verify that FilterLink can pattern-match
; streams of multi-component FloatValues directly, and that a rewrite
; rule can do arithmetic on the matched components using Atoms only.
;
; The rule matches a three-component FloatValue (x, y, z) and rewrites
; it into a two-component FloatValue holding
;
;    ( (x > 3.14) ? ((sin y) + z) : (y / z) )   and   (y + z)
;
; The arithmetic is assembled out of CondLink, GreaterThanLink,
; SineLink, PlusLink and DivideLink; no Scheme expressions are used.
; As with the string-vector case, no TransposeColumn staging is needed:
; the float vector is matched directly.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "float-vector-test")
(test-begin tname)

; Place a stream of float vectors at a well-known location.  The first
; two vectors match the rule below; the two-component vector and the
; scalar float are discarded.
(cog-set-value!
	(Node "floatvec place") (Predicate "floatvec key")
	(LinkValue
		(FloatValue 4.0 2.0 3.0)
		(FloatValue 1.0 2.0 4.0)
		(FloatValue 1.0 2.0)
		(FloatValue 9.0)))

; The rewrite rule.  The incoming three-vector is matched by the
; LinkSignature, and the rewrite is assembled out of Atoms:
;    (x > 3.14) ? (sin(y) + z) : (y / z)    and    y + z
; The result is packaged back into a two-component FloatValue.
(Define
	(DefinedProcedure "float rewrite rule")
	(Rule
		(VariableList
			(Variable "$x") (Variable "$y") (Variable "$z"))
		(LinkSignature (Type 'LinkValue)
			(Variable "$x") (Variable "$y") (Variable "$z"))
		(LinkSignature (Type 'FloatValue)
			(CondLink
				(GreaterThan (Variable "$x") (Number 3.14))
				(Plus (Sine (Variable "$y")) (Variable "$z"))
				(Divide (Variable "$y") (Variable "$z")))
			(Plus (Variable "$y") (Variable "$z")))))

(define float-filter
	(Filter
		(DefinedProcedure "float rewrite rule")
		(ValueOf (Node "floatvec place") (Predicate "floatvec key"))))

(define outs (cog-value->list (TriggerLink float-filter)))

; Two outputs, in stream order; the arity-two vector and the scalar
; are discarded.
(test-assert "out-count" (= 2 (length outs)))

; First vector (4.0, 2.0, 3.0): x = 4.0 > 3.14, so the first component
; is sin(2.0) + 3.0, and the second is 2.0 + 3.0 = 5.0.
; (sin 2.0 = 0.9092974268256817)
(test-approximate "true-branch"
	(+ 3.0 0.9092974268256817) (cog-value-ref (car outs) 0) 1e-12)
(test-assert "true-branch-sum"
	(= 5.0 (cog-value-ref (car outs) 1)))

; Second vector (1.0, 2.0, 4.0): x = 1.0 <= 3.14, so the first
; component is 2.0 / 4.0 = 0.5, and the second is 2.0 + 4.0 = 6.0.
(test-assert "false-branch"
	(= 0.5 (cog-value-ref (cadr outs) 0)))
(test-assert "false-branch-sum"
	(= 6.0 (cog-value-ref (cadr outs) 1)))

(test-end tname)
(opencog-test-end)
