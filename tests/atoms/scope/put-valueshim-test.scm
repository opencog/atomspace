#! /usr/bin/env guile
-s
!#
;
; Regression tests for the segfault reported in
; proposed-plans/put-value-shim-segfault.md: applying a schema with
; Put to a grounded non-atom argument crashed, because the
; ValueShimLink that the pattern matcher wraps the grounding in lost
; its Value during beta-reduction, leaving a null-valued shim that
; crashed later users.
;
; These tests are deliberately scheme-only: they exercise both shapes
; purely through Atomese (no C++-built class instances), verifying
; that no Atomese path produces nulls.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)

(define tname "put-valueshim-test")
(test-begin tname)

; The grounded non-atom argument, supplied to the Filters below; the
; pattern matcher wraps it in a ValueShimLink.
(cog-set-value! (Anchor "bisect") (Predicate "in")
  (LinkValue (StringValue "file:///tmp")))

; ---------------------------------------------------------------
; Path A: the schema body is wrapped in PureExec, so PutLink
; executes the reduced body. The LinkSignature must unwrap the
; shim to its real Value. Before the fix, the URL element of the
; result arrived null.
; ---------------------------------------------------------------
(Define
  (DefinedSchema "cd-shim-pure")
  (Lambda (Variable "$dir")
    (PureExec
      (SetValue (Concept "target") (Predicate "*-write-*")
        (LinkSignature (Type 'LinkValue) (Concept "cd")
          (Variable "$dir"))))))

(define filter-a
  (Filter
    (Rule
      (VariableList (TypedVariable (Variable "$d") (Type 'StringValue)))
      (Variable "$d")
      (Put (DefinedSchema "cd-shim-pure") (Variable "$d")))
    (ValueOf (Anchor "bisect") (Predicate "in"))))

(define result-a (cog-execute! filter-a))
(test-assert "path A: got a result" (not (eq? result-a #f)))

; do_execute wraps each term's rewrite result into an outer
; LinkValue; the term's result here is the LinkValue built by the
; LinkSignature inside the schema.
(define inner-a (cog-value-ref result-a 0))
(test-assert "path A: term result present" (not (eq? inner-a #f)))
(test-equal "path A: term result has two elements"
            2 (length (cog-value->list inner-a)))
(define url-a (cog-value-ref inner-a 1))
(test-assert "path A: URL element is not null" (not (eq? url-a #f)))
(test-equal "path A: URL element is the grounded string"
            "file:///tmp"
            (and (not (eq? url-a #f)) (cog-value-ref url-a 0)))

; ---------------------------------------------------------------
; Path B: the schema body is a bare SetValue, which PutLink returns
; unexecuted; FilterLink then adds it, and adding a tree containing
; a ValueShimLink throws by design. Before the fix, building that
; exception message dereferenced the lost Value and segfaulted.
; Now it must be a clean, catchable exception.
; (If Put/SetValue semantics ever change so that this shape works
; instead of throwing, update this test accordingly.)
; ---------------------------------------------------------------
(Define
  (DefinedSchema "cd-shim-nopure")
  (Lambda (Variable "$dir")
    (SetValue (Concept "target") (Predicate "*-write-*")
      (LinkSignature (Type 'LinkValue) (Concept "cd")
        (Variable "$dir")))))

(define filter-b
  (Filter
    (Rule
      (VariableList (TypedVariable (Variable "$d") (Type 'StringValue)))
      (Variable "$d")
      (Put (DefinedSchema "cd-shim-nopure") (Variable "$d")))
    (ValueOf (Anchor "bisect") (Predicate "in"))))

(define caught-b #f)
(catch #t
  (lambda () (cog-execute! filter-b))
  (lambda args (set! caught-b args)))
(test-assert "path B: clean catchable exception, not a crash"
             (not (eq? caught-b #f)))

(test-end tname)
(opencog-test-end)
