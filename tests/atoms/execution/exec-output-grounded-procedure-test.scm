#! /usr/bin/env guile
-s
!#
;
; exec-output-grounded-procedure-test.scm -- Executing an
; ExecutionOutputLink whose schema is a bare GROUNDED_PROCEDURE_NODE.
; That type is an abstract base with no concrete implementation, so
; the schema atom is a plain Node and cannot be executed. execute_once()
; must raise a clean error instead of dereferencing the null pointer,
; which used to segfault. Found via examples/query/query.scm, whose
; third stage used (GroundedProcedure "scm:...") as the schema.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "exec-output-grounded-procedure-test")
(test-begin tname)

(define bare-procedure
	(ExecutionOutput
		(GroundedProcedure "scm:report-stuff")
		(List (Concept "a"))))

(define caught #f)
(catch #t
	(lambda () (TriggerLink bare-procedure))
	(lambda args (set! caught #t)))

(test-assert "bare grounded-procedure schema execution raises an error"
	caught)

(test-end tname)
(opencog-test-end)