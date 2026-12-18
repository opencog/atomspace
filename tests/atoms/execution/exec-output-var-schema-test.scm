#! /usr/bin/env guile
-s
!#
;
; exec-output-var-schema-test.scm -- Executing an ExecutionOutputLink
; whose schema is a variable (or unquote) -- forms that check_schema()
; deliberately allows for pattern-matcher queries. Executing one
; before it is grounded must raise a clean error: returning the link
; itself would make execute() re-execute it without bound, since an
; ExecutionOutputLink is executable.
;

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "exec-output-var-schema-test")
(test-begin tname)

(define ungrounded
	(ExecutionOutput
		(Variable "$x")
		(List (Concept "a"))))

(define caught #f)
(catch #t
	(lambda () (cog-execute! ungrounded))
	(lambda args (set! caught #t)))

(test-assert "ungrounded var-schema execution raises an error"
	caught)

(define unquoted
	(ExecutionOutput
		(Unquote (Concept "a"))
		(List (Concept "b"))))

(set! caught #f)
(catch #t
	(lambda () (cog-execute! unquoted))
	(lambda args (set! caught #t)))

(test-assert "unquote-schema execution raises an error"
	caught)

(test-end tname)
