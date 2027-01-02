#! /usr/bin/env guile
-s
!#
;
; parallel-exit-test.scm -- ParallelLink worker threads vs process exit.
;
; ParallelLink spawns fire-and-forget worker threads; execute() returns
; immediately.  The process must not tear down its static state and
; guile while a worker is still running.  examples/query/query.scm used
; to segfault when run as a batch script: the exit raced with the
; workers, which crashed in EvaluatorPool::get_evaluator (or were
; silently killed before doing any work).  ParallelLink now joins its
; workers at exit.
;
; This test triggers a ParallelLink whose worker evaluates a grounded
; scheme predicate, and then exits immediately, while the worker is
; still running.  A clean exit is the assertion; the worker sleeps for
; one second, so it is definitely still running at exit time.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(define (par-exit-pred x)
	#t)

(opencog-test-runner)
(define tname "parallel-exit")
(test-begin tname)

(Concept "foo")

(define par
	(Parallel
		(SequentialAnd
			(Evaluation
				(GroundedPredicateNode "scm:par-exit-pred")
				(Concept "foo"))
			(True (Sleep (Number 1))))))

(Trigger par)
(test-assert "triggered" #t)
(test-end tname)
(opencog-test-end)
; Exit now -- the worker is still asleep.  The exit joiner must wait for
; it, and the process must exit cleanly.
