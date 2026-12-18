#! /usr/bin/env guile
-s
!#
;
; bool-library-test.scm -- Test assorted BoolValue logic ops.
;
; To run by hand, just say `guile -s bool-library-test.scm`.
;

(use-modules (srfi srfi-1))
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "bool-library-test")
(test-begin tname)

(define foo (Concept "foo"))
(define bar (Concept "bar"))
(define key (Predicate "some key"))
(define kee (Predicate "other key"))

(cog-set-value! foo key (BoolValue 0 1 0 1 0))
(cog-set-value! bar kee (BoolValue 1 1 0 1 1))

(define float-key (Predicate "float key"))
(define string-key (Predicate "string key"))

(cog-set-value! foo float-key (FloatValue 1 2 3 4 5))
(cog-set-value! foo string-key (StringValue "a" "b" "c" "d" "e"))

; -----------------------------------------------

(test-assert "or-link"
	(equal? (BoolValue 1 1 0 1 1)
		(cog-execute! (BoolOr (BoolValueOf foo key) (BoolValueOf bar kee)))))

(test-assert "and-link"
	(equal? (BoolValue 0 1 0 1 0)
		(cog-execute! (BoolAnd (BoolValueOf foo key) (BoolValueOf bar kee)))))

(test-assert "not-link"
	(equal? (BoolValue 1 0 1 0 1)
		(cog-execute! (BoolNot (BoolValueOf foo key)))))

(test-assert "or-not-link"
	(equal? (BoolValue 1 1 1 1 1)
		(cog-execute!
			(BoolOr
				(BoolValueOf foo key)
				(BoolNot (BoolValueOf foo key))))))

(test-assert "and-not-link"
	(equal? (BoolValue 0 0 0 0 0)
		(cog-execute!
			(BoolAnd
				(BoolValueOf foo key)
				(BoolNot (BoolValueOf foo key))))))

; --------

(test-assert "impulse-link"
	(equal? (FloatValue 1 0 1 0 1)
		(cog-execute! (Impulse (BoolNot (BoolValueOf foo key))))))

(test-assert "impulse and-not-link"
	(equal? (FloatValue 0 0 0 0 0)
		(cog-execute!
			(Impulse
				(BoolAnd
					(BoolValueOf foo key)
					(BoolNot (BoolValueOf foo key)))))))

(test-assert "impulse or-not-link"
	(equal? (FloatValue 1 1 1 1 1)
		(cog-execute!
			(Impulse
				(BoolOr
					(BoolValueOf foo key)
					(BoolNot (BoolValueOf foo key)))))))

; --------

(test-assert "float-decimate-key"
	(equal? (FloatValue 2 4)
		(cog-execute! (Decimate (ValueOf foo key) (ValueOf foo float-key)))))

(test-assert "float-decimate-key-not"
	(equal? (FloatValue 1 3 5)
		(cog-execute! (Decimate (BoolNot (BoolValueOf foo key)) (ValueOf foo float-key)))))

(test-assert "float-decimate-kee"
	(equal? (FloatValue 1 2 4 5)
		(cog-execute! (Decimate (ValueOf bar kee) (ValueOf foo float-key)))))

(test-assert "float-decimate-kee-not"
	(equal? (FloatValue 3)
		(cog-execute! (Decimate (BoolNot (BoolValueOf bar kee)) (ValueOf foo float-key)))))

; --------

(test-assert "string-decimate-key"
	(equal? (StringValue "b" "d")
		(cog-execute! (Decimate (ValueOf foo key) (ValueOf foo string-key)))))

(test-assert "string-decimate-key-not"
	(equal? (StringValue "a" "c" "e")
		(cog-execute! (Decimate (BoolNot (BoolValueOf foo key)) (ValueOf foo string-key)))))

(test-assert "string-decimate-kee"
	(equal? (StringValue "a" "b" "d" "e")
		(cog-execute! (Decimate (ValueOf bar kee) (ValueOf foo string-key)))))

(test-assert "string-decimate-kee-not"
	(equal? (StringValue "c")
		(cog-execute! (Decimate (BoolNot (BoolValueOf bar kee)) (ValueOf foo string-key)))))


; --------
; 1-bit BoolValue operands exercise the scalar cases of the packed
; AND/OR. Bit index 0 is stored at the TOP bit of word 0 (see
; bit_offset()), so these catch any read of the wrong end of the
; packed word: before the fix, a 1-bit true was read as false.

(define one-true (Predicate "one-true key"))
(define one-false (Predicate "one-false key"))
(cog-set-value! foo one-true (BoolValue #t))
(cog-set-value! foo one-false (BoolValue #f))

(test-assert "and-1bit-true-and-1bit-true"
	(equal? (BoolValue #t)
		(cog-execute! (BoolAnd (BoolValueOf foo one-true)
		                       (BoolValueOf foo one-true)))))

(test-assert "and-1bit-true-and-5bit"
	(equal? (BoolValue 0 1 0 1 0)
		(cog-execute! (BoolAnd (BoolValueOf foo one-true)
		                       (BoolValueOf foo key)))))

(test-assert "and-1bit-false-and-5bit"
	(equal? (BoolValue 0 0 0 0 0)
		(cog-execute! (BoolAnd (BoolValueOf foo one-false)
		                       (BoolValueOf foo key)))))

(test-assert "or-1bit-true-and-5bit"
	(equal? (BoolValue 1 1 1 1 1)
		(cog-execute! (BoolOr (BoolValueOf foo one-true)
		                      (BoolValueOf foo key)))))

(test-assert "or-1bit-false-and-5bit"
	(equal? (BoolValue 0 1 0 1 0)
		(cog-execute! (BoolOr (BoolValueOf foo one-false)
		                      (BoolValueOf foo key)))))

(test-assert "or-1bit-true-and-1bit-false"
	(equal? (BoolValue #t)
		(cog-execute! (BoolOr (BoolValueOf foo one-true)
		                      (BoolValueOf foo one-false)))))

(test-assert "not-1bit"
	(equal? (BoolValue #f)
		(cog-execute! (BoolNot (BoolValueOf foo one-true)))))


(test-end tname)

(opencog-test-end)
