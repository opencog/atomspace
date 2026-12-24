#! /usr/bin/env guile
-s
!#
;
; math-library-test.scm -- Test assorted elementary numerical functions
;
; To run by hand, just say `guile -s math-library-test.scm`.
;

(use-modules (srfi srfi-1))
(use-modules (srfi srfi-64))
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "math-library-test")
(test-begin tname)

; -----------------------------------------------
; Test Log2Link

(test-assert "log2"
	(equal? (Number 0 1 2 3 4 5)
		(TriggerLink (Log2 (Number 1 2 4 8 16 32)))))

; -----------------------------------------------
; Test PowLink
(test-assert "eight"
	(equal? (Number 8) (TriggerLink (Pow (Number 2) (Number 3)))))

(test-assert "pow three"
	(equal? (Number 8 27 64 125)
		(TriggerLink (Pow (Number 2 3 4 5) (Number 3)))))

(test-assert "two pow"
	(equal? (NumberNode 2 4 8 16)
		(TriggerLink (Pow (Number 2) (Number 1 2 3 4)))))

(test-assert "x**x"
	(equal? (NumberNode 1 4 27 256)
		(TriggerLink (Pow (Number 1 2 3 4) (Number 1 2 3 4)))))

(for-each
	(lambda (n)
		(define rp (TriggerLink (Pow (Number 2)
			(RandomNumber (Number 2) (Number 3)))))

		(define rn (car (cog-value->list rp)))
		(test-assert "2**random"
			(and (<= 4.0 rn) (<= rn 8.0))))
	(iota 30))

; -----------------------------------------------
; Test SineLink

(define pi 3.141592653589793238462643383279502884)

#! =========
; Hmmm ... should differ by only a few ULPS but doesn't ...
(test-assert "sine n pi"
	(equal? (Number 1 1 1 1 1)
		(TriggerLink
			(Plus
				(Sine (Number 0 pi (* 2 pi) (* 3 pi) (* 4 pi)))
				(Number 1 1 1 1 1))
		)))

	(TriggerLink
		(Equal
			(Number 1 1 1 1 1)
			(Plus
				(Sine (Number 0 pi (* 2 pi) (* 3 pi) (* 4 pi)))
				(Number 1 1 1 1 1))))
======= !#

(define sero
	(TriggerLink (Sine (Number 0 pi (* 2 pi) (* 3 pi) (* 4 pi)))))

(for-each
	(lambda (x)
		(test-approximate "sine zero" 0.0 x 2e-14))
	(cog-value->list sero))

(define (npih n) (* n 0.5 pi))

(test-assert "sine n pi-half"
	(equal? (Number 1 -1 1 -1 1)
		(TriggerLink (Sine (Number
			(npih 1) (npih 3) (npih 5) (npih 7) (npih 9))))))

; -----------------------------------------------
; Test Heaviside and SineLink

(for-each
	(lambda (n)
		(define sn (TriggerLink (Heaviside (Sine (Number n)))))

		; Ugh. round down. Even or odd, then reverse.
		(define wv (Number (- 1 (modulo (floor (/ n pi)) 2))))
		(test-assert "square-wave" (equal? sn wv))
	)
	(iota 70))

; -----------------------------------------------
; Test CosineLink

(test-assert "cosine n pi"
	(equal? (Number 1 -1 1 -1 1)
		(TriggerLink  (Cosine (Number 0 pi (* 2 pi) (* 3 pi) (* 4 pi))))))

(define cero
	(TriggerLink (Cosine (Number
		(npih 1) (npih 3) (npih 5) (npih 7) (npih 9)))))

(for-each
	(lambda (x)
		(test-approximate "cosine zero" 0.0 x 2e-14))
	(cog-value->list cero))

; -----------------------------------------------
; Test TanLink

(define tero
	(TriggerLink (Tan (Number 0 pi (* 2 pi) (* 3 pi) (* 4 pi)))))

(for-each
	(lambda (x)
		(test-approximate "tan zero" 0.0 x 2e-14))
	(cog-value->list tero))

; -----------------------------------------------
; Test ExpLink

(define euler 2.718281828459045235360287471352)

; Meh
;(test-assert "exp pow"
;	(equal?
;		(TriggerLink (Exp (Number 1 2 3 4)))
;		(TriggerLink (Pow (Number euler) (Number 1 2 3 4)))))

(for-each
	(lambda (x y)
		(test-approximate "exp pow" x y 2e-14))
	(cog-value->list (TriggerLink (Exp (Number 1 2 3 4))))
	(cog-value->list (TriggerLink (Pow (Number euler) (Number 1 2 3 4)))))

; -----------------------------------------------
; Test FloorLink

(for-each
	(lambda (n)
		(define x (+ 0.05 (* n 0.1)))
		(define fl (TriggerLink (Floor (Number x))))
		(define ex (Number (floor x)))

		(test-assert "square-wave" (equal? fl ex))
	)
	(iota 70))

(test-end tname)

(opencog-test-end)
