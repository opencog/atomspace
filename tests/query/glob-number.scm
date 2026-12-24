;
; glob-number.scm
;
; Test arithmetic links with globs
;
(use-modules (opencog))

; From issue #2528
(PlusLink (Number "1") (Number "2") (Number "3") (Number "4"))

(define glob-for-plus
	(QueryLink
		(PlusLink
			(Number "1") (Glob "$star") (Number "4"))
		(PlusLink
			(Number "1") (Glob "$star") (Number "4") (Number "5"))))

; (TriggerLink glob-for-plus) should return (SetLink (Number "15"))

; From issue #2564
(PlusLink (Number 3) (Number 10))

(define glob-for-ten
	(QueryLink
		(Plus (Glob "$op") (Number 10))
		(Times (Plus (Glob "$op") (Number 10)) (Number 30))))

; (TriggerLink glob-for-ten) should return (SetLink (Number "390"))
