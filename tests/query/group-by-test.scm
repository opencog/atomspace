#! /usr/bin/env guile
-s
!#
;
; group-by-test.scm -- Unit test for the GroupLink
; Except GroupLink is now obsolete, and is replaced by EquivalenceValue,
; which is used to perform post-query filtering. This complicates
; the tests considerably, and changes their nature into being more
; of a test of EquivalenceValue, than of the query itself. The changes
; aka issues:
; *) The Variables in the EquivalenceValue Lambda have no relationship
;    to the Variables in the pattern.
; *) The grouping can be specified by *any* lambda, and not equality.
;    The EquivalenceValue is far more general.
;
; Run this manually by saying "./group-by-test.scm"

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "group-by-test")
(test-begin tname)

; Base data to search over

(Edge (Predicate "property") (List (Item "green") (Item "colors")))
(Edge (Predicate "property") (List (Item "brown") (Item "colors")))
(Edge (Predicate "property") (List (Item "black") (Item "colors")))

(Edge (Predicate "property") (List (Item "round") (Item "shapes")))
(Edge (Predicate "property") (List (Item "square") (Item "shapes")))
(Edge (Predicate "property") (List (Item "trident") (Item "shapes")))

(Edge (Predicate "property") (List (Item "vague") (Item "cloudy")))

; -------------------------------------------------------------
; A basic Meet pattern. As results are matched, they are stuffed
; into the EquivalenceValue. The EquivalenceValue receives a ListValue wrapping
; (Variable "$X") (Variable "$Y") because this is how MeetLinks work.
; The EquivalenceValue extracts the second elt in the list using ElementOf,
; and then performs an equality check on that.
;
(define meet-edges
	(Meet
		(VariableList (Variable "$X") (Variable "$Y"))
		(Present
			(Edge (Predicate "property")
				(List (Variable "$X") (Variable "$Y"))))))

; The Lambda compares the $Y component (index 1) of result LinkValues
(define group-pairs
	(EquivalenceValue
		(Lambda
			(VariableList (Variable "$A") (Variable "$B"))
			(Equal
				(ElementOf (Number 1) (Variable "$A"))
				(ElementOf (Number 1) (Variable "$B"))))))

(cog-set-value! meet-edges meet-edges group-pairs)

(define meet-results (cog-execute! meet-edges))
; (format #t "The meet results are ~A\n" meet-results)
; (format #t "There results are ~A\n" (cog-value->list meet-results))
; (format #t "There are ~A results\n" (length (cog-value->list meet-results)))

(test-assert "meet group size"
	(equal? 3 (length (cog-value->list meet-results))))

(define colors
	(UnisetValue
		(LinkValue (Item "green") (Item "colors"))
		(LinkValue (Item "brown") (Item "colors"))
		(LinkValue (Item "black") (Item "colors"))))

(define shapes
	(UnisetValue
		(LinkValue (Item "round") (Item "shapes"))
		(LinkValue (Item "square") (Item "shapes"))
		(LinkValue (Item "trident") (Item "shapes"))))

(define clouds
	(UnisetValue
		(LinkValue (Item "vague") (Item "cloudy"))))

(define meet-buckets (cog-value->list meet-results))
(define meet-has-colors (member colors meet-buckets))
(define meet-has-shapes (member shapes meet-buckets))
(define meet-has-clouds (member clouds meet-buckets))
(test-assert "meet has colors" meet-has-colors)
(test-assert "meet has shapes" meet-has-shapes)
(test-assert "meet has clouds" meet-has-clouds)

; -------------------------------------------------------------
; Same as above, but uses a Filter to extract the second element.
; i.e. the pattern is entirely unchanged, we just rework the EquivalenceValue.

(define destructure-filter
	(EquivalenceValue
		(Lambda
			(VariableList (Variable "$A") (Variable "$B"))
			(Equal
				(Filter
					(Lambda (Variable "$x")
						(LinkSignature (Type 'LinkValue) (Type 'Item) (Variable "$x")))
					(Set (Variable "$A")))
				(Filter
					(Lambda (Variable "$x")
						(LinkSignature (Type 'LinkValue) (Type 'Item) (Variable "$x")))
					(Set (Variable "$B")))))))

(cog-set-value! meet-edges meet-edges destructure-filter)

(define meet-destr (cog-execute! meet-edges))

(test-assert "meet destructure group size"
	(equal? 3 (length (cog-value->list meet-destr))))

(define destr-buckets (cog-value->list meet-destr))
(define destr-has-colors (member colors destr-buckets))
(define destr-has-shapes (member shapes destr-buckets))
(define destr-has-clouds (member clouds destr-buckets))
(test-assert "destr has colors" destr-has-colors)
(test-assert "destr has shapes" destr-has-shapes)
(test-assert "destr has clouds" destr-has-clouds)

; -------------------------------------------------------------
; A Query pattern with a rewrite rule. The result of the query is
; an Edge atom. The EquivalenceValue Lambda extracts the first element
; of the List inside the Edge (which is $Y) using Filter.
;
(define query-edges
	(Query
		(VariableList (Variable "$X") (Variable "$Y"))
		(Present
			(Edge (Predicate "property")
				(List (Variable "$X") (Variable "$Y"))))
		(Edge (Predicate "go together")
			(List (Variable "$Y") (Variable "$X")))))

; Extract $Y from (Edge (Predicate "go together") (List $Y $X))
(define group-edges
	(EquivalenceValue
		(Lambda
			(VariableList (Variable "$A") (Variable "$B"))
			(Equal
				(Filter
					(Lambda (Variable "$y")
						(Edge (Predicate "go together")
							(List (Variable "$y") (Type 'Item))))
					(Variable "$A"))
				(Filter
					(Lambda (Variable "$y")
						(Edge (Predicate "go together")
							(List (Variable "$y") (Type 'Item))))
					(Variable "$B"))))))

(cog-set-value! query-edges query-edges group-edges)

(define query-results (cog-execute! query-edges))
; (format #t "The query results are ~A\n" query-results)

(test-assert "query group size"
	(equal? 3 (length (cog-value->list query-results))))

(define color-edges
	(UnisetValue
		(Edge (Predicate "go together") (List (Item "colors") (Item "green")))
		(Edge (Predicate "go together") (List (Item "colors") (Item "brown")))
		(Edge (Predicate "go together") (List (Item "colors") (Item "black")))))

(define shape-edges
	(UnisetValue
		(Edge (Predicate "go together") (List (Item "shapes") (Item "round")))
		(Edge (Predicate "go together") (List (Item "shapes") (Item "square")))
		(Edge (Predicate "go together") (List (Item "shapes") (Item "trident")))))

(define cloud-edges
	(UnisetValue
		(Edge (Predicate "go together") (List (Item "cloudy") (Item "vague")))))

(define query-buckets (cog-value->list query-results))
(define query-has-colors (member color-edges query-buckets))
(define query-has-shapes (member shape-edges query-buckets))
(define query-has-clouds (member cloud-edges query-buckets))
(test-assert "query has color-edges" query-has-colors)
(test-assert "query has shape-edges" query-has-shapes)
(test-assert "query has cloud-edges" query-has-clouds)

; -------------------------------------------------------------

(test-end tname)
(opencog-test-end)
