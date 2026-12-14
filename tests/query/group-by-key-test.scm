#! /usr/bin/env guile
-s
!#
;
; group-by-key-test.scm -- Unit test for GroupByValue
;
; GroupByValue groups items into buckets by a unary key function:
; items whose keys are equal (via Value equality) share a bucket.
; This is the SQL GROUP BY analog, and the O(n) sibling of
; EquivalenceValue, which compares items pairwise.
;
; Run this manually by saying "./group-by-key-test.scm"

(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)
(define tname "group-by-key-test")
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
; into the GroupByValue. The GroupByValue receives a LinkValue wrapping
; (Variable "$X") (Variable "$Y") because this is how MeetLinks work.
; The GroupByValue extracts the second elt in the list using ElementOf;
; the extracted Value is the grouping key, and items with equal keys
; share a bucket.
;
(define meet-edges
	(Meet
		(VariableList (Variable "$X") (Variable "$Y"))
		(Present
			(Edge (Predicate "property")
				(List (Variable "$X") (Variable "$Y"))))))

; The Lambda is a unary key function: it extracts the $Y component
; (index 1) of the result LinkValues.
(define group-by-category
	(GroupByValue
		(Lambda
			(VariableList (Variable "$A"))
			(ElementOf (Number 1) (Variable "$A")))))

(cog-set-value! meet-edges meet-edges group-by-category)

(define meet-results (cog-execute! meet-edges))

(test-assert "meet key group size"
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
; A Query pattern with a rewrite rule. The result of the query is
; an Edge atom. The GroupByValue Lambda is a unary key function that
; extracts $Y (now the first element) of the rewritten Edge using
; Filter; edges with the same $Y share a bucket.
;
(define query-edges
	(Query
		(VariableList (Variable "$X") (Variable "$Y"))
		(Present
			(Edge (Predicate "property")
				(List (Variable "$X") (Variable "$Y"))))
		(Edge (Predicate "go together")
			(List (Variable "$Y") (Variable "$X")))))

(define group-edges
	(GroupByValue
		(Lambda
			(VariableList (Variable "$A"))
			(Filter
				(Lambda (Variable "$y")
					(Edge (Predicate "go together")
						(List (Variable "$y") (Type 'Item))))
				(Variable "$A")))))

(cog-set-value! query-edges query-edges group-edges)

(define query-results (cog-execute! query-edges))

(test-assert "query key group size"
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
