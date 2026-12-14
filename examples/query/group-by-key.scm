;
; group-by-key.scm -- Demo of GroupByValue
;
; This example demonstrates the use of the GroupByValue to group together
; search results into buckets, keyed by a unary key function. It is the
; Atomese analog of the SQL `GROUP BY` statement, and it is the O(n)
; sibling of the EquivalenceValue demo in group-by.scm.
;
; Where the EquivalenceValue compares items pairwise (an O(m) scan over
; the buckets for each item, with a relation evaluation each time), the
; GroupByValue evaluates a unary key function once per item, and places
; the item into the bucket for that key. Items whose keys are equal share
; a bucket; the number of key evaluations is O(n), independent of the
; number of buckets.
;
; The GroupByValue is a thread-safe container that categorizes elements
; into buckets ("groups") according to the given key function. As
; elements are inserted into the container, the key function runs, and
; each element is placed into its bucket. The full collection of buckets
; becomes available when the container is closed. Alternately, the
; buckets can be streamed out, using remove(); but, of course, such a
; bucket may be half-full if the consumer removes buckets faster than
; the producer generates elements.
;

(use-modules (opencog))

; Create a collection of trees to search over. The structure is the
; same as in group-by.scm:
;
; * All of these trees are connected to one-another, as they all
;   have the Atom `(Predicate "property")` in common with one-another.
;
; * There are two groupings of three that are evident: the colors and
;   the shapes. Ignoring the common `(Predicate "property")`, these
;   groupings are obviously disjoint: none of the colors are shapes,
;   and vice-versa.
;
; The goal of the search query will be to define a search pattern
; that can find the colors and the shapes, and group these results
; together by category.

(Edge (Predicate "property") (List (Item "green") (Item "colors")))
(Edge (Predicate "property") (List (Item "brown") (Item "colors")))
(Edge (Predicate "property") (List (Item "black") (Item "colors")))

(Edge (Predicate "property") (List (Item "round") (Item "shapes")))
(Edge (Predicate "property") (List (Item "square") (Item "shapes")))
(Edge (Predicate "property") (List (Item "trident") (Item "shapes")))

(Edge (Predicate "property") (List (Item "vague") (Item "cloudy")))

; -------------------------------------------------------------
; A basic Meet pattern. Each match generates a LinkValue holding the
; groundings for the two Variables; this is how MeetLinks work. When a
; MeetLink is executed, each ListValue of groundings is placed into a
; container, where search results are accumulated. By default, this
; container is a UnisetValue. Most of this demo is about replacing
; the default container with the GroupByValue container.

; The MeetLink
(define meet-edges
	(Meet
		(VariableList (Variable "$X") (Variable "$Y"))
		(Present
			(Edge (Predicate "property")
				(List (Variable "$X") (Variable "$Y"))))))

; The GroupByValue container. This container must be provided with a
; unary key function that can be used to compute the grouping key.
; This must be an evaluatable Atomese function that returns a Value
; when evaluated on a single element.
;
; For this demo, a LambdaLink is used that extracts the second element
; of the grounding (the $Y, i.e. the category) using ElementOfLink.
; The extracted Value is the key; groundings with the same category
; end up in the same bucket. Note that this is exactly the extraction
; that group-by.scm performs -- but here it is done once per item,
; instead of once per pair.
;
(define group-by-category
	(GroupByValue
		(Lambda
			(VariableList (Variable "$A"))
			(ElementOf (Number 1) (Variable "$A")))))

; Specify that the GroupByValue will be used to accumulate query results.
(cog-set-value! meet-edges meet-edges group-by-category)

; Execute the Meet; get grouped results.
(define meet-results (cog-execute! meet-edges))

; Print a report.
(format #t "There are ~A groups.\n" (length (cog-value->list meet-results)))
(format #t "The grouped results are:\n~A\n" (cog-value->list meet-results))

; Expected output shows 3 groups:
; - colors group: (green colors), (brown colors), (black colors)
; - shapes group: (round shapes), (square shapes), (trident shapes)
; - cloudy group: (vague cloudy)

; ------------ That's All, Folks! The End. ------------------
