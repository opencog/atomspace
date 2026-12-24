;
; split-string.scm -- Splitting strings into parts.
;
; The SplitLink can be used to break strings into parts. This demo
; shows a variety of different styles that can be used to acheive various
; effects.
;
(use-modules (opencog))

; Set up some boilerplate that all examples will use.
; First -- a source for the strings.
(Pipe
	(Name "string source")
	(ValueOf (Anchor "rock") (Predicate "blab")))

; Next -- a tool for placing different demo strings at the source.
(define (set-input VAL)
	(cog-set-value! (Anchor "rock") (Predicate "blab") VAL))

; -------------------------------------------------------------
; Split a scalar StringValue on whitespace.

(set-input (StringValue "this is a test"))

; Run the splitter. The result is a StringValue vector.
(Trigger (Split (Name "string source")))

; -------------------------------------------------------------
; Split a vector StringValue on whitespace.

(set-input (StringValue "some words" "and even more of them"))

; Splitting a vector will return a list of vectors.
(Trigger (Split (Name "string source")))

; -------------------------------------------------------------
; Splitting a Node.  The name of a Node is split, and the parts are
; returned as Nodes of the same type.

(define splatter
	(Split (Concept "  this  \t\t   is  a  test  and so  \r\n\t  is this  ")))

(define parts (Trigger splatter))
(format #t "Node split: ~A" parts)

; ----------------- That's all, Folks! The End! -----------------
