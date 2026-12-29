#! /usr/bin/env guile
-s
!#
;
; str-equal-link-test.scm -- Test the StrEqualLink.
;
; StrEqualLink works like EqualLink, except that arguments that
; evaluate to a Node or to a StringValue are compared as strings,
; ignoring the atom type.  Node names are scalars, so a Node only
; matches another Node, or a StringValue holding a single string; two
; StringValues are compared as vectors of strings, and must have the
; same length.  Any other comparison is false.
;
(use-modules (opencog))
(use-modules (opencog test-runner))

(opencog-test-runner)

(define tname "str-equal-link-test")
(test-begin tname)

; ---------------------------------------------------------------
; Nodes are compared by name, ignoring the node type.
; ---------------------------------------------------------------
(test-assert "same name, different node types"
   (equal? (cog-execute! (StrEqual (Item "aa") (Concept "aa")))
           (BoolValue #t)))

(test-assert "identical nodes"
   (equal? (cog-execute! (StrEqual (Item "aa") (Item "aa")))
           (BoolValue #t)))

; Different names: evaluate to false.  A naked (StrEqual (Item "aa")
; (Concept "bb")) cannot be placed into the AtomSpace, because the
; insertion guard rejects always-false StrEqualLinks; run the
; comparison through an executable argument instead.
(test-assert "different names"
   (equal? (cog-execute! (StrEqual (Item "aa") (Quote (Concept "bb"))))
           (BoolValue #f)))

; The insertion guard must reject a StrEqualLink with different names.
(define caught #f)
(catch #t
   (lambda () (StrEqual (Item "aa") (Concept "bb")))
   (lambda args (set! caught args)))
(test-assert "insertion guard rejects different names"
   (not (eq? caught #f)))

; ---------------------------------------------------------------
; StringValues are compared as vectors of strings.
; ---------------------------------------------------------------
(cog-set-value! (Concept "carrier") (Predicate "k") (StringValue "aa"))
(cog-set-value! (Concept "carrier2") (Predicate "k") (StringValue "aa"))
(cog-set-value! (Concept "carrier-bb") (Predicate "k") (StringValue "bb"))
(cog-set-value! (Concept "carrier-multi") (Predicate "k")
   (StringValue "aa" "foo"))
(cog-set-value! (Concept "carrier-multi2") (Predicate "k")
   (StringValue "aa" "foo"))
(cog-set-value! (Concept "carrier-multi3") (Predicate "k")
   (StringValue "aa" "bar"))

; Node vs single-string StringValue with the same content.
(test-assert "node vs single-string StringValue"
   (equal? (cog-execute!
             (StrEqual (Item "aa")
                       (ValueOf (Concept "carrier") (Predicate "k"))))
           (BoolValue #t)))

; StringValue vs StringValue with the same content.
(test-assert "StringValue vs StringValue, same content"
   (equal? (cog-execute!
             (StrEqual (ValueOf (Concept "carrier") (Predicate "k"))
                       (ValueOf (Concept "carrier2") (Predicate "k"))))
           (BoolValue #t)))

; Different string content: false.
(test-assert "StringValue vs StringValue, different content"
   (equal? (cog-execute!
             (StrEqual (Item "aa")
                       (ValueOf (Concept "carrier-bb") (Predicate "k"))))
           (BoolValue #f)))

; A multi-string StringValue only matches a same-length StringValue.
; Against a Node, the lengths differ, so false.
(test-assert "multi-string StringValue vs node"
   (equal? (cog-execute!
             (StrEqual (Item "aa")
                       (ValueOf (Concept "carrier-multi") (Predicate "k"))))
           (BoolValue #f)))

; Identical multi-string StringValues: true.
(test-assert "identical multi-string StringValues"
   (equal? (cog-execute!
             (StrEqual (ValueOf (Concept "carrier-multi") (Predicate "k"))
                       (ValueOf (Concept "carrier-multi2") (Predicate "k"))))
           (BoolValue #t)))

; Same length, different content: false.
(test-assert "multi-string StringValues, different content"
   (equal? (cog-execute!
             (StrEqual (ValueOf (Concept "carrier-multi") (Predicate "k"))
                       (ValueOf (Concept "carrier-multi3") (Predicate "k"))))
           (BoolValue #f)))

; Different lengths: false.
(test-assert "multi-string StringValue vs single-string StringValue"
   (equal? (cog-execute!
             (StrEqual (ValueOf (Concept "carrier-multi") (Predicate "k"))
                       (ValueOf (Concept "carrier") (Predicate "k"))))
           (BoolValue #f)))

; ---------------------------------------------------------------
; Args that evaluate to Nodes are compared by name.
; ---------------------------------------------------------------
(test-assert "quoted node vs node"
   (equal? (cog-execute! (StrEqual (Item "aa") (Quote (Concept "aa"))))
           (BoolValue #t)))

; Arithmetic evaluates to NumberNodes, and Nodes are compared by name.
(test-assert "arithmetic results, equal"
   (equal? (cog-execute!
             (StrEqual (Plus (Number 2) (Number 2))
                       (Plus (Number 2) (Number 2))))
           (BoolValue #t)))

(test-assert "arithmetic results, differing"
   (equal? (cog-execute!
             (StrEqual (Plus (Number 2) (Number 2))
                       (Plus (Number 2) (Number 3))))
           (BoolValue #f)))

; ---------------------------------------------------------------
; N-way comparisons.
; ---------------------------------------------------------------
(test-assert "three-way, all equal"
   (equal? (cog-execute!
             (StrEqual (Item "aa") (Concept "aa") (Item "aa")))
           (BoolValue #t)))

(test-end tname)
(opencog-test-end)