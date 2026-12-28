;
; values.scm -- Attaching generic values on Atoms.
;
; The previous example, `floatvalues.scm`, showed how to assign
; sequences of floating-point numbers to Atoms. There is no need
; to limit oneself only to floats; there is a generic facility
; for attaching Values to Atoms.
;
; Why is this interesting? Why is this needed? Short answer: because
; its faster that way.
;
; In principle, you can put "anything" into the AtomSpace; it is quite
; generic. In practice, the AtomSpace forces certain assumptions that
; have strong impacts on runtime performance and on system RAM usage.
; In order to make Atoms pattern-matchable (searchable, queryable), the
; entire graph structure has to be kept. This uses a lot of RAM. To have
; database-like properties, the AtomSpace has to keep indexes of Atoms.
; This uses yet more RAM, and also makes Atom insertion and removal
; slow. If you do NOT need searchability, and you are concerned about
; performance, Values are for you!
;
; Values are held in a per-Atom key-value database.
; Given any Atom, and a Key, you can get the Value attached there.
; Given any Atom, Key and Value, you can quickly swap the new value for
; the old. Here's what you cannot do (see, however, footnote at bottom):
;
; 1) Use MeetLink or QueryLink to search for Values
; 2) Store them in the Atomspace for later retrieval. (But you do
;    store the Atom that serves as the anchor for the Value; the Value
;    will ride with it.)
;
; Values and Atoms do share a common type system: one can work with
; Value types in the same was as with Atom types. This includes using
; all of the various type constructors.
;
; Time for the examples:

(use-modules (opencog))

; Values can store vectors of floats ...
(define f (FloatValue 0.1 0.2 3.3 4.5678))

; ... or lists of strings:
(define s (StringValue "asdf" "gh" "jkl;"))

; ... or lists of other values or atoms.  Thus, they can be arranged
; in a hierarchical tree.
(define l (LinkValue
  (Concept "foobar") (StringValue "property") (FloatValue 42)))

; A list of values can be converted into an ordinary scheme list:
(cog-value->list f)
(cog-value->list s)
(cog-value->list l)

; Alternately, individual elements in the list can be accessed directly.
; This behaves just like   (list-ref (cog-value->list VAL) NUM)
; but is computationally faster.
(cog-value-ref f 2)
(cog-value-ref s 0)
(cog-value-ref l 1)

; Help for these functions can be viewed at the guile command line:
; these REPL commands work only at the prompt, not inside a script:
;    ,d cog-value->list
;    ,d cog-value-ref

; Values can be attached to atoms:
(define a (Concept "some atom"))
(define k1 (PredicateNode "first key"))
(cog-set-value! a k1 f)

; The attached value can be fetched.
(cog-value a k1)

; The value can be changed ...
(cog-set-value! a k1 l)

; Verify that the value changed.
(cog-value a k1)

; Multiple values can be attached using different keys.
(define k2 (PredicateNode "second key"))
(cog-set-value! a k2 s)
(cog-value a k2)

; Verify that the value for the first key is still there.
(cog-value a k1)

; List all of the keys on the atom.
(cog-keys a)

; That's all for this demo. Thanks for paying attention!
; ----------------------------------------------------------------
; * Footnote:
;
; Well, you can search for values, if you are clever. Here's how.
; You could, for example, say:
(cog-set-value! (Concept "Fido the Dog")
   (Predicate "weight_in_kg") (FloatValue 12.5))
;
; and then search for it:
(Trigger
   (Meet
      (TypedVariable (Variable "$dog_node") (Type 'ConceptNode))
      (And
         (Present (Variable "$dog_node"))
         (GreaterThan
            (FloatValueOf (Variable "$dog_node") (Predicate "weight_in_kg"))
            (Number 10)))))
;
; The above query has a problem: it will look at *every* ConceptNode in
; the AtomSpace, looking at each to see if it has the key "weight_in_kg"
; on it (and if the value is more than 10). Keys are NOT automatically
; indexed. This is done to save space (RAM) and time (CPU). To avoid
; looking at Atoms that do not have the appropriate key, you should
; build an index. like so:
(Member (Concept "Fido the Dog") (Concept "things that have weight"))
;
; Then constrain the search:
(Trigger
   (Meet
      (TypedVariable (Variable "$dog_node") (Type 'ConceptNode))
      (And
         (Member (Variable "$dog_node") (Concept "things that have weight"))
         (GreaterThan
            (FloatValueOf (Variable "$dog_node") (Predicate "weight_in_kg"))
            (Number "10")))))
;
; The above will only look at ConceptNodes that have a weight. One can go
; farther, and write:
(Member (Concept "Fido the Dog") (Concept "things that weigh more than 10 kg"))
;
; It is up to you to maintain these structures, if you want them and can
; use them. The AtomSpace does not keep these automatically, because it
; cannot guess what you want.
