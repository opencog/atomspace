
(use-modules (opencog))
;
; Test data for a stack-handling bug found by Samir

; Input data
(InheritanceLink
   (PredicateNode "grab@123_Manipulation")
   (WordSenseNode "#Manipulation")
)
(InheritanceLink
   (PredicateNode "grab@123_Manipulation_Agent")
   (SemeNode "#Manipulation:Agent")
)
(InheritanceLink
   (PredicateNode "grab@123_Manipulation_Depictive")
   (SemeNode "#Manipulation:Depictive")
)
(InheritanceLink
   (PredicateNode "grab@123_Manipulation_Entity")
   (SemeNode "#Manipulation:Entity")
)

(FeatureLink
   (PredicateNode "grab@123_Manipulation")
   (PredicateNode "grab@123_Manipulation_Agent")
)
(FeatureLink
   (PredicateNode "grab@123_Manipulation")
   (PredicateNode "grab@123_Manipulation_Depictive")
)
(FeatureLink
   (PredicateNode "grab@123_Manipulation")
   (PredicateNode "grab@123_Manipulation_Entity")
)


(EdgeLink
   (PredicateNode "grab@123_Manipulation_Agent")
   (ConceptNode "#you")
)
(EdgeLink
   (PredicateNode "grab@123_Manipulation_Depictive")
   (ConceptNode "#grab")
)
(EdgeLink
   (PredicateNode "grab@123_Manipulation_Entity")
   (WordInstanceNode "ball@456")
)


; The implication to be run
(define (impy)
  (CollectionOf
  (Query
   (VariableList
    (TypedVariable
      (Variable "$agent")
      (TypeChoice (Type "ConceptNode") (Type "WordInstanceNode")))
    (TypedVariable (Variable "$framePred") (Type "PredicateNode"))
    (TypedVariable (Variable "$frameAgent") (Type "PredicateNode"))
    (TypedVariable (Variable "$frameDepictive") (Type "PredicateNode"))
    (TypedVariable (Variable "$frameEntity") (Type "PredicateNode"))
    (TypedVariable (Variable "$targetEntity") (Type "WordInstanceNode"))
   )
   (And
    (Inheritance (Variable "$framePred") (WordSense "#Manipulation"))
    (Inheritance (Variable "$frameAgent") (Seme "#Manipulation:Agent"))
    (Inheritance (Variable "$frameDepictive") (Seme "#Manipulation:Depictive"))
    (Inheritance (Variable "$frameEntity") (Seme "#Manipulation:Entity"))

    (Feature (Variable "$framePred") (Variable "$frameEntity"))
    (Feature (Variable "$framePred") (Variable "$frameAgent"))
    (Feature (Variable "$framePred") (Variable "$frameDepictive"))

    (Edge (Variable "$frameAgent") (Variable "$agent"))
    (Edge (Variable "$frameDepictive") (Concept "#grab"))
    (Edge (Variable "$frameEntity") (Variable "$targetEntity"))
   )
   (Edge
    (Predicate "grab")
    (List (Variable "$targetEntity") (Variable "$frameDepictive")))
  )
  )
)

; Running the implication should return only one answer!
; (TriggerLink (impy))

