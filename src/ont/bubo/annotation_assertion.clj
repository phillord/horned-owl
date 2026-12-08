(clojure.core/load-file "ontology.clj")

;; Manchester can only annotate a declared entity.
(add-axiom o
 (.getOWLDeclarationAxiom
  (owl-data-factory)
  (.getOWLNamedIndividual
   (owl-data-factory)
   (iri "http://www.example.com/i"))))

(add-axiom o
 (.getOWLAnnotationAssertionAxiom
  (owl-data-factory)
  (iri "http://www.example.com/i")
  (comment "non-anonymous individual")))

(save-all)
