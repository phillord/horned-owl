(clojure.core/load-file "ontology.clj")

;; An annotation which follows an annotated annotation, on the same axiom.

(cc/import org.semanticweb.owlapi.model.AddAxiom)

(declare-classes A B C)

(def factory (tawny.owl/owl-data-factory))

(.applyChange
 (tawny.owl/owl-ontology-manager)
 (AddAxiom.
  (tawny.owl/get-current-ontology)
  (.getOWLSubClassOfAxiom
   factory A (.getOWLObjectUnionOf factory (cc/set [B C]))
   (cc/set
    [(.getOWLAnnotation
      factory
      (.getRDFSComment factory)
      (.getOWLLiteral factory "An annotated annotation")
      (cc/set [(.getOWLAnnotation
                factory
                (.getRDFSComment factory)
                (.getOWLLiteral factory "Annotation on the annotation"))]))
     (.getOWLAnnotation
      factory
      (.getRDFSLabel factory)
      (.getOWLLiteral factory "A second annotation"))]))))

(save-all)
