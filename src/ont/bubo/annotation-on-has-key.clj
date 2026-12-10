(clojure.core/load-file "ontology.clj")

(cc/import org.semanticweb.owlapi.model.AddAxiom)

(declare-classes A)
(defoproperty r)
(defdproperty d)

(def factory (tawny.owl/owl-data-factory))

(.applyChange
 (tawny.owl/owl-ontology-manager)
 (AddAxiom.
  (tawny.owl/get-current-ontology)
  (.getOWLHasKeyAxiom
   factory A (cc/set [r d])
   (cc/set [(.getOWLAnnotation
             factory
             (.getRDFSComment factory)
             (.getOWLLiteral factory "a key"))]))))

(save-all)
