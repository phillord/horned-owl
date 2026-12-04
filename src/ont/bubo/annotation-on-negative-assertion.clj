(clojure.core/load-file "ontology.clj")

;; Axioms which are a blank node in RDF, so that their annotations sit
;; on that node rather than on an owl:Axiom.

(cc/import org.semanticweb.owlapi.model.AddAxiom)

(defoproperty r)
(defdproperty d)
(defindividual I)
(defindividual J)

(def factory (tawny.owl/owl-data-factory))

(cc/defn ann [text & nested]
  (.getOWLAnnotation
   factory
   (.getRDFSComment factory)
   (.getOWLLiteral factory text)
   (cc/set nested)))

(cc/doseq
    [axiom
     [(.getOWLNegativeObjectPropertyAssertionAxiom
       factory r I J (cc/set [(ann "negative object" (ann "nested on negative"))]))
      (.getOWLNegativeDataPropertyAssertionAxiom
       factory d J (.getOWLLiteral factory "A literal")
       (cc/set [(ann "negative data")]))]]
  (.applyChange (tawny.owl/owl-ontology-manager)
                (AddAxiom. (tawny.owl/get-current-ontology) axiom)))

(save-all)
