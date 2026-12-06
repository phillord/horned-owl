(clojure.core/load-file "ontology.clj")

;; Two annotated negative assertions about one individual, which are
;; written as two facts of one Manchester frame.

(cc/import org.semanticweb.owlapi.model.AddAxiom)

(defoproperty r)
(defdproperty d)
(defindividual I)
(defindividual J)
(defindividual K)

(def factory (tawny.owl/owl-data-factory))

(cc/defn ann [text]
  (cc/set
   [(.getOWLAnnotation
     factory
     (.getRDFSComment factory)
     (.getOWLLiteral factory text))]))

(cc/doseq
    [axiom
     [(.getOWLNegativeObjectPropertyAssertionAxiom
       factory r I J (ann "first object"))
      (.getOWLNegativeObjectPropertyAssertionAxiom
       factory r I K (ann "second object"))
      (.getOWLNegativeDataPropertyAssertionAxiom
       factory d I (.getOWLLiteral factory "first") (ann "first data"))
      (.getOWLNegativeDataPropertyAssertionAxiom
       factory d I (.getOWLLiteral factory "second") (ann "second data"))]]
  (.applyChange (tawny.owl/owl-ontology-manager)
                (AddAxiom. (tawny.owl/get-current-ontology) axiom)))

(save-all)
