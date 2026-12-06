(clojure.core/load-file "ontology.clj")

;; Annotated axioms which are a single OBO clause, so that their
;; annotations are written as qualifiers.

(cc/import org.semanticweb.owlapi.model.AddAxiom)

(declare-classes A B)
(defoproperty r)
(defoproperty s)

(def factory (tawny.owl/owl-data-factory))

(cc/defn ann [text]
  (cc/set
   [(.getOWLAnnotation
     factory
     (.getRDFSComment factory)
     (.getOWLLiteral factory text "en"))]))

(cc/doseq
    [axiom
     [(.getOWLDisjointClassesAxiom
       factory (cc/set [A B]) (ann "a \"quoted\" comment"))
      (.getOWLSubObjectPropertyOfAxiom factory r s (ann "sub property"))
      (.getOWLObjectPropertyDomainAxiom factory r A (ann "domain"))
      (.getOWLObjectPropertyRangeAxiom factory r B (ann "range"))]]
  (.applyChange (tawny.owl/owl-ontology-manager)
                (AddAxiom. (tawny.owl/get-current-ontology) axiom)))

(save-all)
