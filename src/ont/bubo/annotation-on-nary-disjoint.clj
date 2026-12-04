(clojure.core/load-file "ontology.clj")

;; Axioms which are a blank node in RDF, so that their annotations sit
;; on that node rather than on an owl:Axiom.

(cc/import org.semanticweb.owlapi.model.AddAxiom)

(declare-classes A B C)
(defoproperty r)
(defoproperty s)
(defoproperty t)
(defdproperty d)
(defdproperty e)
(defdproperty f)
(defindividual I)
(defindividual J)
(defindividual K)

(def factory (tawny.owl/owl-data-factory))

(cc/defn ann [text & nested]
  (.getOWLAnnotation
   factory
   (.getRDFSComment factory)
   (.getOWLLiteral factory text)
   (cc/set nested)))

(def second-ann
  (.getOWLAnnotation
   factory
   (.getRDFSLabel factory)
   (.getOWLLiteral factory "A second annotation")))

(cc/doseq
    [axiom
     [(.getOWLDisjointClassesAxiom
       factory (cc/set [A B C])
       (cc/set [(ann "classes" (ann "nested on classes")) second-ann]))
      (.getOWLDisjointObjectPropertiesAxiom
       factory (cc/set [r s t]) (cc/set [(ann "object properties")]))
      (.getOWLDisjointDataPropertiesAxiom
       factory (cc/set [d e f]) (cc/set [(ann "data properties")]))
      (.getOWLDifferentIndividualsAxiom
       factory (cc/set [I J K]) (cc/set [(ann "individuals")]))]]
  (.applyChange (tawny.owl/owl-ontology-manager)
                (AddAxiom. (tawny.owl/get-current-ontology) axiom)))

(save-all)
