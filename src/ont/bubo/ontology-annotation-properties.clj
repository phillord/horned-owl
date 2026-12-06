(clojure.core/load-file "ontology.clj")

;; Ontology annotations with declared and undeclared properties, which
;; OBO writes as header property_value clauses.

(cc/import org.semanticweb.owlapi.model.AddOntologyAnnotation)

(def factory (tawny.owl/owl-data-factory))

(cc/defn add [property value]
  (.applyChange
   (tawny.owl/owl-ontology-manager)
   (AddOntologyAnnotation.
    (tawny.owl/get-current-ontology)
    (.getOWLAnnotation factory property value))))

(cc/defn property [name]
  (.getOWLAnnotationProperty
   factory
   (tawny.owl/iri (cc/str "http://www.example.com/other/" name))))

(.applyChange
 (tawny.owl/owl-ontology-manager)
 (org.semanticweb.owlapi.model.AddAxiom.
  (tawny.owl/get-current-ontology)
  (.getOWLDeclarationAxiom factory (property "declared"))))

(add (property "text") (.getOWLLiteral factory "A \"quoted\" value"))
(add (property "declared") (.getOWLLiteral factory "A declared property"))

(save-all)
