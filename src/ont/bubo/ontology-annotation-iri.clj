(clojure.core/load-file "ontology.clj")

;; An ontology annotation with an IRI value, which the OWL API writes in
;; OBO as a quoted string with no datatype.

(cc/import org.semanticweb.owlapi.model.AddOntologyAnnotation)

(def factory (tawny.owl/owl-data-factory))

(.applyChange
 (tawny.owl/owl-ontology-manager)
 (AddOntologyAnnotation.
  (tawny.owl/get-current-ontology)
  (.getOWLAnnotation
   factory
   (.getOWLAnnotationProperty
    factory (tawny.owl/iri "http://www.example.com/other/seeAlso"))
   (tawny.owl/iri "http://www.example.com/target"))))

(save-all)
