(defontology o
  :iri "http://www.example.com/iri"
  :noname true)

(#'tawny.owl/add-ontology-annotation
 o
 (.getOWLAnnotation
  (tawny.owl/owl-data-factory)
  (tawny.owl/annotation-property (iri "http://www.example.com/iri/propformat-version"))
  (.getOWLLiteral (tawny.owl/owl-data-factory) "1.2")
  #{(.getOWLAnnotation
     (tawny.owl/owl-data-factory)
     (tawny.owl/annotation-property (iri "http://www.example.com/iri/note"))
     (.getOWLLiteral (tawny.owl/owl-data-factory) "Annotation on the annotation"))}))

;; Make the ontology anonymous: the OWL API then writes two blank
;; owl:Ontology nodes.
(.applyChange
 (.getOWLOntologyManager o)
 (org.semanticweb.owlapi.model.SetOntologyID.
  o (org.semanticweb.owlapi.model.OWLOntologyID.)))

(cc/load-file "save.clj")

;; tawny builds the o: prefix from the ontology IRI, giving <#> here.
(cc/with-redefs [tawny.owl/ontology-iri-with-terminator
                 (cc/fn [_] "http://www.example.com/iri#")]
  (save-all))
