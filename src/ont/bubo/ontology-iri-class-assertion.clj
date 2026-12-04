(cc/load-file "ontology.clj")

(defclass Vocabulary)

;; The ontology IRI is also a named individual with types, one of them
;; owl:Thing.
(defindividual ontology-as-individual
  :iri "http://www.example.com/iri"
  :type Vocabulary (owl-class (iri "http://www.w3.org/2002/07/owl#Thing")))

(save-all)
