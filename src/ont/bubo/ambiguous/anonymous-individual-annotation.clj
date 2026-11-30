(clojure.core/load-file "ontology.clj")

;; There is no nice syntax for anonymous individuals in tawny.
(cc/defn df [] (owl-data-factory))
(def x (.getOWLAnonymousIndividual (df) "x"))
(def y (.getOWLAnonymousIndividual (df) "y"))
(def z (.getOWLAnonymousIndividual (df) "z"))

(defindividual b)

(add-axiom o (.getOWLAnnotationAssertionAxiom
              (df) (.getRDFSLabel (df)) x (.getOWLLiteral (df) "x")))
(add-axiom o (.getOWLAnnotationAssertionAxiom
              (df) (.getRDFSComment (df)) x (.getOWLLiteral (df) "second")))
(add-axiom o (.getOWLAnnotationAssertionAxiom
              (df) (.getRDFSSeeAlso (df)) (.getIRI b) x))

(save-all)
