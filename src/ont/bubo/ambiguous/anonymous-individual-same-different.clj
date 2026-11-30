(clojure.core/load-file "ontology.clj")

;; There is no nice syntax for anonymous individuals in tawny.
(cc/defn df [] (owl-data-factory))
(def x (.getOWLAnonymousIndividual (df) "x"))
(def y (.getOWLAnonymousIndividual (df) "y"))
(def z (.getOWLAnonymousIndividual (df) "z"))

(defindividual b)

(add-axiom o (.getOWLSameIndividualAxiom (df) #{x z}))
(add-axiom o (.getOWLDifferentIndividualsAxiom (df) #{y b}))
(add-axiom o (.getOWLDifferentIndividualsAxiom (df) #{x b z}))

(save-all)
