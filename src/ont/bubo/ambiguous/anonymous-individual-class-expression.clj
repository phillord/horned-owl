(clojure.core/load-file "ontology.clj")

;; There is no nice syntax for anonymous individuals in tawny.
(cc/defn df [] (owl-data-factory))
(def x (.getOWLAnonymousIndividual (df) "x"))
(def y (.getOWLAnonymousIndividual (df) "y"))
(def z (.getOWLAnonymousIndividual (df) "z"))

(defclass H)
(defclass O)
(defoproperty p)
(defindividual b)

(add-axiom o (.getOWLEquivalentClassesAxiom
              (df) #{H (.getOWLObjectHasValue (df) p x)}))
(add-axiom o (.getOWLEquivalentClassesAxiom
              (df) #{O (.getOWLObjectOneOf (df) #{x b})}))

(save-all)
