(clojure.core/load-file "ontology.clj")

;; There is no nice syntax for anonymous individuals in tawny.
(cc/defn df [] (owl-data-factory))
(def x (.getOWLAnonymousIndividual (df) "x"))
(def y (.getOWLAnonymousIndividual (df) "y"))
(def z (.getOWLAnonymousIndividual (df) "z"))

(defclass A)
(defclass B)
(defoproperty p)
(defdproperty d)
(defindividual b)

(add-axiom o (.getOWLClassAssertionAxiom (df) A x))
(add-axiom o (.getOWLClassAssertionAxiom (df) B y))
(add-axiom o (.getOWLObjectPropertyAssertionAxiom (df) p x b))
(add-axiom o (.getOWLObjectPropertyAssertionAxiom (df) p b y))
(add-axiom o (.getOWLObjectPropertyAssertionAxiom (df) p x y))
(add-axiom o (.getOWLDataPropertyAssertionAxiom (df) d x (.getOWLLiteral (df) "1")))
(add-axiom o (.getOWLNegativeObjectPropertyAssertionAxiom (df) p y b))
(add-axiom o (.getOWLNegativeObjectPropertyAssertionAxiom (df) p b z))
(add-axiom o (.getOWLNegativeDataPropertyAssertionAxiom (df) d y (.getOWLLiteral (df) "2")))

(save-all)
