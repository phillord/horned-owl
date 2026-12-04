(clojure.core/load-file "ontology.clj")
(clojure.core/load-file "swrl_rule_support.clj")

(defclass A)

(with-df
  #(clojure.core/let [
                      var (.getSWRLVariable
                            %
                            (iri-for-name o "x"))
                      ]
    (swrl-rule-set
     #{}
     #{(.getSWRLClassAtom % A var)})))

(save-all)
