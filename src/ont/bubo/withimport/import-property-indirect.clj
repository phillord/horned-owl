(clojure.core/load-file "ontology.clj")

(cc/load-file "withimport/middle-property.clj")
(owl-import middle/middle)

(defindividual J)
(defindividual I :fact (is other/other-o J))

(save-all)
