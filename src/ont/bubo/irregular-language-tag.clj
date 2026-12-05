(clojure.core/load-file "ontology.clj")

;; The irregular tags of BCP 47, which do not fit its general pattern. One
;; class per tag, as OBO allows a term only one name.
(defclass A :annotation (label "colour" "en-GB-oed"))
(defclass B :annotation (label "b" "sgn-BE-FR"))
(defclass C :annotation (label "c" "sgn-BE-NL"))
(defclass D :annotation (label "d" "sgn-CH-DE"))

(save-all)
