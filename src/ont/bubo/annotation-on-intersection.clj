(clojure.core/load-file "ontology.clj")

;; Annotations on equivalence axioms with an intersection or a union.

(declare-classes B C)
(defoproperty r)

(defclass A :equivalent
  (annotate
   [(and B (owl-some r C))]
   (comment "On an intersection")))

(defclass E :equivalent
  (annotate
   [(or B C)]
   (comment "On a union")))

(save-all)
