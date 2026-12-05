(ns middle
  (:use [tawny.owl]))

(clojure.core/load-file "withimport/other-property.clj")

(defontology middle
  :iri "http://www.example.com/middle-property"
  :noname true)

(owl-import other/other)

(clojure.core/alias 'cc 'clojure.core)
(cc/load-file "save.clj")
(save-all)
