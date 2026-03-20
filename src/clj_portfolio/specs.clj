(ns clj-portfolio.specs
  (:require 
    [clojure.spec.alpha :as s]
    [clj-portfolio.fp :refer [all? mmap p]]
    ))

(s/def :s/any any?)

(s/def :s/str string?)
(s/def :s/atom (partial instance? clojure.lang.Atom))
(s/def :s/atm (partial instance? clojure.lang.Atom))
(s/def :s/kw keyword?)
(s/def :s/keyword keyword?)
(s/def :s/bool boolean?)
(s/def :s/symbol symbol?)
(s/def :s/sy symbol?)

(s/def :s/notfn #(not (fn? %)))
(s/def :s/fn fn?)

(s/def :s/map map?)
(s/def :s/vec vector?)
(s/def :s/vector vector?)
(s/def :s/not-coll #(not (coll? %)))
(s/def :s/notcoll #(not (coll? %)))
(s/def :s/coll coll?)
(s/def :s/seq seq?)

(s/def :s/int int?)
(s/def :s/num number?)
(s/def :s/even (s/and int? even?))

(defn on-map-vals [spec]
  (s/and :s/map (s/spec (fn [map_] (every? (p s/valid? spec) (vals map_))))))

(defn on-all-map [spec]
  (s/and :s/map (s/spec (fn [map_] (every? (p s/valid? spec) (apply concat map_))))))


