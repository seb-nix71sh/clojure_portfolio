(ns clj-portfolio.record-macro
  (:require
   [clj-portfolio.fun-macro :refer [defun* defun fun]]
   [clj-portfolio.specs :as sp]
   [clojure.spec.alpha :as s]
   [clj-portfolio.fp :refer [p]]))

(defn ->entry-spec-def-form [record-nm entry-nm v]
  (list 'clojure.spec.alpha/def (keyword (name record-nm) (name entry-nm)) v))

(defun* ->record-spec-form [record-nm :s/symbol] [keys_ (s/coll-of :s/kw)]
  (list 'clojure.spec.alpha/def (keyword "s" (name record-nm)) (list 'clojure.spec.alpha/keys :req (mapv #(keyword (name record-nm) (name %)) keys_))))

(defun* ->record-ctor-form [record-nm :s/symbol] [keys_ (s/coll-of :s/kw)]
  (let [keys-w-record-nm (map (fn [k] (keyword (name record-nm) (name k))) keys_)
        speced-argvecs (map vector (map symbol keys_) keys-w-record-nm)
        arg-sys (vec (mapcat drop-last speced-argvecs))]
    (concat (list 'defun* (symbol (str "->" (name record-nm)))) speced-argvecs [(zipmap keys-w-record-nm arg-sys)])))

(defmacro record [nm map_]
  (let [entries-defs (map (fn [[k v]] (->entry-spec-def-form nm (symbol k) v)) map_)
        record-spec-form (->record-spec-form nm (keys map_))
        record-constructor-form (->record-ctor-form nm (keys map_))]
    (concat '(do) entries-defs [record-spec-form record-constructor-form
                                (list 'def (symbol (str nm "-info")) (str map_))])))

; (macroexpand (last (drop-last (macroexpand '(record myrecord
;                       {:path (s/coll-of int?)
;                        :val (s/spec map?)})))))
; (record myrecord
;         {:path (s/coll-of int?)
;          :val (s/spec map?)})
; (def arecord (->myrecord [1 2] {:a 5}))
; (s/valid? :s/myrecord arecord)

