(ns clj-portfolio.fun-macro
  (:require
   [clj-portfolio.fp :refer [map-nilable $' p id]]
   [clojure.spec.alpha :as s]
   ))

(def activate-fun-macro (atom true))

(def custom-apply-spec
  (fn [spec sy x]
    (if (s/valid? spec x)
      nil
      {:spec (s/describe spec) :arg-sy sy :arg-val x})))

(defn adequate-spec-form? [spec-form]
  (some? (or (and (keyword? spec-form) (s/get-spec spec-form))
             (s/spec? spec-form))))

(defn ->arg-validation-map-form [macro-argvec]
  (let [keys-as-str (map str (drop-last macro-argvec))
        args-map (zipmap (map (fn [x] (list 'symbol x)) keys-as-str) (drop-last macro-argvec))]
    {:args args-map :spec (last macro-argvec)}))

(defn validate-adequate-arg-validation-map [fun-nm {:keys [args spec]}]
  (let [spec-app (vec (map-nilable (fn [[k v]] (custom-apply-spec spec k v)) args))]
    (when ($' not empty? spec-app)
      (throw (Exception. (str "fun macro @ " fun-nm ": arg spec failure;\n" spec-app))))))

(def validate-arg-validation-map
  (fn [fun-nm {:keys [spec] :as all}]
    (cond
      (adequate-spec-form? spec) (validate-adequate-arg-validation-map fun-nm all)

      (keyword? spec) (throw (Exception. (str "fun macro @ " fun-nm ": could not resolve arg spec;\n" spec)))

      ($' not s/spec? spec) (throw (Exception. (str "fun macro @ " fun-nm ": last item of arg vec is not spec;\n" spec)))

      :else (throw (Exception. (str "fun macro @ " fun-nm ": unexpected cond nomatch; validation map:\n" all))))))

(def conform-return
  (fn [fun-nm spec body]
    (cond
      (and (adequate-spec-form? spec) ($' not (p s/valid? spec) body))
      (let [info (custom-apply-spec spec 'n/a body)]
        (throw (Exception. (str "fun macro @ " fun-nm ": return spec failure;\n" info))))

      (adequate-spec-form? spec) body

      (keyword? spec) (throw (Exception. (str "fun macro @ " fun-nm ": could not resolve return spec;\n" spec)))

      ($' not s/spec? spec) (throw (Exception. (str "fun macro @ " fun-nm ": return spec is not spec;\n" spec)))

      :else (throw (Exception. (str "fun macro @ " fun-nm ": unexpected cond nomatch; spec:\n" spec))))))

(defn fun*-macro-aux [& args]
  (let [nm (when (symbol? (first args)) (first args))
        body (last args)
        argvecs ((if nm next id) (drop-last args))
        arg-validation-maps (mapv ->arg-validation-map-form argvecs)
        arg-sys-vec (vec (mapcat drop-last argvecs))]
    (concat (if nm (list 'fn nm) '(fn))
            `(~arg-sys-vec
              (do
                (mapv (partial validate-arg-validation-map ~(if nm nm "anon-fn")) ~arg-validation-maps)
                ~body)))))

(defmacro fun* [& args]
  (if @activate-fun-macro (apply fun*-macro-aux args)
      (let [nm (when (symbol? (first args)) (first args))
            body (last args)
            argvecs ((if nm next id) (drop-last args))
            arg-sys-vec (vec (mapcat drop-last argvecs))]
        (concat (if nm (list 'fn nm) '(fn)) (list arg-sys-vec body)))))

(defn fun-macro-aux [& args]
  (let [form-wo-spec&body (take (- (count args) 2) args)
        return-spec (last (drop-last args))
        body-w-conform (list 'conform-return (if (symbol? (first args)) (first args) "anon-fn") return-spec (last args))]
    (concat '(fun*) form-wo-spec&body [body-w-conform])))

(defmacro fun [& args]
  (if @activate-fun-macro (apply fun-macro-aux args)
      (let [form-wo-spec&body (take (- (count args) 2) args)]
        (concat '(fun*) form-wo-spec&body [(last args)]))))

(defn defun*-macro-aux [& args]
  (let [nm (first args)
        body (last args)
        argvecs (next (drop-last args))
        arg-validation-maps (mapv ->arg-validation-map-form argvecs)
        arg-sys-vec (vec (mapcat drop-last argvecs))]
    `(defn ~nm ~arg-sys-vec
       (do
         (mapv (partial validate-arg-validation-map ~nm) ~arg-validation-maps)
         ~body))))

(defmacro defun* [& args]
  (list 'do
        (list 'def (symbol (str (first args) "-defun*-info")) (str (vec (next (drop-last args)))))
        (if @activate-fun-macro (apply defun*-macro-aux args)
            (let [nm (first args)
                  body (last args)
                  argvecs (next (drop-last args))
                  arg-sys-vec (vec (mapcat drop-last argvecs))]
              (list 'do
                    (list 'def (symbol (str nm "-info")) (str (drop-last args)))
                    (list 'defn nm arg-sys-vec body))))))

(defn defun-macro-aux [& args]
  (let [form-wo-spec&body (take (- (count args) 2) args)
        return-spec (last (drop-last args))
        body-w-conform (list 'conform-return (first args) return-spec (last args))]
    (concat '(defun*) form-wo-spec&body [body-w-conform])))

(defmacro defun [& args]
  (list 'do
        (list 'def (symbol (str (first args) "-defun-info")) (str (vec (next (drop-last args)))))
        (if @activate-fun-macro (apply defun-macro-aux args)
            (let [form-wo-spec&body (take (- (count args) 2) args)]
              (concat '(defun*) form-wo-spec&body [(last args)])))))

; (defun myfn [x (s/spec int?)] [y (s/coll-of int?)] (s/spec int?)
;   (let [r (+ x (first y))]
;     (if (< r 10) r :over-ten)))
; myfn-defun-info
