(ns clj-portfolio.fp)

(def tuplize
  (fn [n sq]
    (partition n (apply interleave (map #(drop % sq) (range n))))))

(def p partial)

(defn enum-intl [sq]
  (interleave (range) sq))

(defn enum [sq]
  (partition-all 2 (enum-intl sq)))

(defn update-seq [seq_ n f]
  (let [[fst [sndfst & sndrst]] (split-at n seq_)]
    (concat fst (list* (f sndfst) sndrst))))

(defn assoc-seq [seq_ n x]
  (let [[fst [_sndfst & sndrst]] (split-at n seq_)]
    (concat fst (list* x sndrst))))

(defn update+ [target & args]
  (if (empty? args) target
      (let [[nxt rst] (split-at 2 args)]
        (apply update+ (apply update target nxt) rst))))

(def split-doing (fn [f g target] [(f target) (g target)]))
(def split-doing# (fn [f g] (partial split-doing f g)))
(def bimap (fn [f g [a b]] [(f a) (g b)]))
(def bimap# (fn [f g] (partial bimap f g)))
(def trimap (fn [f g h [a b c]] [(f a) (g b) (h c)]))
(def trimap# (fn [f g h] (partial trimap f g h)))
(def unwrap first)
(def filter# (fn [p] (partial filter p)))
(def filteruw (fn [p target] ((comp unwrap (filter# p)) target)))
(def filteruw# (fn [p] (partial filteruw p)))
(def map# (fn [f] (partial map f)))
(def sort-by# (fn [f] (partial sort-by f)))
(def reduce# (fn [f] (partial reduce f)))
(defn flip [f]
  (fn [& xs]
    (apply f (reverse xs))))

(def apply# (fn [f] (partial apply f)))
(def amp (fn [x f] (f x)))
(def amp# (fn [x] (fn [f] (f x))))
(def singleton (fn [x] [x]))

(def take# (fn [n] (partial take n)))

(def =# #(partial = %))
(def +# #(partial + %))
(def divby# (fn [x] #(/ % x)))

(def map-nilable
  (fn [f target]
    (let [mapping (map f target)]
      (filter #(not (nil? %)) mapping))))
(def map-nilable# (fn [f] (partial map-nilable f)))

(def assoc-in*
  (fn [kvs target]
    (reduce
     (fn [acc [next-keys next-val]] (assoc-in acc next-keys next-val)) target
     kvs)))

(def assoc-in*#
  (fn [kvs] (partial assoc-in* kvs)))

; deep-merge 
(defn deep-merge-with [f & maps]
  (apply
   (fn m [& maps]
     (if (every? map? maps)
       (apply merge-with m maps)
       (apply f maps)))
   maps))

(def keep-left
  (fn [a _b] a))
(def keep-right
  (fn [_a b] b))

(defn deep-merge<- [& maps]
  (apply deep-merge-with keep-left maps))

(def deep-merge<-#
  (fn [first-map]
    (partial deep-merge<- first-map)))

(defn ><-$-v-set [& maps]
  (apply
   deep-merge-with
   (fn [f x] (if (nil? x) f (f x)))
   maps))

(def ><-$-v-set#
  (fn [x] (partial ><-$-v-set x)))

(def flatten-aux
  (fn this [unit? acc next_]
    (if (unit? next_)
      (conj acc next_)
      (reduce (partial this unit?) acc next_))))

(def flatten-up-to-unit
  (fn [unit? x]
    (reduce (partial flatten-aux unit?) [] x)))

(def rec-app-until-aux
  (fn [end-cond init]
    (fn this [f' current]
      (let [result (f' current)]
        (if (end-cond init current result) result
            (this f' result))))))

(def rec-app-until
  (fn [f end-cond init]
    ((rec-app-until-aux end-cond init) f init)))

(def rec-app-until-changeless
  (fn [f init] (rec-app-until
                f
                (fn [_init current result] (= current result))
                init)))

(def apply-n-times
  (fn [n f target]
    (reduce #(%2 %1) target (repeat n f))))

(def pairs-of-self
  (fn [x] (map (fn [y] (map (fn [z] [y z]) x))
               x)))

(def split-whenever-elm-eq-excluding
  (fn [toeq str_]
    ((fn this [toeq str_ acc]
       (let [until-toeq (apply str (take-while #(not (= % toeq)) str_))
             at-toeq-and-next (apply str (rest (drop-while #(not (= % toeq)) str_)))]
         (if (empty? at-toeq-and-next)
           (into acc [until-toeq])
           (this toeq at-toeq-and-next (into acc [until-toeq]))))) toeq str_ [])))

(def bim#
  (fn [f] (bimap# identity (map# f))))
(def bif#
  (fn [f] (bimap# identity f)))

(def nmap
  (fn this [fs target]
    (when (not (= (count fs) (count target))) (throw (Exception. "nmap took args of different size")))
    (if (empty? fs) []
        (concat [((first fs) (first target))] (this (rest fs) (rest target))))))
(def nmap#
  (fn [fs] (partial nmap fs)))

(def reset!# (fn [atm]
               (partial reset! atm)))
(def swap!# (fn [atm]
              (partial swap! atm)))

(def conj!!
  (fn [atm x] (swap! atm (fn [y] (conj y x)))))

(def into!!
  (fn [atm x] (swap! atm (fn [y] (into y x)))))

(defn pairs-of-self'
  [x]
  (lazy-seq
   (loop [target (seq x)
          acc ()]
     (if (empty? target) acc
         (let [nxt (first target)
               loop-result
               (loop [target' target
                      acc' []]
                 (if (empty? target') acc'
                     (recur (rest target')
                            (cons (seq [nxt (first target')]) acc'))))]
           (recur (rest target)
                  (cons loop-result acc)))))))

(def act-on-self_pairs
  (fn [action x]
    (let [mutify (mapv atom x)]
      (do (mapv (fn [y] (mapv (fn [z] (action y z)) mutify)) mutify)
          (mapv deref mutify)))))

;do not manage atoms manually

(def act-on-self_pairs'
  (fn [pred f x]
    (filter some? (act-on-self_pairs
                   (fn [l-atm r-atm]
                     (let [l-deref @l-atm
                           r-deref @r-atm]
                       (when (pred l-deref r-deref)
                         (reset! r-atm nil)
                         (reset! l-atm (f l-deref r-deref)))))

                   x))))

(defn act-on-self_pairs2
  [on-pairs-f on-row-f x]
  (lazy-seq
   (loop [target (seq x)
          acc ()]
     (if (empty? target) acc
         (let [nxt (first target)
               loop-result
               (loop [target' target
                      acc' []]
                 (if (empty? target') acc'
                     (recur (rest target')
                            (cons (on-pairs-f nxt (first target')) acc'))))]
           (recur (rest target)
                  (cons (on-row-f loop-result) acc)))))))

(def kvm-map
  (fn [f kvm]
    (into {} (map f kvm))))

(def doto-tst
  (fn [t f]
    (persistent! (doto (transient t) f))))

(defn doto' [t & fns]
  (let [atm (atom t)]
    (reduce (fn [_ nxt] (swap! atm (fn [x] (if-let [r (nxt x)] r x)))) nil fns)
    (deref atm)))

(def |+vec
  (fn [x]
    (if (coll? x)
      (vec x)
      [x])))

(def |+seq
  (fn [x]
    (if (coll? x)
      (seq x)
      (list x))))

(defn fn-cond [& args]
  (fn [x]
    (if-let [r ((first args) x)] ((second args) r)
            (let [nxt (drop 2 args)]
              (if (empty? nxt)
                (throw (Exception. (str "fn-cond nomatch on: " (prn-str x))))
                ((fn-cond nxt) x))))))

(def preserve-nil
  (fn [f]
    (fn [x]
      (if (nil? x)
        nil
        (f x)))))

(def id identity)

(defn concat+ [& args]
  (apply concat (map (preserve-nil |+seq) args)))

(def $ comp)

(defn $' [& args]
  ((apply comp (drop-last args)) (last args)))

(defn $|-impl
  ([& fs]
   (fn [& args]
     (when-let [r (apply (first fs) args)]
       ((apply $|-impl (rest fs)) r))))
  ([] id))

;; preserve nil in composition. if anywhere in the composition, the result is nil, then the entire composition will return nil
(defn $| [& args] (apply $|-impl (reverse args)))

(defn $|+id [& fs]
  (comp (fnil id id) (apply $| fs)))

(defn $|+= [& fs]
  (fn
    ([x] ((comp (fnil id x) (apply $| fs)) x))
    ([x & xs] (apply (comp (fnil id (cons x xs)) (apply $| fs)) (cons x xs)))))

(defn nil-> [x]
  (fnil id x))

(defn $|+_ [x & fs]
  (comp (nil-> x) (apply $| fs)))

(defn coll->app [x]
  (apply (first x) (rest x)))

(defn app [f x]
  (f x))

(defn |
  ([f]
   (fn
     ([x] (when (f x) x))
     ([x & xs] (when (apply f (cons x xs)) (cons x xs)))))
  ([f & fs]
   (fn
     ([x] (when ((coll->app (concat+ partial f fs)) x) x))
     ([x & xs] (when (apply (concat+ partial f fs) (cons x xs)) (cons x xs))))))

(def |seq? (| seq?))
(def |map? (| map?))
(def |vec? (| vector?))
(def |vector? (| vector?))
(def |coll? (| coll?))

(def |on-when
  (fn [f on-when-f]
    (fn [x]
      (when (f x) (on-when-f (f x))))))

(def on-when
  (fn [tst on-when-f]
    (when tst (on-when-f tst))))

(def |+on-when
  (fn [f on-when-f]
    (fn [x]
      (let [tst (f x)]
        (if tst (on-when-f tst)
            x)))))

(defn ^:no-p juxt% [& args]
  (fn [& args']
    (apply (first args) (apply (apply juxt (rest args)) args'))))

(defn juxt->app [& args]
  (fn [& args']
    (let [r (apply (apply juxt args) args')]
      (apply (first r) (rest r)))))

(defn juxt->&f [& args]
  (fn [& args']
    (let [r (apply (apply juxt args) args')]
      (apply comp r))))

(defn juxt->&&f [& args]
  (fn [& args']
    (let [r (apply (apply juxt args) args')]
      (apply $| r))))

(defn when' [tst branch]
  (when tst branch))

(defn when< [tst-f branch]
  (fn [x]
    (when (tst-f x) branch)))

(defn when> [tst branch-f]
  (fn [x]
    (when tst (branch-f x))))

(defn when& [tst-f branch-f]
  (fn [x]
    (when (tst-f x) (branch-f x))))

(defn =when [tst branch]
  (fn [x]
    (if tst branch x)))

(defn =when< [tst-f branch]
  (fn [x]
    (=when (tst-f x) branch)))

(defn =when> [tst branch-f]
  (fn [x]
    (=when tst (branch-f x))))

(defn =when& [tst-f branch-f]
  (fn [x]
    (=when (tst-f x) (branch-f x))))

(defn =fwhen [tst branch]
  (if tst branch id))

(defn =fwhen< [tst-f branch]
  (fn [x]
    (=fwhen (tst-f x) branch)))

(defn =fwhen> [tst branch-f]
  (fn [x]
    (=fwhen tst (branch-f x))))

(defn =fwhen& [tst-f branch-f]
  (fn [x]
    (=fwhen (tst-f x) (branch-f x))))

(def const constantly)

(defn on-if [f true-f false-f]
  (fn [x]
    (let [tst (f x)]
      (if tst (true-f tst)
          (false-f x)))))

(defn on-cond
  ([] (throw (Exception. "on-cond nomatch")))
  ([f] f)
  ([f g & rst] (fn [x] ((on-if f g (apply on-cond rst)) x))))

(defn ||
  ([x] (when x x))
  ([x & xs] (if x x (apply || xs))))

;;return first non-nil
(defn ||f  [& args]
  (apply some-fn (reverse args)))

(defn ||fid [& args]
  (apply some-fn (conj (vec (reverse args)) id)))

(def matches-start
  (fn [x to-take]
    (= (seq x) (take (count x) to-take))))

(def &-no-p-ids
  ['juxt '||f '||fid])

(def &-macros-aux
  (fn [form]
    (cond (symbol? form) form
          (some #(matches-start (name %) (name (first form))) &-no-p-ids) `(fn ~'[x] (~form ~'x))
          (#{'pp} (first form)) form
          :else `(fn ~'[x] ~(seq (conj (vec form) 'x))))))

(defmacro &f
  {:clj-kondo/ignore [:invalid-arity]}
  [& args]
  (let [w-partial (mapv
                   &-macros-aux
                   args)]
    `(apply comp ~w-partial)))

(defmacro &&f
  {:clj-kondo/ignore [:invalid-arity]}
  [& args]
  (let [w-partial (mapv
                   &-macros-aux
                   args)]
    `(apply $| ~w-partial)))

(defn |+map
  ([] {})
  ([x] (apply |+map x))
  ([k v & args] (merge {k v} (apply |+map args))))

(def pp
  (fn [f]
    (fn [x]
      (fn [y] (f x y)))))

(def p'
  (fn [f]
    (fn [x] (f x))))

(def np-impl
  (fn this [n f ctx]
    (if (zero? n)
      (apply f ctx)
      (fn [x] (this (dec n) f (conj ctx x))))))

(def np
  (fn [n f]
    (np-impl n f [])))

(def |!=
  (fn [x y]
    (if (= x y)
      nil
      y)))

(def |!=f
  (fn [f x]
    (let [app (f x)]
      (if (= app x)
        nil
        app))))

(defn juxt+-impl [seq_]
  (lazy-seq (when-let [sq (seq seq_)]
              (let [fst (first sq)]
                (cons fst (juxt+-impl (map (partial amp fst) (rest sq))))))))

(defn juxt+ [& args]
  (let [partializing (map (fn [[i f]] (np i f)) (partition-all 2 (interleave (map inc (reverse (range (count args)))) args)))]
    (fn [x] (reverse (rest (juxt+-impl (cons x (reverse partializing))))))))

(defn juxt+' [& fs]
  (fn [& xs]
    (first (apply (apply juxt+ fs) xs))))

(def take-while+
  (fn [pred sq]
    (concat (take-while pred sq) (seq [(first (drop-while pred sq))]))))

(defn assoc< [k v]
  #(assoc % k v))
(defn assoc-in< [path v]
  #(assoc-in % path v))
(defn update< [k f]
  #(update % k f))
(defn update-in< [path f]
  #(update-in % path f))
(defn get< [k]
  #(get % k))
(defn get-in< [path]
  #(get-in % path))

(defn stairs-map [f seq_]
  (lazy-seq
   (when-let [sq (seq seq_)]
     (let [[fst & rst] (map f sq)]
       (cons fst (stairs-map f rst))))))

(defn pf% [f]
  (fn [& args]
    (fn [& args'] (apply f (first args') (concat args (next args'))))))

(defn p* [& args]
  (apply partial (cons apply args)))

(def %+<
  (fn [f]
    (fn [& args] #(apply f (first args) % (rest args)))))

(def %++<
  (fn [f]
    (fn [& args]
      (let [[[fst snd] rst] (split-at 2 args)]
        #(apply f fst snd % rst)))))

(def p& (fn [& args] (apply partial amp args)))
(def pp& (pp amp))

(defn mmap [f x]
  (map (partial map f) x))

(defn ? [x y z]
  (if x y z))

(defn map+ [f x]
  (amp x
       (on-cond
        |seq? (p map f)
        |vec? (p mapv f)
        |map? ($ (p into {}) (p map vec) (p mmap f))
        (| set?) ($ set (p map f))
        f)))

(defn pmap+ [f x]
  (cond
    (map? x) (into {} (map vec (partition 2 (pmap f (apply concat x)))))
    (seq? x) (pmap f x)
    (vector? x) (vec (pmap f x))
    :else x))

(defn all? [pred coll]
  (if-let [x (seq coll)]
    (every? true? (map pred x))
    (throw (Exception. (str "all?: arg is not seqable: " coll)))))

