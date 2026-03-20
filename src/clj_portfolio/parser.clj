(ns clj-portfolio.parser
  (:require
   [clojure.string :as cljstr]
   [clj-portfolio.fp :refer [p enum conj!!]]))

; character sets

(def digit #{\0 \1 \2 \3 \4 \5 \6 \7 \8 \9})

(def lowercase #{\a \b \c \d \e \f \g \h \i \j \k \l \m \n \o \p \q \r \s \t \u \v \w \x \y \z})

(def uppercase #{\A \B \C \D \E \F \G \H \I \J \K \L \M \N \O \P \Q \R \S \T \U \V \W \X \Y \Z})

(def alpha (set (concat lowercase uppercase)))

(def alphanum (set (concat alpha digit)))

(def special-path-chars #{\. \/ \- \_})

(def path-chars (set (concat alphanum special-path-chars)))

(def special-syms
  #{\« \» \' \" \/ \$ \{ \} \@ \! \? \# \% \^ \& \* \( \) \- \= \+ \. \; \: \~ \, \space \newline \< \> \[ \] \_})

; parser core

(def log (atom []))

(def id-atm (atom 0))

(def reset-logs!
  #(do
     (reset! log [])
     (reset! id-atm 0)))

(defrecord parser [path nm whenfn])

(def ->unpathed-parser
  (fn [nm whenfn]
    (fn [path]
      (->parser path nm whenfn))))

(def logs-at-path
  (fn [path logs]
    (filter #(= path (get-in % [:parser :path])) logs)))

(def logs-from-path
  (fn [path logs]
    (filter #(= path (take (count path) (get-in % [:parser :path]))) logs)))

(def immediate-children-logs-of-path
  (fn [path logs]
    (filter #(= (inc (count path)) (count (get-in % [:parser :path]))) (logs-from-path path logs))))

(def charseqs-to-string
  (fn [logs]
    (map (fn [log] (reduce #(%2 %1) log [#(update % :target (fn [x] (apply str (mapv second x)))) #(update % :result (fn [x] (when x [(first x) (apply str (mapv second (second x)))])))])) logs)))

(def run
  (fn [pathed-parser target]
    (let [r ((.whenfn pathed-parser) target)]
      (conj!! log {:parser pathed-parser :target target :result r})
      r)))

(def start
  (fn [unpathed-parser target]
    (run (unpathed-parser [0]) target)))

(defn nm<$> [f unpathed-parser]
  (fn [path]
    (let [pathed-parser (unpathed-parser path)]
      (->parser (.path pathed-parser) (f (.nm pathed-parser)) (.whenfn pathed-parser)))))

(defn fn<$> [f unpathed-parser]
  (fn [path]
    (let [pathed-parser (unpathed-parser path)]
      (->parser
       (.path pathed-parser)
       (.nm pathed-parser)
       (fn [charseq]
         (when-let [[l r] ((.whenfn pathed-parser) charseq)]
           [(f l) r]))))))

(defn path<$> [f unpathed-parser]
  (fn [path]
    (let [pathed-parser (unpathed-parser path)]
      (->parser
       (f path)
       (.nm pathed-parser)
       (.whenfn pathed-parser)))))

(def named-trivialp
  (fn [nm unpathed-parser]
    (fn [path]
      (->parser
       path
       nm
       (fn [charseq]
         (run (unpathed-parser (conj path 0)) charseq))))))

(def rename
  (fn [nm unpathed-parser]
    (nm<$> (constantly nm) unpathed-parser)))

; whenfn constructors

(defn satisfy->char [pred]
  (fn [charseq]
    (when (pred charseq)
      (seq [(first charseq) (rest charseq)]))))

(def satisfy-of-set
  (fn [set_]
    (satisfy->char #(some? (set_ (second (first %)))))))

; character parsers

(defn charp [c]
  (->unpathed-parser (str "charp " c) (satisfy->char #(= c (second (first %))))))

(def any-charp
  (->unpathed-parser "any-charp" (satisfy->char #(char? (second (first %))))))

(def digitp
  (->unpathed-parser "digitp" (satisfy-of-set digit)))

(def pathcharp
  (->unpathed-parser "pathcharp" (satisfy-of-set path-chars)))

(def alphap
  (->unpathed-parser "alphap" (satisfy-of-set alpha)))

(def alphanump
  (->unpathed-parser "alphanump" (satisfy-of-set alphanum)))

(def whitespacep
  (->unpathed-parser "whitespacep" (satisfy->char #(some? (#{\space \newline} (second (first %)))))))

; binary combinators

(def logify-bin-combinator ; lift binary combinator into logged parser
  (fn [new-parser-nm new-parser-whenfn pathless-parsera pathless-parserb]
    (fn [path]
      (let [parsera ((nm<$> (fn [nm] (str "(" new-parser-nm " left: " nm ")")) pathless-parsera) (conj path 0))
            parserb ((nm<$> (fn [nm] (str "(" new-parser-nm " right: " nm ")")) pathless-parserb) (conj path 1))]
        (->parser
         path
         (str "(" new-parser-nm " " (.nm parsera) " " (.nm parserb) ")")
         (new-parser-whenfn
          (p run
             parsera)
          (p run
             parserb)))))))

(defn *>-whenfn [parsera parserb]
  (fn [charseq]
    (when-let [result (parsera charseq)]
      (parserb (second result)))))

(defn *> [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "*>" *>-whenfn unpathed-parsera unpathed-parserb))

(defn *>-noskip-whenfn [parsera parserb]
  (fn [charseq]
    (when (parsera charseq)
      (parserb charseq))))

(defn *>-noskip [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "*>-noskip" *>-noskip-whenfn unpathed-parsera unpathed-parserb))

(defn <*-whenfn [parsera parserb]
  (fn [charseq]
    (when-let [result (parsera charseq)]
      (when-let [resultb (parserb (second result))]
        [(first result) (second resultb)]))))

(defn <* [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "<*" <*-whenfn unpathed-parsera unpathed-parserb))

(defn <*-noskip-whenfn [parsera parserb]
  (fn [charseq]
    (when-let [result (parsera charseq)]
      (when (parserb (second result))
        result
      ))))

(defn <*-noskip [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "<*-noskip" <*-noskip-whenfn unpathed-parsera unpathed-parserb))

(defn <*>-whenfn [parsera parserb]
  (fn [charseq]
    (when-let [resulta (parsera charseq)]
      (when-let [resultb (parserb (second resulta))]
        [[(first resulta) (first resultb)] (second resultb)]))))

(defn <*> [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "<*>" <*>-whenfn unpathed-parsera unpathed-parserb))

(defn <?-whenfn [parsera parserb]
  (fn <?1 [charseq]
    (when-let [resulta (parsera charseq)]
      (if-let [resultb (parserb (second resulta))]
        [[:both (first resulta) (first resultb)] (second resultb)]
        [[:one (first resulta)] (second resulta)]))))

;potentially deprecated by ?p
(defn <? [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "<?" <?-whenfn unpathed-parsera unpathed-parserb))

(defn ?>-whenfn [parsera parserb]
  (fn ?>1 [charseq]
    (if-let [resulta (parsera charseq)]
      (when-let [resultb (parserb (second resulta))]
        [[:both (first resulta) (first resultb)] (second resultb)])
      (when-let [result (parserb charseq)]
        [[:one (first result)] (second result)]))))

;potentially deprecated by ?p
(defn ?> [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "?>" ?>-whenfn unpathed-parsera unpathed-parserb))

(defn <|>-whenfn [parsera parserb]
  (fn [charseq]
    (if-let [r (parsera charseq)]
      r
      (when-let [r (parserb charseq)]
        r))))

(defn <|> [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "<|>" <|>-whenfn unpathed-parsera unpathed-parserb))

(defn *?>-whenfn [parsera parserb]
  (fn *?>1 [charseq]
    (if-let [r (parsera charseq)]
      (parserb (second r))
      (parserb charseq))))

(defn *?> [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "*?>" *?>-whenfn unpathed-parsera unpathed-parserb))

(defn <?*-whenfn [parsera parserb]
  (fn [charseq]
    (when-let [r (parsera charseq)]
      (if-let [r' (parserb (second r))]
        [(first r) (second r')]
        r))))

(defn <?* [unpathed-parsera unpathed-parserb]
  (logify-bin-combinator "<?*" <?*-whenfn unpathed-parsera unpathed-parserb))

; composite combinators

(defn successive-elms-aux [coll]
  (if-let [nxt (next coll)]
    (<*> (->unpathed-parser (str (prn-str (first coll)) " parser") (satisfy->char #(= (first coll) (second (first %)))))
         (successive-elms-aux nxt))
    (->unpathed-parser (str (prn-str (first coll)) " parser") (satisfy->char #(= (first coll) (second (first %)))))))

(defn successive-elms [coll]
  (nm<$>
   (constantly (str "successive-elms " (prn-str coll)))
   (successive-elms-aux coll)))

(def successive-ps-aux
  (fn this [pathed-parsers charseq acc]
    (cond
      (empty? pathed-parsers) [acc charseq]
      :else (when-let [[l r] (run (first pathed-parsers) charseq)]
              (this (rest pathed-parsers) r (conj (vec acc) l))))))

(def successive-ps
  (fn [unpathed-parsers]
    (fn [path]
      (let [pathed-parsers (map (fn [[i x]] ((path<$> #(conj % i) x) path)) (enum unpathed-parsers))]
        (->parser
         path
         (cljstr/join " " (cons "(successive-ps " (conj (vec (map #(.nm %) pathed-parsers)) ")")))
         #(successive-ps-aux pathed-parsers % []))))))

(def somep-aux
  (fn this [pathed-parsers charseq]
    (if (empty? pathed-parsers) nil
        (if-let [r (run (first pathed-parsers) charseq)]
          r
          (this (rest pathed-parsers) charseq)))))

(defn somep [unpathed-parsers]
  (fn [path]
    (let [pathed-parsers (map (fn [[i x]] ((path<$> #(conj % i) x) path)) (enum unpathed-parsers))]
      (->parser
       path
       (cljstr/join " " (cons "(somep " (conj (vec (map #(.nm %) pathed-parsers)) ")")))
       (p somep-aux pathed-parsers)))))

(defn between [unpathed-start unpathed-middle unpathed-end]
  (fn [path]
    (let [pathed-start (unpathed-start (conj path 0))
          pathed-middle (unpathed-middle (conj path 1))
          pathed-end (unpathed-end (conj path 2))]
      (->parser
       path
       (str "(between; " (.nm pathed-start) "; " (.nm pathed-middle) "; " (.nm pathed-end) ")")
       (p run ((<* (*> unpathed-start unpathed-middle) unpathed-end) (conj path 0)))))))

(def many-aux
  (fn [unpathed-parser parent-path]
    (fn this [sq path-acc result-acc]
      (if-let [[l r] (run (unpathed-parser (conj parent-path path-acc)) sq)]
        (this r (inc path-acc) (conj result-acc l))
        [result-acc sq]))))

(defn many [unpathed-parser]
  (fn [path]
    (->parser
     path
     (str "(many " (.nm (unpathed-parser path)) ")")
     #(let [r ((many-aux unpathed-parser path) % 0 [])]
        (if (= r [[] %]) nil r)))))

(defn separated-by [unpathed-separee unpathed-separator]
  (nm<$> #(str "(separated-by: " % ")")
         (fn<$> (fn [[l r]] (cons l r))
                (<*> unpathed-separee (many (*> unpathed-separator unpathed-separee))))))

(def notp
  (fn [unpathed-parser]
    (let [negated-parser-w-log-info (nm<$> #(str "(of notp: " % ")") unpathed-parser)]
      (fn [path]
        (->parser
         path
         "notp"
         (fn [charseq]
           (cond (run (negated-parser-w-log-info (conj path [-1])) charseq) nil
                 (empty? charseq) nil
                 :else [nil charseq])))))))

(def many-except
  (fn [unpathed-parser-for-many unpathed-parser-for-not]
    (nm<$> (constantly "many-except") (many (*> (notp unpathed-parser-for-not) unpathed-parser-for-many)))))

(def ?p
  (fn [unpathed-parser]
    (fn [path]
      (->parser
       path
       "?p"
       (fn [charseq]
         (if-let [x (run (unpathed-parser (conj path 0)) charseq)]
           x
           [:?p-none charseq]))))))

;<$> aliases

(def tag
  (fn [kw unpathed-parser]
    (fn<$> (fn [x] {kw x}) unpathed-parser)))

(def merge-tags
  (fn [unpathed-parser-w-tags]
    (fn<$> (p apply merge) unpathed-parser-w-tags)))

(def drop-untagged
  (fn [unpathed-parsers]
    (fn<$> (p filter map?) unpathed-parsers)))

(def flatten-to-str
  (fn [unpathed-parser]
    (fn<$>
     (fn [x]
       (when (string? x) (throw (Exception. (str "expected non-string, got: " x))))
       (apply str (remove int? (flatten x))))
     unpathed-parser)))

; path parsers

(def absolute-path
  (flatten-to-str (<*> (charp \/) (many pathcharp))))

(def relative-path-singledot
  (flatten-to-str (<*> (<*> (notp (successive-elms "../")) (charp \.)) (many pathcharp))))

(def relative-path-doubledot
  (<*> (many (flatten-to-str (successive-elms "../"))) (flatten-to-str (many pathcharp))))

(def pathp
  (nm<$> (constantly "pathp") (somep [absolute-path relative-path-singledot relative-path-doubledot])))

; other parsers

(def spacesp
  (nm<$> (constantly "spacesp") (many whitespacep)))

(def intp
  (nm<$> (constantly "intp") (fn<$> #(Integer/parseInt (apply str (map second %))) (many digitp))))

(def ansi-escp
  (successive-ps
   [(charp (char 27))
    (charp \[)
    (many (somep [digitp (charp \;)]))
    alphap]))





