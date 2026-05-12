(ns primrecur.patch
  (:require [jise.utils :as ju]
            [clojure.tools.macro :as macro]))

(in-ns 'clojure.tools.macro)
(defmacro macrolet!
  "Define local macros that are used in the expansion of exprs. The
   syntax is the same as for letfn forms.
   Preserves meta from form during macroexpansion."
  [fn-bindings & exprs]
  (let [[_ fn-bindings & exprs] &form
        names      (check-not-qualified (map first fn-bindings))
        name-map   (into {} (map (fn [n] [(list 'quote n) n]) names))
        macro-map  (eval `(letfn ~fn-bindings ~name-map))]
    (binding [macro-fns     (merge macro-fns macro-map)
              macro-symbols (apply dissoc macro-symbols names)]
      `(do ~@(doall (map expand-all exprs))))))

(in-ns 'jise.utils)
(clojure.core/require '[clojure.tools.macro :as macro])
(clojure.core/defn primitive? [params]
  (let [prims '#{long double}
        ret (-> params meta :tag)
        tags (->> params (map (comp :tag meta)))]
    (or (prims ret)
        (some prims tags))))

(defmacro defn+ [name & fdecl]
  (let [[_ name & fdecl] &form
        prev fdecl
        bodies (atom 0)
        bump (clojure.core/fn [x] (clojure.core/swap! bodies inc) x)
        [fdecl m] (if (string? (first fdecl))
                    (bump
                     [(next fdecl) {:doc (first fdecl)}])
                    [fdecl {}])
        [fdecl m] (if (map? fdecl)
                    (bump
                     [(next fdecl) (merge m (first fdecl))])
                    [fdecl m])
        fdecl (if (vector? (first fdecl))
                (list fdecl)
                fdecl)
        fdecl' (for [[params & body] fdecl
                     :let [params' (fixup-type-hints params)
                           meta (meta params)]]
                 `(~(with-meta (vec params')
                      (cond-> meta (:tag meta) (update :tag primitive-type)))
                   ~@body))
        impls (if (= (count fdecl') 1)
                (->>
                 (for [[params & body]  fdecl']
                   (if (primitive? params)
                     `(~params ;;~(with-meta params {:tag 'long})
                       (macro/macrolet!
                        [(~name [~'& body#]
                          (list* '~(symbol (str ".invokePrim"))
                                 '~(symbol "this")  body#))]
                        ~@body))
                     `(~params ~@body)))
                 first)
                fdecl')
        fdecl (if (not= impls fdecl')
                (let [old prev
                      nxt  `(~@(take @bodies old) ~@impls)]
                  nxt)
                fdecl)
        m (cond->> (merge {:arglists `'~(#'c/sigs fdecl')} m)
            (meta name)
            (merge (meta name)))]
    `(def ~(with-meta name m)
       (fn ~name ~@fdecl))))
(in-ns 'primrecur.patch)


