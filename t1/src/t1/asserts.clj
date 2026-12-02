(ns t1.asserts
  "Подготовка assert/assume к проверке во время выполнения (бонус, опция :runtime-asserts).
  Ссылки на нерекурсивные формулы подставляются в предикат. Квантор выполним, если:
  - он по bool - тогда это два значения;
  - он по int и у переменной есть явные границы снизу и сверху: в посылке импликации у forall,
    в конъюнкции у exists. Такой квантор становится узлом :range-quantifier, который hw4.ir
    превращает в цикл по диапазону границ. Тело вычисляется в цикле целиком и лениво, а диапазон
    лишь отсекает значения, где граница заведомо ложна.
  Остальные кванторы и рекурсивные формулы выполнить нельзя: такая проверка убирается и
  попадает в :warnings.")

(defn- uncheckable [reason]
  (throw (ex-info reason {::uncheckable true})))

;; распознавание границ

(defn- conjuncts [expr]
  (if (and (= :binary (:node expr)) (= :AND (:operator expr)))
    (concat (conjuncts (:left expr)) (conjuncts (:right expr)))
    [expr]))

(defn- guards
  "Условия, при нарушении любого из которых значение переменной не влияет на квантор:
  у forall - все посылки цепочки A -> B -> ..., у exists - конъюнкты тела."
  [quantifier body]
  (if (= :exists quantifier)
    (conjuncts body)
    (if (and (= :binary (:node body)) (= :IMPLIES (:operator body)))
      (concat (conjuncts (:left body)) (guards quantifier (:right body)))
      [])))

(defn- mentions? [expr name]
  (cond
    (map? expr) (or (and (= :name (:node expr)) (= name (:name expr)))
                    (some #(mentions? % name) (vals expr)))
    (sequential? expr) (some #(mentions? % name) expr)
    :else false))

(defn- total?
  "Вычисление не может бросить исключение. Только такое выражение можно вычислить заранее,
  не проверяя условия, которые стоят перед ним в предикате."
  [expr]
  (case (:node expr)
    (:int :name) true
    :unary (total? (:operand expr))
    :binary (and (contains? #{:PLUS :MINUS :STAR} (:operator expr))
                 (total? (:left expr)) (total? (:right expr)))
    :call (and (= "length" (:name expr)) (not (:formula-ref? expr)) (every? total? (:args expr)))
    false))

(def ^:private mirrored {:LT :GT :GT :LT :LE :GE :GE :LE})

(defn- variable-side?
  "`expr` - сама переменная или переменная со сдвигом в сторону `shift`: i + 1 < e сужает
  диапазон i < e, а i - 1 >= e - диапазон i >= e (границы читаются как для математических целых)."
  [expr var shift]
  (or (and (= :name (:node expr)) (= var (:name expr)))
      (and (= :binary (:node expr)) (= shift (:operator expr))
           (variable-side? (:left expr) var shift)
           (= :int (:node (:right expr))))))

(defn- bound
  "{:side :lower|:upper :strict? bool :expr e}, если `guard` ограничивает переменную `var`."
  [var {:keys [node operator left right] :as guard}]
  (when (and (= :binary node) (mirrored operator))
    (some (fn [[op subject limit]]
            (let [side (if (#{:LT :LE} op) :upper :lower)]
              (when (and (variable-side? subject var (if (= :upper side) :PLUS :MINUS))
                         (total? limit)
                         (not (mentions? limit var)))
                {:side side :strict? (contains? #{:LT :GT} op) :expr limit})))
          [[operator left right] [(mirrored operator) right left]])))

(defn- range-quantifier [{:keys [quantifier variable body] :as expr}]
  (let [bounds (keep #(bound (:name variable) %) (guards quantifier body))
        side (fn [s] (first (filter #(= s (:side %)) bounds)))
        lower (side :lower)
        upper (side :upper)]
    (when-not (and lower upper)
      (uncheckable (str "quantifier '" (name quantifier) "' over '" (:name variable)
                        "' has no explicit lower and upper bounds")))
    (assoc expr :node :range-quantifier :lower lower :upper upper)))

;; раскрытие предиката

(declare expand)

(defn- expand-quantifier
  [{:keys [formulas counter] :as ctx} env active {:keys [quantifier variable body position] :as expr}]
  (let [{:keys [name type]} variable]
    (if (= :bool type)
      (let [with (fn [value]
                   (expand ctx (assoc env name {:node :bool :type :bool :value value :position position})
                           active body))]
        {:node :binary :type :bool :position position
         :operator (if (= :forall quantifier) :AND :OR)
         :left (with false) :right (with true)})
      ;; свежее имя (с `$`, которого нет в именах Funny): иначе переменная квантора из формулы
      ;; захватила бы одноимённую переменную из подставленного аргумента
      (let [fresh (str "$q" (swap! counter inc) "_" name)
            renamed {:node :name :type :int :name fresh :position position}]
        (range-quantifier
         (assoc expr
                :variable (assoc variable :name fresh)
                :body (expand ctx (assoc env name renamed) active body)))))))

(defn- expand
  "Подставляет формулы в выражение. `env` - значения параметров текущей формулы и переменных
  кванторов, `active` - формулы, раскрываемые сейчас (для обнаружения рекурсии)."
  [{:keys [formulas] :as ctx} env active expr]
  (let [again #(expand ctx env active %)]
    (case (:node expr)
      :quantifier (expand-quantifier ctx env active expr)
      :name (get env (:name expr) expr)
      :unary (update expr :operand again)
      :binary (-> expr (update :left again) (update :right again))
      :index (-> expr (update :target again) (update :index again))
      :call (let [args (mapv again (:args expr))]
              (if-not (:formula-ref? expr)
                (assoc expr :args args)
                (let [fname (:name expr)
                      formula (get formulas fname)]
                  (when (active fname)
                    (uncheckable (str "recursive formula '" fname "'")))
                  (expand ctx (zipmap (map :name (:params formula)) args)
                          (conj active fname) (:body formula)))))
      expr)))

(defn- prepare-stmt [ctx warnings stmt]
  (let [again #(prepare-stmt ctx warnings %)]
    (case (:node stmt)
      :block (update stmt :statements #(mapv again %))
      :if (cond-> (update stmt :then again)
            (:else stmt) (update :else again))
      :while (update stmt :body again)
      (:assert :assume)
      (try (update stmt :predicate #(expand ctx {} #{} %))
           (catch clojure.lang.ExceptionInfo e
             (when-not (::uncheckable (ex-data e)) (throw e))
             (swap! warnings conj
                    {:line (get-in stmt [:position :line])
                     :column (get-in stmt [:position :column])
                     :message (str (name (:node stmt)) " is not checked at run time: "
                                   (ex-message e))})
             {:node :block :position (:position stmt) :statements []}))
      stmt)))

(defn prepare
  "{:ast модуль-с-раскрытыми-проверками :warnings [...]} из типизированного AST."
  [module]
  (let [ctx {:formulas (into {} (map (juxt :name identity)) (:formulas module))
             :counter (atom 0)}
        warnings (atom [])
        functions (mapv (fn [f] (update f :body #(prepare-stmt ctx warnings %)))
                        (:functions module))]
    {:ast (assoc module :functions functions)
     :warnings (vec (sort-by (juxt :line :column) @warnings))}))
