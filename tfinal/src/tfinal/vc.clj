(ns tfinal.vc
  "Генератор условий корректности: типизированный AST -> простые команды -> слабейшее
  предусловие -> по одному SMT-LIB скрипту на каждую цель.

  Команды:
    [:assign имя терм]        присваивание
    [:assert цель терм]       цель = {:label :line}; должна выполняться здесь
    [:assume терм]            дальше считается истинным
    [:havoc имя новое]        значение `имя` забывается: дальше это свободная константа `новое`
    [:havoc-data имя новое]   то же только для содержимого массива, длина сохраняется
    [:if терм тогда иначе]

  Цикл, вызов и проверки определённости выражаются через эти команды, а wp задан только для них.
  Доказывается частичная корректность. int по умолчанию - математическое целое: диапазоном int
  ограничены только параметры проверяемой функции (это входы). С :overflow добавляются цели об
  отсутствии переполнения, и тогда в диапазоне лежат все значения программы.
  Предполагать диапазон без этих целей нельзя: вычисленное значение может в него не входить,
  допущение станет противоречием, и \"докажется\" что угодно."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [t0.pipeline :as pipeline]
            [tfinal.smt :as smt]))

(def ^:private min-int -2147483648)
(def ^:private max-int 2147483647)

(def ^:private preamble
  "(set-option :produce-models true)
(declare-datatypes ((IntArray 0)) (((mk-array (data (Array Int Int)) (len Int)))))
; деление int в JVM усекает к нулю, а div в SMT-LIB - евклидово
(define-fun funny-div ((a Int) (b Int)) Int (ite (>= a 0) (div a b) (- (div (- a) b))))
")

(defn- sort-of [type] (case type :int "Int" :bool "Bool" :int-array "IntArray"))

;; термы

(defn- conj-term [a b] (cond (true? a) b (true? b) a :else ["and" a b]))
(defn- implies-term [a b] (cond (true? a) b (true? b) true :else ["=>" a b]))

(defn- in-int-range [term] ["and" ["<=" min-int term] ["<=" term max-int]])

(defn- type-fact
  "Что известно о произвольном значении типа. `bounded` - значение заведомо из диапазона int."
  [name type bounded]
  (case type
    :int (if bounded (in-int-range name) true)
    :int-array (conj-term ["<=" 0 ["len" name]]
                          (if bounded ["<=" ["len" name] max-int] true))
    :bool true))

(defn- substitute
  "Заменяет свободную константу `name` на `value`. Связанные переменные кванторов и формул
  называются иначе (префиксы q_, p_), поэтому захват невозможен."
  [term name value]
  (cond
    (= term name) value
    (vector? term) (mapv #(substitute % name value) term)
    :else term))

(defn- symbols [term]
  (cond
    (string? term) #{term}
    (sequential? term) (reduce #(into %1 (symbols %2)) #{} term)
    :else #{}))

;; контекст трансляции одной функции

(defn- fresh!
  "Новая константа типа `type` на основе имени `base`."
  [ctx base type]
  (let [n (str base "!" (swap! (:counter ctx) inc))]
    (swap! (:decls ctx) assoc n type)
    n))

(defn- program-var [name] (str "v_" name))

(def ^:private operators
  {:PLUS "+" :MINUS "-" :STAR "*" :EQEQ "=" :LE "<=" :GE ">=" :LT "<" :GT ">"
   :AND "and" :OR "or" :IMPLIES "=>"})

(def ^:private arithmetic #{:PLUS :MINUS :STAR :SLASH})

;; предикаты (чистая трансляция без проверок определённости)

(defn- spec-term
  "Терм предиката. `env` - имя Funny -> терм."
  [ctx env expr]
  (let [again #(spec-term ctx env %)]
    (case (:node expr)
      :int (:value expr)
      :bool (:value expr)
      :name (get env (:name expr))
      :unary (let [a (again (:operand expr))]
               (if (= :NOT (:operator expr)) ["not" a] ["-" a]))
      :binary (let [a (again (:left expr))
                    b (again (:right expr))
                    op (:operator expr)]
                (case op
                  :SLASH ["funny-div" a b]
                  :NE ["not" ["=" a b]]
                  [(operators op) a b]))
      :index ["select" ["data" (again (:target expr))] (again (:index expr))]
      :quantifier (let [{:keys [name type]} (:variable expr)
                        bound (str "q_" name "!" (swap! (:counter ctx) inc))]
                    [(clojure.core/name (:quantifier expr))
                     [[bound (sort-of type)]]
                     (spec-term ctx (assoc env name bound) (:body expr))])
      :call (let [args (mapv again (:args expr))]
              (cond
                (:formula-ref? expr) (if (empty? args)
                                       (str "f_" (:name expr))
                                       (into [(str "f_" (:name expr))] args))
                (= "length" (:name expr)) ["len" (first args)]
                :else (throw (ex-info "VC generation does not support function calls in predicates"
                                      {:vc-unsupported true
                                       :line (get-in expr [:position :line])
                                       :column (get-in expr [:position :column])})))))))

;; выражения программы: терм плюс команды (проверки и вызовы) в порядке вычисления

(defn- line-of [node] (get-in node [:position :line]))

(defn- check!
  "Проверяет условие, после чего считает его выполненным (иначе было бы исключение)."
  [cmds label node term]
  (swap! cmds conj [:assert {:label label :line (line-of node)} term] [:assume term]))

(defn- scope-env [ctx] (into {} (map (fn [n] [n (program-var n)])) (keys (:var-types ctx))))

(declare code-term)

(defn- call-commands!
  "Вызов по контракту: проверяется precondition, результаты - новые константы,
  о которых известны только их тип и postcondition. Возвращает эти константы."
  [ctx cmds expr]
  (let [callee (get (:functions ctx) (:name expr))
        args (mapv #(code-term ctx cmds %) (:args expr))
        env (zipmap (map :name (:params callee)) args)
        results (mapv (fn [r] (fresh! ctx (str "r_" (:name r)) (:type r))) (:returns callee))
        env' (merge env (zipmap (map :name (:returns callee)) results))]
    (when-let [requires (:requires callee)]
      (check! cmds (str "precondition of '" (:name expr) "'") expr (spec-term ctx env requires)))
    (doseq [[r result] (map vector (:returns callee) results)]
      (swap! cmds conj [:assume (type-fact result (:type r) (:overflow ctx))]))
    (when-let [ensures (:ensures callee)]
      (swap! cmds conj [:assume (spec-term ctx env' ensures)]))
    results))

(defn- overflow-check! [ctx cmds node term]
  (when (:overflow ctx)
    (check! cmds "no int overflow" node (in-int-range term)))
  term)

(defn- literal? [expr]
  (or (= :int (:node expr))
      (and (= :unary (:node expr)) (= :MINUS (:operator expr)) (literal? (:operand expr)))))

(defn code-term
  "Терм выражения программы. Команды, выполняемые при его вычислении, добавляются в `cmds`."
  [ctx cmds expr]
  (let [again #(code-term ctx cmds %)]
    (case (:node expr)
      (:int :bool) (:value expr)
      :name (program-var (:name expr))
      :unary (cond
               (= :NOT (:operator expr)) ["not" (again (:operand expr))]
               (literal? expr) ["-" (again (:operand expr))]
               :else (overflow-check! ctx cmds expr ["-" (again (:operand expr))]))
      :binary
      (let [op (:operator expr)
            a (again (:left expr))]
        (if (#{:AND :OR :IMPLIES} op)
          ;; правая часть вычисляется не всегда, поэтому её команды выполняются под условием
          (let [right (atom [])
                b (code-term ctx right (:right expr))]
            (when (seq @right)
              (swap! cmds conj (if (= :OR op) [:if a [] @right] [:if a @right []])))
            [(operators op) a b])
          (let [b (again (:right expr))]
            (when (= :SLASH op)
              (check! cmds "divisor is not zero" expr ["not" ["=" b 0]]))
            (cond
              (= :NE op) ["not" ["=" a b]]
              (arithmetic op) (overflow-check! ctx cmds expr
                                               [(if (= :SLASH op) "funny-div" (operators op)) a b])
              :else [(operators op) a b]))))
      :index (let [array (again (:target expr))
                   index (again (:index expr))
                   element ["select" ["data" array] index]]
               (check! cmds "array index is in bounds" expr
                       ["and" ["<=" 0 index] ["<" index ["len" array]]])
               (when (:overflow ctx)
                 (swap! cmds conj [:assume (in-int-range element)]))
               element)
      :call (if (= "length" (:name expr))
              ["len" (again (first (:args expr)))]
              (first (call-commands! ctx cmds expr))))))

;; операторы

(defn- assigned
  "{имя :whole|:elements} - какие переменные меняет оператор и целиком ли."
  [stmt]
  (let [merge-kind (fn [a b] (if (= a b) a :whole))]
    (case (:node stmt)
      :block (apply merge-with merge-kind {} (map assigned (:statements stmt)))
      :assign {(:target stmt) :whole}
      :array-update {(:target stmt) :elements}
      :tuple-assign (zipmap (:targets stmt) (repeat :whole))
      :if (merge-with merge-kind (assigned (:then stmt))
                      (if (:else stmt) (assigned (:else stmt)) {}))
      :while (assigned (:body stmt))
      {})))

(defn- statement-commands
  [ctx stmt]
  (let [cmds (atom [])
        env (scope-env ctx)
        emit #(apply swap! cmds conj %&)]
    (case (:node stmt)
      :block (doseq [s (:statements stmt)]
               (swap! cmds into (statement-commands ctx s)))
      :assign (let [value (code-term ctx cmds (:value stmt))]
                (emit [:assign (program-var (:target stmt)) value]))
      :array-update
      (let [array (program-var (:target stmt))
            index (code-term ctx cmds (first (:indices stmt)))
            value (code-term ctx cmds (:value stmt))]
        (check! cmds "array index is in bounds" stmt
                ["and" ["<=" 0 index] ["<" index ["len" array]]])
        (emit [:assign array ["mk-array" ["store" ["data" array] index value] ["len" array]]]))
      ;; результаты - новые константы, поэтому последовательные присваивания не мешают друг другу
      :tuple-assign
      (let [results (call-commands! ctx cmds (:value stmt))]
        (doseq [[target result] (map vector (:targets stmt) results)]
          (emit [:assign (program-var target) result])))
      :if (let [condition (code-term ctx cmds (:condition stmt))]
            (emit [:if condition
                   (statement-commands ctx (:then stmt))
                   (if (:else stmt) (statement-commands ctx (:else stmt)) [])]))
      ;; assert I; забыть изменяемое; assume I; вычислить g;
      ;; if g { тело; assert I; дальше ничего не проверяется } - после if идёт код за циклом
      :while
      (let [invariant (if-let [i (:invariant stmt)] (spec-term ctx env i) true)
            goal (fn [label] [:assert {:label label :line (line-of stmt)} invariant])]
        (emit (goal "invariant holds on entry"))
        (doseq [[name kind] (sort-by key (assigned (:body stmt)))
                :let [type (get (:var-types ctx) name)
                      v (program-var name)]]
          (if (= :elements kind)
            (emit [:havoc-data v (fresh! ctx (str "d_" name) :data)])
            (let [new (fresh! ctx v type)]
              (emit [:havoc v new] [:assume (type-fact v type (:overflow ctx))]))))
        (emit [:assume invariant])
        (let [condition (code-term ctx cmds (:condition stmt))
              body (statement-commands ctx (:body stmt))]
          (emit [:if condition
                 (conj (vec body) (goal "invariant is preserved") [:assume false])
                 []])))
      (:assert :assume)
      (let [predicate (spec-term ctx env (:predicate stmt))]
        (when (= :assert (:node stmt))
          (emit [:assert {:label "assert" :line (line-of stmt)} predicate]))
        (emit [:assume predicate])))
    @cmds))

;; слабейшее предусловие

(defn- map-goals [goals f]
  (into (sorted-map) (map (fn [[id g]] [id (update g :formula f)])) goals))

(declare wp)

(defn- wp-command
  "`goals` - {номер {:label :line :formula}}. Каждая цель преобразуется отдельно,
  чтобы контрпример указывал на конкретное нарушение."
  [ctx [op a b c] goals]
  (case op
    :assign (map-goals goals #(substitute % a b))
    :havoc (map-goals goals #(substitute % a b))
    :havoc-data (map-goals goals #(substitute % a ["mk-array" b ["len" a]]))
    :assume (map-goals goals #(implies-term a %))
    :assert (assoc goals (swap! (:counter ctx) inc) (assoc a :formula b))
    :if (let [then-goals (wp ctx b goals)
              else-goals (wp ctx c goals)]
          (into (sorted-map)
                (for [id (set/union (set (keys then-goals)) (set (keys else-goals)))
                      :let [t (get then-goals id)
                            e (get else-goals id)
                            ft (get t :formula true)
                            fe (get e :formula true)]]
                  [id (assoc (or t e)
                             :formula (if (= ft fe)
                                        ft
                                        (conj-term (implies-term a ft)
                                                   (implies-term ["not" a] fe))))])))))

(defn- wp [ctx commands goals]
  (reduce (fn [goals command] (wp-command ctx command goals)) goals (reverse commands)))

;; формулы

(defn- formula-refs [expr]
  (cond
    (map? expr) (cond-> (reduce #(into %1 (formula-refs %2)) #{} (vals expr))
                  (:formula-ref? expr) (conj (:name expr)))
    (sequential? expr) (reduce #(into %1 (formula-refs %2)) #{} expr)
    :else #{}))

(defn- ordered-formulas
  "Формулы в порядке зависимостей или nil, если есть рекурсия."
  [formulas]
  (loop [pending formulas, done [], known #{}]
    (if (empty? pending)
      done
      (let [ready (filter #(every? known (formula-refs (:body %))) pending)]
        (when (seq ready)
          (let [names (set (map :name ready))]
            (recur (remove #(names (:name %)) pending) (into done ready) (into known names))))))))

(defn- formula-definitions
  "define-fun для каждой формулы. Рекурсивные формулы отклоняются: SMT-решатель принимает их
  определения как аксиомы, и противоречивая (p() => not p()) позволила бы доказать что угодно."
  [formulas]
  (let [ordered (ordered-formulas formulas)
        counter (atom 0)]
    (when-not ordered
      (throw (ex-info "VC generation does not support recursive formulas"
                      {:vc-unsupported true})))
    (apply str
           (for [f ordered
                 :let [params (mapv (fn [p] [(str "p_" (:name p)) (sort-of (:type p))]) (:params f))
                       env (zipmap (map :name (:params f)) (map first params))
                       body (spec-term {:counter counter} env (:body f))]]
             (str "(define-fun f_" (:name f) " ("
                  (str/join " " (map (fn [[n s]] (str "(" n " " s ")")) params))
                  ") Bool " (smt/text body) ")\n")))))

;; сборка и проверка

(defn- function-goals
  "Цели функции: {:goals [{:label :line :formula}] :decls {имя тип} :facts [...]}"
  [module-functions overflow f]
  (let [vars (concat (:params f) (:returns f) (:locals f))
        var-types (into {} (map (juxt :name :type)) vars)
        ctx {:functions module-functions :var-types var-types :overflow overflow
             :counter (atom 0)
             :decls (atom (into {} (map (fn [v] [(program-var (:name v)) (:type v)])) vars))}
        env (scope-env ctx)
        requires (when-let [r (:requires f)] (spec-term ctx env r))
        body (statement-commands ctx (:body f))
        ;; funny.md: опущенное постусловие - false. Это цель только самой функции: в call-commands!
        ;; вызывающий код про такую функцию ничего не узнаёт, иначе из false следовало бы что угодно
        ensures (if-let [e (:ensures f)]
                  [:assert {:label "postcondition" :line (line-of f)} (spec-term ctx env e)]
                  [:assert {:label "postcondition (ensures is omitted, so it is false)" :line (line-of f)}
                   false])
        commands (cond-> []
                   (some? requires) (conj [:assume requires])
                   true (into body)
                   true (conj ensures))
        goals (wp ctx commands (sorted-map))]
    {:goals (->> (vals goals)
                 (remove #(true? (:formula %)))
                 (sort-by (juxt :line :label)))
     :decls @(:decls ctx)
     :overflow overflow
     :params (:params f)}))

(defn- declaration [name type]
  (str "(declare-const " name " " (if (= :data type) "(Array Int Int)" (sort-of type)) ")\n"))

(defn- goal-script
  "Скрипт: unsat означает, что цель верна при всех значениях."
  [definitions decls params overflow formula]
  (let [param-names (map #(program-var (:name %)) params)
        used (sort (into (set param-names) (filter #(contains? decls %)) (symbols formula)))]
    (str preamble definitions
         (apply str (map #(declaration % (decls %)) used))
         ;; параметры - входы функции, поэтому всегда лежат в диапазоне своего типа
         (apply str (for [n used
                          :let [type (decls n)]
                          :when (#{:int :int-array} type)
                          :let [input? (contains? (set param-names) n)]]
                      (str "(assert " (smt/text (type-fact n type (or input? overflow))) ")\n")))
         "(assert (not " (smt/text formula) "))\n")))

(def ^:private shown-elements 8)

(defn- model-queries [params]
  (vec (mapcat (fn [p]
                 (let [v (program-var (:name p))]
                   (if (= :int-array (:type p))
                     (cons ["len" v] (for [i (range shown-elements)] ["select" ["data" v] i]))
                     [v])))
               params)))

(defn- read-model
  "Значения параметров из контрпримера: [[имя значение] ...]."
  [params values]
  (loop [params params, values values, out []]
    (if-let [p (first params)]
      (if (= :int-array (:type p))
        (let [[length & elements] (map smt/model-int (take (inc shown-elements) values))
              shown (vec (take (min (or length 0) shown-elements) elements))]
          (recur (rest params) (drop (inc shown-elements) values)
                 (conj out [(:name p) {:length length :elements shown}])))
        (recur (rest params) (rest values) (conj out [(:name p) (smt/model-int (first values))])))
      out)))

(defn- prove [definitions {:keys [decls params overflow]} goal timeout]
  (let [script (goal-script definitions decls params overflow (:formula goal))
        queries (model-queries params)
        {:keys [status values output]} (smt/check script queries timeout)]
    (cond-> {:label (:label goal) :line (:line goal) :script (str script "(check-sat)\n")
             :status (case status :unsat :proved :sat :counterexample :unknown)}
      (= :sat status) (assoc :model (if (seq values) (read-model params values) []))
      output (assoc :output output))))

(defn generate
  "SMT-условия типизированного модуля: [{:function :label :line :formula ...}] по функциям."
  [ast {:keys [overflow]}]
  (let [functions (into {} (map (juxt :name identity)) (:functions ast))]
    {:definitions (formula-definitions (:formulas ast))
     :functions (mapv (fn [f] [(:name f) (function-goals functions overflow f)]) (:functions ast))}))

(defn verify-source
  "Проверяет контракты модуля. {:errors [...]} при ошибках компиляции, иначе
  {:results [{:function :label :line :status :proved|:counterexample|:unknown :model :script}]}.
  Опции: :overflow, :timeout (секунды на цель, по умолчанию 10)."
  [source {:keys [timeout] :or {timeout 10} :as opts}]
  (let [{:keys [ast errors]} (pipeline/run source)]
    (if (seq errors)
      {:errors errors}
      (try
        (let [{:keys [definitions functions]} (generate ast opts)]
          {:results (vec (for [[name info] functions
                               goal (:goals info)]
                           (assoc (prove definitions info goal timeout) :function name)))})
        (catch clojure.lang.ExceptionInfo e
          (if (:vc-unsupported (ex-data e))
            {:errors [(assoc (ex-data e) :phase :vc :message (ex-message e))]}
            (throw e)))))))
