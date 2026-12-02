(ns tfinal.tv
  "Translation validation: эквивалентность прямолинейных блоков IR до и после оптимизации.
  Значения - 32-битные векторы, то есть арифметика ровно как в JVM (переполнение, MIN/-1).
  Блоки различаются, если при каких-то входных значениях по-разному бросают исключение
  деления на 0 или, не бросая, дают разные значения переменных или разный переход.
  unsat - эквивалентны, sat - модель является контрпримером.
  Поддерживаются :mov :neg :bin и завершающие :jmp :cjmp :ret; блоки с массивами и вызовами
  помечаются :unsupported."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hw4.cfg :as cfg]
            [hw4.ir :as ir]
            [hw4.opt :as opt]
            [t0.pipeline :as pipeline]
            [tfinal.smt :as smt]))

(def ^:private supported #{:mov :neg :bin :jmp :cjmp :ret :label})

(def ^:private bv-op {:add "bvadd" :sub "bvsub" :mul "bvmul" :div "bvsdiv"})
(def ^:private bv-cmp {:lt "bvslt" :le "bvsle" :gt "bvsgt" :ge "bvsge" :eq "="})

(defn- bv [n] (format "#x%08x" (bit-and (long n) 0xffffffff)))

(defn- input-symbol [name] (str "|in " name "|"))

(defn- value [state operand]
  (if (integer? operand)
    (bv operand)
    (get state operand (input-symbol operand))))

(defn- compare-term [c a b]
  (if (= :ne c) ["not" ["=" a b]] [(bv-cmp c) a b]))

(defn- execute
  "Символьное выполнение блока. {:state {переменная терм} :trap терм :labels {метка номер}
  :exit терм - куда уходит управление}. Каждая запись получает своё имя в :defs, иначе термы
  растут экспоненциально."
  [prefix labels instrs]
  (let [label-id #(bv (get labels %))]
    (reduce
     (fn [{:keys [state defs] :as run} [op & args]]
       (let [write (fn [dst term]
                     (let [n (str "|" prefix (count defs) " " dst "|")]
                       (-> run
                           (update :defs conj [n term])
                           (assoc-in [:state dst] n))))]
         (case op
           :label run
           :mov (let [[d a] args] (write d (value state a)))
           :neg (let [[d a] args] (write d ["bvneg" (value state a)]))
           :bin (let [[o d a b] args
                      divisor (value state b)
                      run (if (= :div o)
                            (update run :trap conj ["=" divisor (bv 0)])
                            run)
                      n (str "|" prefix (count defs) " " d "|")]
                  (-> run
                      (update :defs conj [n [(bv-op o) (value state a) divisor]])
                      (assoc-in [:state d] n)))
           :jmp (assoc run :exit (label-id (first args)))
           :cjmp (let [[c a b lt lf] args]
                   (assoc run :exit ["ite" (compare-term c (value state a) (value state b))
                                     (label-id lt) (label-id lf)]))
           :ret (assoc run :exit (bv 0)))))
     {:state {} :defs [] :trap [] :exit (bv -1)}
     instrs)))

(defn- variables [instrs]
  (into (sorted-set)
        (mapcat #(concat (ir/instr-defs %) (ir/instr-uses %)))
        instrs))

(defn- labels-of [instrs]
  (mapcat (fn [[op & args]]
            (case op
              :jmp [(first args)]
              :cjmp (take-last 2 args)
              []))
          instrs))

(defn- any-of [terms]
  (case (count terms)
    0 false
    1 (first terms)
    (into ["or"] terms)))

(defn- script
  [before after live]
  (let [labels (zipmap (distinct (concat (labels-of before) (labels-of after))) (iterate inc 1))
        a (execute "a" labels before)
        b (execute "b" labels after)
        trap-a (any-of (:trap a))
        trap-b (any-of (:trap b))
        differences (concat
                     (for [v live] ["not" ["=" (value (:state a) v) (value (:state b) v)]])
                     [["not" ["=" (:exit a) (:exit b)]]])
        ;; входы - переменные, которые где-то читаются до записи
        terms [(mapv second (concat (:defs a) (:defs b))) (vec differences) trap-a trap-b]
        used (set (filter string? (tree-seq vector? seq terms)))
        inputs (filter #(used (input-symbol %)) (variables (concat before after)))]
    {:inputs inputs
     :text (str "(set-option :produce-models true)\n(set-logic QF_BV)\n"
                (apply str (for [v inputs]
                             (str "(declare-const " (input-symbol v) " (_ BitVec 32))\n")))
                (apply str (for [[n term] (concat (:defs a) (:defs b))]
                             (str "(define-fun " n " () (_ BitVec 32) " (smt/text term) ")\n")))
                "; разное поведение с исключениями или разные результаты без них\n"
                "(assert (or (not (= " (smt/text trap-a) " " (smt/text trap-b) "))\n"
                "            (and (not " (smt/text trap-a) ") "
                (smt/text (any-of (vec differences))) ")))\n")}))

(defn- signed [literal]
  ;; Z3 печатает #xffffffff, а edn это не читает - значения разбираются из текста
  (let [n (Long/parseLong (subs literal 2) 16)]
    (if (>= n 0x80000000) (- n 0x100000000) n)))

(defn- solve [{:keys [text inputs]} timeout]
  (let [out (str/trim (smt/run (str text "(check-sat)\n") timeout))]
    (case out
      "unsat" {:status :equivalent}
      "sat" (let [queried (when (seq inputs)
                            (smt/run (str text "(check-sat)\n(get-value ("
                                          (str/join " " (map input-symbol inputs)) "))\n")
                                     timeout))]
              {:status :different
               :model (into (sorted-map)
                            (for [[_ n literal] (re-seq #"\(\|in ([^|]+)\| (#x[0-9a-f]{8})\)"
                                                        (str queried))]
                              [n (signed literal)]))})
      {:status :unknown :output out})))

(defn check-pair
  "Сравнивает два блока инструкций IR. :live - переменные, значения которых должны совпасть
  после блока; по умолчанию все, что записывает хотя бы один из блоков.
  Результат: {:status :equivalent|:different|:unknown|:unsupported :model :script}."
  ([before after] (check-pair before after {}))
  ([before after {:keys [live timeout] :or {timeout 10}}]
   (if-not (every? (comp supported first) (concat before after))
     {:status :unsupported}
     (let [live (or live (into (sorted-set) (mapcat ir/instr-defs) (concat before after)))
           s (script before after live)]
       (assoc (solve s timeout) :script (str (:text s) "(check-sat)\n"))))))

(defn check-file
  "Пара блоков из EDN-файла {:before [...] :after [...] :live [...]}."
  ([file] (check-file file {}))
  ([file opts]
   (let [{:keys [before after live]} (edn/read-string (slurp file))]
     (check-pair before after (cond-> opts live (assoc :live live))))))

(def passes
  "Проверяемые проходы hw4.opt. self-mov - это удаление mov r,r: если все переменные
  считать живыми, dce-block не может удалить ничего другого."
  (array-map
   "const-prop" opt/const-prop-block
   "algebra" opt/algebra-block
   "self-mov" (fn [instrs]
                (opt/dce-block (vec instrs) (variables instrs) []))))

(defn validate-source
  "Применяет проходы по очереди к каждому базовому блоку неоптимизированного IR программы и
  проверяет каждое изменение. {:errors [...]} или {:results [{:function :block :pass :status ...}]}."
  [source {:keys [timeout] :as opts}]
  (let [{:keys [ast errors]} (pipeline/run source)]
    (if (seq errors)
      {:errors errors}
      {:results
       (vec
        (for [f (ir/gen-module ast)
              :let [g (cfg/build (:code f))]
              id (:order g)
              result (loop [instrs (vec (get-in g [:blocks id :instrs]))
                            [[pass transform] & more] (seq (:passes opts passes))
                            out []]
                       (if-not pass
                         out
                         (let [changed (vec (transform instrs))]
                           (recur changed more
                                  (if (= changed instrs)
                                    out
                                    (conj out (assoc (check-pair instrs changed
                                                                 (if timeout {:timeout timeout} {}))
                                                     :pass pass :before instrs :after changed)))))))]
          (assoc result :function (:name f) :block id)))})))
