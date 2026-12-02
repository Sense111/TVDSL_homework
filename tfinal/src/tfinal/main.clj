(ns tfinal.main
  "CLI компилятора Funny: compile - выдать .class, run - выдать .class и запустить функцию."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [t1.compile :as compiler]
            [tfinal.llvm :as llvm]
            [tfinal.runtime :as rt]
            [tfinal.tv :as tv]
            [tfinal.vc :as vc])
  (:gen-class))

(def usage
  "Использование:
  funnyc compile <файл.funny> [опции]
  funnyc run <файл.funny> <функция> [аргументы...] [опции]
  funnyc llvm <файл.funny> [опции]     записать LLVM IR в <каталог -o>/module.ll
  funnyc verify <файл.funny> [--overflow] [--timeout <сек>] [--smt-dir <каталог>]
  funnyc validate <файл.funny | пара.edn> [--timeout <сек>] [--smt-dir <каталог>]

Аргументы: int - число (-5), bool - true или false, int[] - список ([1,2,3] или []).

Опции:
  -o <каталог>     куда писать .class (по умолчанию out)
  --class <имя>    имя класса через точку (по умолчанию funny.Module)
  --no-optimize    выключить оптимизации IR
  --cse            включить устранение общих подвыражений
  --runtime-asserts проверять assert/assume при выполнении
  --tuple <вид>    несколько возвратов: array (по умолчанию) или record
  --arrays <вид>   массивы: immutable (ImmutableIntArray, по умолчанию) или raw (int[])

Опции verify (нужен Z3: переменная окружения Z3 или z3 в PATH):
  --overflow       дополнительно доказывать отсутствие переполнения int
  --timeout <сек>  время на одну цель, по умолчанию 10
  --smt-dir <кат.> сохранить SMT-LIB скрипт каждой цели

Коды возврата: 0 - успех, 1 - ошибки компиляции, 2 - неверный вызов, 3 - исключение при выполнении,
4 - verify доказал не всё или validate нашёл неэквивалентные (или непроверенные) блоки.")

(defn- fail! [code message]
  (throw (ex-info message {:exit code})))

(defn- bad-usage! [message]
  (fail! 2 (str message "\n\n" usage)))

(defn- parse-command-line
  "{:positional [...] :options {...}}. Отрицательные числа начинаются с `-`, но являются аргументами."
  [args]
  (loop [[arg & more :as left] args, positional [], options {:out "out" :class "funny.Module" :compiler {}}]
    (if (empty? left)
      {:positional positional :options options}
      (case arg
        ("-o" "--class") (if (empty? more)
                           (bad-usage! (str "После " arg " нужно значение"))
                           (recur (rest more) positional
                                  (assoc options (if (= arg "-o") :out :class) (first more))))
        ("--tuple" "--arrays")
        (let [k (keyword (subs arg 2))
              allowed (if (= :tuple k) #{"array" "record"} #{"immutable" "raw"})]
          (when-not (allowed (first more))
            (bad-usage! (str arg " принимает: " (str/join " или " (sort allowed)))))
          (recur (rest more) positional (assoc-in options [:compiler k] (keyword (first more)))))
        "--overflow" (recur more positional (assoc-in options [:verify :overflow] true))
        "--timeout" (let [seconds (some-> (first more) parse-long)]
                      (when-not (and seconds (pos? seconds))
                        (bad-usage! "--timeout ожидает положительное число секунд"))
                      (recur (rest more) positional (assoc-in options [:verify :timeout] seconds)))
        "--smt-dir" (if (empty? more)
                      (bad-usage! "После --smt-dir нужно значение")
                      (recur (rest more) positional (assoc options :smt-dir (first more))))
        "--no-optimize" (recur more positional (assoc-in options [:compiler :optimize] false))
        "--runtime-asserts" (recur more positional (assoc-in options [:compiler :runtime-asserts] true))
        "--cse" (recur more positional (assoc-in options [:compiler :cse] true))
        (if (and (str/starts-with? arg "-") (not (re-matches #"-\d+" arg)))
          (bad-usage! (str "Неизвестная опция " arg))
          (recur more (conj positional arg) options))))))

(def ^:private class-name-pattern #"[A-Za-z_]\w*(\.[A-Za-z_]\w*)*")

(defn- error-line [path {:keys [line column phase message]}]
  (str path (when line (str ":" line ":" column)) ": " (name (or phase :syntax)) " error: " message))

(defn- read-source [path]
  (let [file (io/file path)]
    (when-not (.isFile file)
      (fail! 2 (str "Файл не найден: " path)))
    (slurp file :encoding "UTF-8")))

(defn- compile! [path {:keys [class compiler]}]
  (when-not (re-matches class-name-pattern class)
    (fail! 2 (str "Недопустимое имя класса: " class)))
  (let [unit (compiler/compile-source (read-source path) class compiler)]
    (when (:errors unit)
      (fail! 1 (str/join "\n" (map #(error-line path %) (:errors unit)))))
    (binding [*out* *err*]
      (doseq [{:keys [line column message]} (:warnings unit)]
        (println (str path ":" line ":" column ": warning: " message))))
    unit))

(defn- write! [unit {:keys [out]}]
  (try (rt/write-output! out unit)
       (catch java.io.IOException e
         (fail! 2 (str "Не удалось записать в " out ": " (.getMessage e))))))

(defn- parse-int [text]
  (try (Integer/parseInt (str/trim text))
       (catch NumberFormatException _
         (fail! 2 (str "Ожидалось 32-битное целое, получено '" text "'")))))

(defn- parse-bool [text]
  (case text
    "true" true
    "false" false
    (fail! 2 (str "Ожидалось true или false, получено '" text "'"))))

(defn- parse-array [text]
  (let [[_ body] (re-matches #"(?s)\s*\[(.*)\]\s*" text)]
    (cond
      (nil? body) (fail! 2 (str "Ожидался массив вида [1,2,3], получено '" text "'"))
      (str/blank? body) []
      :else (mapv parse-int (str/split body #"," -1)))))

(defn- parse-argument [type text]
  (case type
    :int (parse-int text)
    :bool (parse-bool text)
    :int-array (parse-array text)))

(defn- show [value]
  (if (vector? value) (str "[" (str/join "," value) "]") (str value)))

(defn- compile-command [[path & extra] options]
  (when (or (nil? path) (seq extra))
    (bad-usage! "compile ожидает ровно один файл"))
  (doseq [file (write! (compile! path options) options)]
    (println (str file))))

(defn- run-command [[path function & raw] {:keys [out class] :as options}]
  (when-not function
    (bad-usage! "run ожидает файл и имя функции"))
  (let [unit (compile! path options)
        {:keys [params return-names] :as signature} (rt/signature unit function)]
    (when-not signature
      (fail! 2 (str "В модуле нет функции '" function "'")))
    (when-not (= (count params) (count raw))
      (fail! 2 (str "Функция '" function "' ожидает аргументов: " (count params)
                    ", получено: " (count raw))))
    (let [args (mapv parse-argument params raw)]
      (write! unit options)
      (let [cls (rt/load-file! out unit)
            results (try (rt/call cls unit function args)
                         ;; StackOverflowError - Error, а не Exception, поэтому Throwable
                         (catch Throwable e
                           (fail! 3 (str "Исключение при выполнении: " (.getName (.getClass ^Throwable e))
                                         (when-let [m (.getMessage e)] (str ": " m))))))]
        (doseq [[n v] (map vector return-names results)]
          (println (str n " = " (show v))))))))

(defn- show-model [model]
  (str/join ", " (for [[n v] model]
                   (if (map? v)
                     (str n " = массив длины " (:length v) " " (show (:elements v))
                          (when (< (count (:elements v)) (:length v)) "..."))
                     (str n " = " v)))))

(def ^:private verdicts
  {:proved "доказано" :counterexample "КОНТРПРИМЕР" :unknown "НЕ ОПРЕДЕЛЕНО"})

(defn- write-scripts!
  "Сохраняет :script каждого результата в файл NN_<имя>.smt2."
  [dir results title]
  (doseq [[i {:keys [script] :as result}] (map-indexed vector results)
          :when script]
    (let [file (io/file dir (format "%02d_%s.smt2" (inc i) (title result)))]
      (try (io/make-parents file)
           (spit file script)
           (catch java.io.IOException e
             (fail! 2 (str "Не удалось записать " file ": " (.getMessage e))))))))

(defn- verify-command
  "Возвращает код возврата: 0, если доказаны все цели, иначе 4."
  [[path & extra] {:keys [smt-dir] :as options}]
  (when (or (nil? path) (seq extra))
    (bad-usage! "verify ожидает ровно один файл"))
  (let [{:keys [errors results]}
        (try (vc/verify-source (read-source path) (:verify options {}))
             (catch clojure.lang.ExceptionInfo e
               (if (:z3-missing (ex-data e)) (fail! 2 (ex-message e)) (throw e))))]
    (when errors
      (fail! 1 (str/join "\n" (map #(error-line path %) errors))))
    (when smt-dir
      (write-scripts! smt-dir results #(str (:function %) "_line" (:line %))))
    (doseq [{:keys [function label line status model]} results]
      (println (str function ": " label " (строка " line "): " (verdicts status)
                    (when (seq model) (str "  [" (show-model model) "]")))))
    (let [proved (count (filter #(= :proved (:status %)) results))]
      (println (str "Доказано " proved " из " (count results)))
      (if (= proved (count results)) 0 4))))

(def ^:private equivalence
  {:equivalent "эквивалентны (unsat)" :different "РАЗЛИЧАЮТСЯ (sat)"
   :unknown "НЕ ОПРЕДЕЛЕНО" :unsupported "не проверяется (массивы или вызовы)"})

(defn- verdict-line [title {:keys [status model]}]
  (str title ": " (equivalence status) (when (seq model) (str "  [" (show-model model) "]"))))

(defn- validate-pair [path {:keys [verify]}]
  (try (tv/check-file path (select-keys verify [:timeout]))
       (catch RuntimeException e
         (if (:z3-missing (ex-data e))
           (throw e)
           (fail! 2 (str "Не удалось разобрать пару блоков " path ": " (ex-message e)))))))

(defn- validate-command
  "Для .edn проверяет одну пару блоков, для .funny - все изменения оптимизаций в программе.
  Блоки с массивами и вызовами не проверяются и на код возврата не влияют."
  [[path & extra] {:keys [smt-dir verify] :as options}]
  (when (or (nil? path) (seq extra))
    (bad-usage! "validate ожидает ровно один файл"))
  (read-source path)
  (try
    (if (str/ends-with? path ".edn")
      (let [result (validate-pair path options)]
        (when smt-dir (write-scripts! smt-dir [result] (constantly "pair")))
        (println (verdict-line path result))
        (if (= :equivalent (:status result)) 0 4))
      (let [{:keys [errors results]} (tv/validate-source (read-source path)
                                                         (select-keys verify [:timeout]))]
        (when errors
          (fail! 1 (str/join "\n" (map #(error-line path %) errors))))
        (when smt-dir
          (write-scripts! smt-dir results #(str (:function %) "_" (:block %) "_" (:pass %))))
        (doseq [{:keys [function block pass] :as result} results]
          (println (verdict-line (str function " блок " block " " pass) result)))
        (let [checked (remove #(= :unsupported (:status %)) results)
              good (filter #(= :equivalent (:status %)) checked)]
          (println (str "Эквивалентны " (count good) " из " (count checked) " проверенных"
                        "; не проверялось " (- (count results) (count checked))))
          (if (= (count good) (count checked)) 0 4))))
    (catch clojure.lang.ExceptionInfo e
      (if (:z3-missing (ex-data e)) (fail! 2 (ex-message e)) (throw e)))))

(defn- llvm-command
  "LLVM IR для подмножества языка. Опции ABI к этому бэкенду не относятся."
  [[path & extra] {:keys [out compiler]}]
  (when (or (nil? path) (seq extra))
    (bad-usage! "llvm ожидает ровно один файл"))
  (when (some compiler [:tuple :arrays])
    (bad-usage! "--tuple и --arrays относятся только к JVM"))
  (let [{:keys [text errors warnings]} (llvm/compile-source (read-source path) compiler)
        target (io/file out "module.ll")]
    (when errors
      (fail! 1 (str/join "\n" (map #(error-line path %) errors))))
    (binding [*out* *err*]
      (doseq [{:keys [line column message]} warnings]
        (println (str path ":" line ":" column ": warning: " message))))
    (try (io/make-parents target)
         (spit target text)
         (catch java.io.IOException e
           (fail! 2 (str "Не удалось записать " target ": " (.getMessage e)))))
    (println (str target))))

(defn execute
  "Выполняет командную строку, возвращает код возврата (без System/exit)."
  [args]
  (try
    (let [{:keys [positional options]} (parse-command-line args)
          [command & operands] positional]
      (case command
        "compile" (do (compile-command operands options) 0)
        "run" (do (run-command operands options) 0)
        "verify" (verify-command operands options)
        "validate" (validate-command operands options)
        "llvm" (do (llvm-command operands options) 0)
        (bad-usage! (if command (str "Неизвестная команда " command) "Не указана команда"))))
    (catch clojure.lang.ExceptionInfo e
      (if-let [code (:exit (ex-data e))]
        (do (binding [*out* *err*] (println (ex-message e)))
            code)
        (throw e)))))

(defn -main [& args]
  (let [code (execute args)]
    (flush)
    (System/exit code)))
