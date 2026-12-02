(ns t1.compile
  "Вход компилятора T1: строка Funny -> t0.pipeline/run (типы hw3) -> IR (hw4.ir) ->
  оптимизации (hw4.opt) -> байт-код. Ошибки возвращаются данными."
  (:require [hw4.ir :as ir]
            [hw4.opt :as opt]
            [t0.pipeline :as pipeline]
            [t1.asserts :as asserts]
            [t1.codegen :as codegen]
            [t1.loader :as loader]))

(def ^:private optimizer-flags [:const-prop :algebra :dce :cse])

(defn- to-ir
  "IR модуля из типизированного AST. Берётся :ast (с узлами :array-update): hw4.ir сам превращает
  a[i] = v в функциональное обновление :aset, поэтому обессахаренное дерево не нужно."
  [ast opts]
  (let [functions (ir/gen-module ast {:asserts (boolean (:runtime-asserts opts))})]
    (if (false? (:optimize opts))
      functions
      (opt/optimize-module functions (select-keys opts optimizer-flags)))))

;; JVM даёт методу 255 слотов под параметры; у конструктора один из них занят this.
;; int, boolean и ссылки занимают по слоту. ASM это не проверяет: класс не загрузился бы.
(def ^:private max-parameter-slots 255)

(defn- parameter-limit-errors [ast {:keys [tuple]}]
  (for [{:keys [name params returns position]} (:functions ast)
        [what n limit] [["parameters" (count params) max-parameter-slots]
                        (when (and (= :record tuple) (< 1 (count returns)))
                          ["return values with --tuple record" (count returns) (dec max-parameter-slots)])]
        :when (and what (> n limit))]
    {:phase :codegen :kind :jvm-parameter-limit
     :line (:line position) :column (:column position)
     :message (str "Function '" name "' has " n " " what "; the JVM allows at most " limit)}))

(defn compile-source
  "Компилирует модуль Funny. `class-name` — имя с точками, по умолчанию \"funny.Module\".
  `opts` (необязательно): {:optimize false} отключает оптимизации целиком; иначе флаги hw4.opt
  (:const-prop :algebra :dce :cse; по умолчанию const-prop, algebra и dce включены, cse выключен).
  {:runtime-asserts true} компилирует assert/assume в проверки, бросающие AssertionError;
  непроверяемые (кванторы, рекурсивные формулы) перечисляются в :warnings.
  {:arrays :raw} и {:tuple :record} - бонусные варианты ABI (см. t1.codegen/default-abi).
  :classes в результате - дополнительные классы {имя-с-точками byte[]}.
  Успех: {:class-name \"funny.Module\" :bytes byte[] :ir [...] :warnings [...]}.
  Ошибка (синтаксис/типы/семантика/кодогенерация): {:errors [{...}]}."
  ([source] (compile-source source "funny.Module" {}))
  ([source class-name] (compile-source source class-name {}))
  ([source class-name opts]
   (let [{:keys [ast errors]} (pipeline/run source)
         errors (if (and ast (empty? errors)) (vec (parameter-limit-errors ast opts)) errors)]
     (cond
       (seq errors) {:errors errors}
       (nil? ast) {:errors [{:phase :syntax :message "Не удалось получить AST"}]}
       :else
       (try
         (let [prepared (if (:runtime-asserts opts) (asserts/prepare ast) {:ast ast :warnings []})
               functions (to-ir (:ast prepared) opts)]
           (let [internal (.replace ^String class-name \. \/)
                 abi (merge codegen/default-abi (select-keys opts (keys codegen/default-abi)))]
             {:class-name class-name
              :warnings (:warnings prepared)
              :ir functions
              :abi abi
              :classes (into {} (map (fn [[n b]] [(.replace ^String n \/ \.) b]))
                             (codegen/record-classes functions internal abi))
              :bytes (codegen/generate functions internal abi)}))
         (catch clojure.lang.ExceptionInfo e
           {:errors [(assoc (ex-data e) :phase :codegen :message (ex-message e))]}))))))

(defn load-module
  "Компилирует и загружает; возвращает {:class Class} или {:errors [...]}. Аргументы как у compile-source."
  ([source] (load-module source "funny.Module" {}))
  ([source class-name] (load-module source class-name {}))
  ([source class-name opts]
   (let [{:keys [bytes errors] :as result} (compile-source source class-name opts)]
     (if errors
       result
       (assoc result :class (loader/define-class class-name bytes (:classes result)))))))
