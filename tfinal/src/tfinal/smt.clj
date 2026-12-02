(ns tfinal.smt
  "SMT-LIB: термы как данные Clojure (строка - символ, число - литерал, вектор - применение),
  печать и запуск Z3. Путь к Z3: переменная окружения Z3, иначе `z3` из PATH."
  (:require [clojure.edn :as edn]
            [clojure.java.shell :as shell]
            [clojure.string :as str]))

(defn text
  "Терм в синтаксисе SMT-LIB."
  [term]
  (cond
    (string? term) term
    (boolean? term) (str term)
    (integer? term) (if (neg? term) (str "(- " (str/replace (str term) "-" "") ")") (str term))
    :else (str "(" (str/join " " (map text term)) ")")))

(defn z3-command []
  (or (System/getenv "Z3") "z3"))

(defn run
  "Выполняет скрипт, возвращает вывод Z3. Если Z3 не запускается, бросает ex-info {:z3-missing true}."
  [script timeout-seconds]
  (let [{:keys [out err]}
        (try (shell/sh (z3-command) "-smt2" (str "-T:" timeout-seconds) "-in" :in script)
             (catch java.io.IOException e
               (throw (ex-info (str "Не удалось запустить Z3 (" (z3-command) "): " (ex-message e)
                                    ". Укажите путь в переменной окружения Z3.")
                               {:z3-missing true}))))]
    (str out err)))

(defn check
  "Проверяет скрипт без (check-sat). Возвращает {:status :unsat|:sat|:unknown :values [...]}.
  `value-terms` - термы, значения которых нужны из модели. Любой вывод, кроме явного
  unsat или sat без ошибок, считается :unknown: ошибка в скрипте не должна выглядеть доказательством."
  [script value-terms timeout-seconds]
  (let [out (run (str script "(check-sat)\n") timeout-seconds)
        lines (str/split-lines (str/trim out))]
    (case lines
      ["unsat"] {:status :unsat}
      ["sat"]
      (if (empty? value-terms)
        {:status :sat :values []}
        (let [with-values (run (str script "(check-sat)\n(get-value ("
                                    (str/join " " (map text value-terms)) "))\n")
                               timeout-seconds)
              [status more] (str/split with-values #"\n" 2)]
          {:status :sat
           :values (if (and (= "sat" status) (not (str/includes? (str more) "(error")))
                     (mapv second (edn/read-string more))
                     [])}))
      {:status :unknown :output (str/trim out)})))

(defn model-int
  "Значение из get-value: число, (- n) или true/false."
  [value]
  (cond
    (and (seq? value) (= '- (first value))) (- (second value))
    :else value))
