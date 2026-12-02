(ns tfinal.differential-test
  "Случайные программы: байт-код (с оптимизациями и без) должен давать тот же результат
  или то же исключение, что и интерпретатор неоптимизированного IR (hw4.interp)."
  (:require [clojure.test :refer [deftest is]]
            [hw4.interp :as interp]
            [hw4.ir :as ir]
            [t0.pipeline :as pipeline]
            [t1.compile :as c]
            [tfinal.runtime :as rt]))

(defn- pick [^java.util.Random rnd xs] (nth xs (.nextInt rnd (count xs))))

(def int-vars ["x" "y" "r" "s" "t"])

(declare gen-int)

;; индекс и делитель чаще всего допустимы, иначе почти каждый запуск кончался бы исключением
(defn- gen-index [rnd depth]
  (if (< (.nextInt ^java.util.Random rnd 20) 19) (pick rnd ["0" "0" "0" "1"]) (gen-int rnd depth)))

(defn- gen-divisor [rnd depth]
  (if (< (.nextInt ^java.util.Random rnd 10) 9) (pick rnd ["2" "3" "-1" "7"]) (gen-int rnd depth)))

(defn- gen-int [rnd depth]
  (if (or (zero? depth) (< (.nextInt ^java.util.Random rnd 3) 1))
    (pick rnd (into int-vars ["0" "1" "2" "-1" "2147483647" "length(b)"]))
    (case (.nextInt ^java.util.Random rnd 6)
      0 (str "b[" (gen-index rnd (dec depth)) "]")
      1 (str "-" (gen-int rnd (dec depth)))
      2 (str "helper(" (gen-int rnd (dec depth)) ", " (gen-int rnd (dec depth)) ")")
      (let [op (pick rnd ["+" "-" "*" "/"])]
        (str "(" (gen-int rnd (dec depth)) " " op " "
             (if (= "/" op) (gen-divisor rnd (dec depth)) (gen-int rnd (dec depth))) ")")))))

(def bool-vars ["m" "n"])

(defn- gen-cond [rnd depth]
  (if (or (zero? depth) (< (.nextInt ^java.util.Random rnd 2) 1))
    (if (< (.nextInt ^java.util.Random rnd 4) 1)
     (pick rnd (into bool-vars ["true" "false"]))
    (str (gen-int rnd 2) " " (pick rnd ["==" "!=" "<" "<=" ">" ">="]) " " (gen-int rnd 2)))
    (case (.nextInt ^java.util.Random rnd 3)
      0 (str "not (" (gen-cond rnd (dec depth)) ")")
      (str "((" (gen-cond rnd (dec depth)) ") " (pick rnd ["and" "or" "->" "==" "!="]) " (" (gen-cond rnd (dec depth)) "))"))))

(defn- gen-stmt [rnd depth loop-id]
  (case (.nextInt ^java.util.Random rnd (if (zero? depth) 5 7))
    0 (str (pick rnd ["r" "s" "t"]) " = " (gen-int rnd 3) ";")
    1 (str "b[" (gen-index rnd 1) "] = " (gen-int rnd 2) ";")
    2 (str "s, t = pair(" (gen-int rnd 2) ", " (gen-int rnd 2) ");")
    3 (str (pick rnd bool-vars) " = " (gen-cond rnd 2) ";")
    4 (str "m, t = flip(" (gen-cond rnd 1) ", " (gen-int rnd 2) ");")
    5 (str "if (" (gen-cond rnd 2) ") { " (gen-stmt rnd (dec depth) loop-id) " }"
           " else { " (gen-stmt rnd (dec depth) loop-id) " }")
    ;; цикл по собственному счётчику, поэтому всегда конечен
    (let [i (str "i" (swap! loop-id inc))]
      (str i " = 0; while (" i " < " (.nextInt ^java.util.Random rnd 4) ") { "
           (gen-stmt rnd (dec depth) loop-id) " " (gen-stmt rnd (dec depth) loop-id)
           " " i " = " i " + 1; }"))))

(defn- gen-program [seed]
  (let [rnd (java.util.Random. seed)
        loop-id (atom 0)]
    (str "helper(p: int, q: int) returns h: int { if (p < q) h = q - p; else h = p + q; }\n"
         "pair(p: int, q: int) returns u: int, v: int { u = q; v = p; }\n"
         "flip(p: bool, q: int) returns u: bool, v: int { u = not p; if (p) v = q; else v = -q; }\n"
         "main(a: int[], x: int, y: int) returns r: int, s: int, t: int, b: int[], m: bool, n: bool {\n"
         "  b = a; r = 0; s = 1; t = 2; m = false; n = true;\n  "
         (apply str (interpose "\n  " (repeatedly 6 #(gen-stmt rnd 2 loop-id))))
         "\n}\n")))

(def inputs [[[1 2 3] 0 1] [[5 6] -1 7] [[] 2 2] [[0 0 0 0] 2147483647 -2147483648]])

(defn- jvm-outcome [cls unit args]
  (try {:ok (rt/call cls unit "main" args)}
       (catch ArithmeticException _ {:error :div-zero})
       (catch ArrayIndexOutOfBoundsException _ {:error :index})))

(defn- as-ir
  "В IR булевы значения - 0 и 1."
  [outcome]
  (cond-> outcome
    (:ok outcome) (update :ok #(mapv (fn [v] (case v true 1 false 0 v)) %))))

(deftest random-programs-agree-with-ir-interpreter
  (let [stats (atom {:ok 0 :error 0})]
    (doseq [seed (range 300)
            :let [source (gen-program seed)
                  oracle (ir/gen-module (:ast (pipeline/run source)))
                  units (for [opts [{} {:optimize false} {:cse true} {:tuple :record :arrays :raw}]]
                          (c/compile-source source "funny.Module" opts))]]
      (doseq [unit units]
        (is (nil? (:errors unit)) (str "seed " seed " " (pr-str (:errors unit)) "\n" source))
        (when-not (:errors unit)
          (let [cls (rt/load-bytes unit)]
            (doseq [args inputs
                    :let [expected (interp/outcome oracle "main" args)]]
              (swap! stats update (if (:ok expected) :ok :error) inc)
              (is (= expected (as-ir (jvm-outcome cls unit args)))
                  (str "seed " seed " args " args "\n" source)))))))
    ;; генератор должен давать и обычные завершения, и исключения
    (is (every? #(> % 100) (vals @stats)) (pr-str @stats))))
