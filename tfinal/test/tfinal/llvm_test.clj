(ns tfinal.llvm-test
  "Бонус: бэкенд LLVM IR. Нужен clang: переменная FUNNY_CLANG (можно с аргументами) или clang в PATH."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [t1.compile :as c]
            [tfinal.llvm :as llvm]
            [tfinal.runtime :as rt]))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "llvm" (into-array java.nio.file.attribute.FileAttribute []))))

(defn- build
  "Funny -> LLVM IR -> исполняемый файл. Возвращает функцию запуска."
  [source opts]
  (let [{:keys [text errors]} (llvm/compile-source source opts)
        _ (is (nil? errors) (pr-str errors))
        dir (temp-dir)
        ll (io/file dir "module.ll")
        binary (io/file dir "module")]
    (spit ll text)
    (let [command (concat (str/split (or (System/getenv "FUNNY_CLANG") "clang") #"\s+")
                          [(str ll) "-O1" "-o" (str binary)])
          {:keys [exit err]} (apply shell/sh command)]
      (is (= 0 exit) err))
    (fn [function & args]
      (apply shell/sh (str binary) function (map str args)))))

(def cases
  [["calc" [1 4]] ["calc" [2147483647 2147483647]]
   ["quot" [7 -2]] ["quot" [-7 2]] ["quot" [-2147483648 -1]] ["quot" [-2147483648 1]]
   ["wrap" [2147483647]] ["wrap" [-2147483648]]
   ["gcd" [1071 462]] ["collatz" [27]] ["fib" [20]]
   ["both" [true false]] ["both" [true true]]
   ["main" [7]] ["checked" [-5]]])

(defn- jvm-output
  "Вывод в формате funnyc run: строки `имя = значение`."
  [unit cls function args]
  (str/join (map (fn [n v] (str n " = " v "\n"))
                 (:return-names (rt/signature unit function))
                 (rt/call cls unit function (vec args)))))

(deftest native-results-match-jvm
  (let [source (slurp "examples/llvm/subset.funny")]
    (doseq [opts [{} {:optimize false}]
            :let [unit (c/compile-source source "funny.Module" opts)
                  cls (rt/load-bytes unit)
                  native (build source opts)]
            [function args] cases]
      (testing (str function " " args " " opts)
        (is (= {:exit 0 :out (jvm-output unit cls function args) :err ""}
               (apply native function args)))))))

(deftest native-traps-and-usage-errors
  (let [source (slurp "examples/llvm/subset.funny")
        native (build source {})
        checked (build source {:runtime-asserts true})]
    (let [r (native "quot" 1 0)]
      (is (= 3 (:exit r)))
      (is (str/includes? (:err r) "ArithmeticException")))
    (let [r (checked "checked" -5)]
      (is (= 3 (:exit r)))
      (is (str/includes? (:err r) "assert violated in checked at line")))
    (is (= 0 (:exit (checked "checked" 5))))
    (is (= 2 (:exit (native "nope"))))
    (is (= 2 (:exit (native "calc" 1))))
    (is (= 2 (:exit (native "calc" 1 "x"))))
    (is (= 2 (:exit (native "calc" 1 "99999999999"))))
    (is (= 2 (:exit (native "both" 1 0))))))

(deftest unsupported-subset-is-rejected
  (doseq [source ["f(a: int[]) returns r: int r = 1;"
                  "f() returns a: int, b: int { a = 1; b = 2; }"
                  "f(x: int) returns r: int uses a: int[] { r = x; a = a; }"]]
    (let [{:keys [text errors]} (llvm/compile-source source {})]
      (is (nil? text))
      (is (str/includes? (:message (first errors)) "LLVM backend does not support") (pr-str errors)))))

(def int-vars ["x" "y" "r" "s" "t"])

(defn- pick [^java.util.Random rnd xs] (nth xs (.nextInt rnd (count xs))))

(defn- gen-int [^java.util.Random rnd depth]
  (if (or (zero? depth) (< (.nextInt rnd 3) 1))
    (pick rnd (into int-vars ["0" "1" "2" "-1" "2147483647"]))
    (case (.nextInt rnd 3)
      0 (str "-" (gen-int rnd (dec depth)))
      1 (str "(" (gen-int rnd (dec depth)) " / " (pick rnd ["2" "-1" "7" "-3" "y"]) ")")
      (str "(" (gen-int rnd (dec depth)) " " (pick rnd ["+" "-" "*"]) " " (gen-int rnd (dec depth)) ")"))))

(defn- gen-cond [rnd depth]
  (str "(" (gen-int rnd depth) " " (pick rnd ["==" "!=" "<" "<=" ">" ">="]) " " (gen-int rnd depth)
       ") " (pick rnd ["and" "or" "->"]) " not (" (gen-int rnd 1) " > " (gen-int rnd 1) ")"))

(defn- gen-stmt [^java.util.Random rnd depth loop-id]
  (case (.nextInt rnd (if (zero? depth) 1 3))
    0 (str (pick rnd ["r" "s" "t"]) " = " (gen-int rnd 3) ";")
    1 (str "if (" (gen-cond rnd 2) ") { " (gen-stmt rnd (dec depth) loop-id) " } else { "
           (gen-stmt rnd (dec depth) loop-id) " }")
    (let [i (str "i" (swap! loop-id inc))]
      (str i " = 0; while (" i " < " (.nextInt rnd 4) ") { " (gen-stmt rnd (dec depth) loop-id)
           " " i " = " i " + 1; }"))))

(deftest random-programs-agree-with-jvm
  (let [loop-id (atom 0)
        source (str/join "\n" (for [seed (range 60)
                                    :let [rnd (java.util.Random. seed)]]
                                (str "p" seed "(x: int, y: int) returns r: int uses s: int, t: int {\n r = 0; s = 1; t = 2; "
                                     (str/join " " (repeatedly 5 #(gen-stmt rnd 2 loop-id)))
                                     " r = r + s * 31 + t * 961; }")))
        unit (c/compile-source source)
        cls (rt/load-bytes unit)
        native (build source {})
        outcomes (atom {0 0 3 0})]
    (doseq [seed (range 60), args [[0 1] [-1 7] [2147483647 -2147483648] [5 0]]
            :let [function (str "p" seed)
                  expected (try {:exit 0 :out (jvm-output unit cls function args)}
                                (catch ArithmeticException _ {:exit 3 :out ""}))]]
      (swap! outcomes update (:exit expected) inc)
      (is (= expected (select-keys (apply native function args) [:exit :out]))
          (str function " " args)))
    (is (every? pos? (vals @outcomes)) (pr-str @outcomes))))
