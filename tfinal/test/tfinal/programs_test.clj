(ns tfinal.programs-test
  "Корректные программы (результат сравнивается с эталоном) и отрицательные сценарии.
  Каждая корректная программа проверяется и с оптимизациями, и без них."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [t1.compile :as c]
            [tfinal.runtime :as rt]))

(def expected
  "файл -> [[функция аргументы эталонные-возвраты] ...]"
  {"arithmetic" [["calc" [1 4] [-16]]
                 ["trunc" [7 -2] [-3 1]]
                 ["trunc" [-7 2] [-3 -1]]
                 ["wrap" [] [Integer/MIN_VALUE]]]
   "control_flow" [["max3" [1 9 3] [9]] ["max3" [9 1 3] [9]] ["max3" [1 3 9] [9]]
                   ["collatz" [6] [8]] ["collatz" [1] [0]]
                   ["lazy" [[5] 0] [11]] ["lazy" [[5] 7] [10]] ["lazy" [[-5] 0] [10]]]
   "arrays" [["swapped" [[1 2 3] 0 2] [[3 2 1]]]
             ["copyThenWrite" [[1 2]] [1 101]]
             ["reverse" [[1 2 3 4]] [[4 3 2 1]]]
             ["reverse" [[]] [[]]]]
   "multi_return" [["divmod" [17 5] [3 2]]
                   ["digits" [9875] [29 4]]
                   ["withMax" [[2 9 4]] [[9 9 4] 9]]
                   ["useMixed" [[2 9 4]] [9092]]]
   "recursion" [["fact" [6] [720]] ["fib" [15] [610]]
                ["isEven" [10] [1]] ["isOdd" [10] [0]]
                ["sumFrom" [[1 2 3 4] 0] [10]]]
   "types" [["isEven" [4] [true]] ["isEven" [-3] [false]]
            ["logic" [true false] [false true true]]
            ["negate" [true] [false]]
            ["positiveAt" [[5] 0] [true]] ["positiveAt" [[5] 3] [false]] ["positiveAt" [[-5] 0] [false]]
            ["evens" [[1 2 3 4]] [[1 0 3 0] true 2]]
            ["evens" [[]] [[] false 0]]
            ;; n=4: flag, e=false, o=true, d=true; (flag -> not o) ложно -> 2, плюс 10
            ["parity" [4] [12]]
            ;; n=3: flag=false: импликация истинна -> 1; d=true, e=false -> 11
            ["parity" [3] [11]]]
   "contracts" [["findMax" [[3 11 7]] [11]]
                ["ignored" [5] [5]]]})

(defn- source [dir name] (slurp (str "examples/" dir "/" name ".funny")))

(defn- compiled [dir name opts]
  (let [r (c/compile-source (source dir name) "funny.Module" opts)]
    (is (nil? (:errors r)) (str name " " (pr-str (:errors r))))
    r))

(deftest correct-programs-match-expected-results
  (doseq [[file cases] expected
          opts [{} {:optimize false} {:cse true}]
          :let [unit (compiled "ok" file opts)
                cls (rt/load-bytes unit)]
          [function args result] cases]
    (testing (str file "/" function " " args " " opts)
      (is (= result (rt/call cls unit function args))))))

(deftest every-ok-example-has-expectations
  (is (= (set (keys expected))
         (set (for [^java.io.File f (.listFiles (java.io.File. "examples/ok"))]
                (str/replace (.getName f) ".funny" ""))))))

(def negative
  "файл -> [фаза строка фрагмент-сообщения]"
  {"lexical" [:syntax 2 "Unrecognized input"]
   "syntax_missing_semicolon" [:syntax 3 "Expected ';'"]
   "type_mismatch" [:semantic 2 "expects int operands"]
   "modify_param" [:semantic 2 "read-only"]
   "modify_param_array" [:semantic 2 "read-only"]
   "bad_tuple" [:semantic 3 "target(s) given"]
   "bad_arity" [:semantic 3 "expects 1 argument(s), got 2"]
   "bad_argument_type" [:semantic 3 "must be int, got int[]"]
   "unknown_name" [:semantic 2 "Unknown name 'nope'"]
   "formula_in_condition" [:semantic 4 "only in predicates"]})

(deftest erroneous-programs-are-rejected-with-positions
  (doseq [[file [phase line fragment]] negative]
    (testing file
      (let [{:keys [errors bytes]} (c/compile-source (source "errors" file))
            e (first errors)]
        (is (nil? bytes))
        (is (= [phase line] [(or (:phase e) :syntax) (:line e)]) (pr-str errors))
        (is (str/includes? (str (:message e)) fragment) (str (:message e)))))))

(deftest jvm-runtime-checks
  (doseq [opts [{} {:optimize false}]
          :let [unit (compiled "runtime" "faults" opts)
                cls (rt/load-bytes unit)
                run #(rt/call cls unit %1 %2)]]
    (is (thrown? ArithmeticException (run "div" [1 0])))
    (is (thrown? ArithmeticException (run "deadDiv" [0])))
    (is (thrown? ArrayIndexOutOfBoundsException (run "at" [[1 2] 2])))
    (is (thrown? ArrayIndexOutOfBoundsException (run "at" [[1 2] -1])))
    (is (thrown? ArrayIndexOutOfBoundsException (run "put" [[] 0])))
    (is (thrown? ArrayIndexOutOfBoundsException (run "deadRead" [[]])))
    (is (thrown? StackOverflowError (run "forever" [0])))
    (is (= [Integer/MIN_VALUE] (run "div" [Integer/MIN_VALUE -1])))))
