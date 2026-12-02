(ns tfinal.upstream-test
  "Примеры курса (project/examples из репозитория TVDSL, скопированы без изменений):
  good_* компилируются и проходят верификатор JVM, bad_* отклоняются."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [t1.compile :as c]
            [tfinal.runtime :as rt]))

(def spec-conflicts
  "Пример назван good_*, но пишет в параметр, что запрещено спецификацией языка."
  {"step05/good_while_nested.funny" "read-only"})

(defn- examples []
  (for [^java.io.File f (sort-by str (file-seq (java.io.File. "examples/upstream")))
        :when (str/ends-with? (.getName f) ".funny")]
    [(str (.getName (.getParentFile f)) "/" (.getName f)) f]))

(deftest upstream-examples
  (is (= 42 (count (examples))))
  (doseq [[id f] (examples)]
    (testing id
      (let [r (c/compile-source (slurp f))]
        (cond
          (spec-conflicts id)
          (is (str/includes? (str (:message (first (:errors r)))) (spec-conflicts id)))
          (str/includes? id "/good_")
          (do (is (nil? (:errors r)) (pr-str (:errors r)))
              ;; getDeclaredMethods запускает связывание и проверку байт-кода
              (when-not (:errors r)
                (let [cls (rt/load-bytes r)]
                  (Class/forName (.getName cls) true (.getClassLoader cls))
                  (is (seq (.getDeclaredMethods cls))))))
          :else (is (seq (:errors r))))))))

(deftest upstream-examples-compute-expected-values
  (doseq [[file function args result]
          [["step10/good_invariant_sum" "sum" [5] [10]]
           ["step08/good_length_bounds" "getlast" [[4 5 6]] [6]]
           ["step09/good_requires_ensures" "incpos" [3] [4]]
           ["step13/good_recursion_fact" "fact" [5] [120]]
           ["step14/good_minmax_normalize" "normalize" [[5 1 9 3]] [[1 9 9 3]]]
           ["step12/good_formulas_sorted" "check_sorted" [[1 2 3]] [1]]
           ["step12/good_formulas_sorted" "check_sorted" [[3 2 1]] [0]]]]
    (testing (str file " " function " " args)
      (let [unit (c/compile-source (slurp (str "examples/upstream/" file ".funny")))
            cls (rt/load-bytes unit)]
        (is (= result (rt/call cls unit function args)))))))
