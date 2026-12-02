(ns tfinal.tv-test
  "Бонус: translation validation оптимизаций IR через SMT. Нужен Z3."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hw4.opt :as opt]
            [tfinal.tv :as tv]))

(defn- files [dir]
  (sort-by str (.listFiles (java.io.File. ^String dir))))

(defn- check [before after] (:status (tv/check-pair before after)))

(deftest demo-pairs
  (is (<= 2 (count (files "examples/tv/correct"))))
  (doseq [f (files "examples/tv/correct")]
    (testing (str f)
      (is (= :equivalent (:status (tv/check-file f))))))
  (is (<= 2 (count (files "examples/tv/broken"))))
  (doseq [f (files "examples/tv/broken")]
    (testing (str f)
      (let [r (tv/check-file f)]
        (is (= :different (:status r)))
        (is (seq (:model r)))
        (is (str/includes? (:script r) "(check-sat)"))))))

(deftest models-are-real-counterexamples
  (is (= {"x" 0} (:model (tv/check-pair [[:bin :div "r" "x" "x"]] [[:mov "r" 1]]))))
  (is (= {"x" 2147483647}
         (:model (tv/check-pair [[:bin :add "t" "x" 1] [:cjmp :gt "t" "x" "L1" "L2"]]
                                [[:bin :add "t" "x" 1] [:jmp "L1"]])))))

(deftest semantics-details
  (testing "арифметика - 32 бита с переполнением, деление как в JVM"
    (is (= :equivalent (check [[:mov "a" 2147483647] [:bin :add "r" "a" 1]]
                              [[:mov "a" 2147483647] [:mov "r" -2147483648]])))
    (is (= :equivalent (check [[:bin :div "r" -2147483648 -1]] [[:mov "r" -2147483648]])))
    (is (= :equivalent (check [[:bin :div "r" -7 2]] [[:mov "r" -3]]))))
  (testing "появившееся исключение - тоже различие"
    (is (= :different (check [[:mov "r" 1]] [[:bin :div "r" "x" "x"]]))))
  (testing "после исключения значения не сравниваются"
    (is (= :equivalent (check [[:bin :div "r" "x" 0] [:mov "s" 1]]
                              [[:bin :div "r" "x" 0] [:mov "s" 2]]))))
  (testing "перепутанные цели перехода"
    (is (= :different (check [[:cjmp :lt "a" "b" "L1" "L2"]] [[:cjmp :lt "a" "b" "L2" "L1"]]))))
  (testing "потерянная запись"
    (is (= :different (check [[:mov "r" "x"] [:mov "s" "x"]] [[:mov "r" "x"]]))))
  (testing "с явным списком живых переменных мёртвые не сравниваются"
    (is (= :equivalent (:status (tv/check-pair [[:mov "r" "x"] [:mov "s" "x"]] [[:mov "r" "x"]]
                                               {:live ["r"]})))))
  (testing "неподдерживаемые инструкции не объявляются эквивалентными"
    (is (= :unsupported (check [[:aget "r" "a" 0]] [[:mov "r" 0]])))))

(def program
  "f(x: int, y: int) returns r: int, s: int uses t: int, b: bool {
     t = x + 0; r = t * 1; r = r; s = y * 0 + (x - x); t = 2 * 3 + t;
     b = r > r; if (b or 1 < 2) s = s + t / 1; else s = 0;
     while (t > t - 0) t = t / y;
   }")

(deftest optimizer-passes-on-real-program-are-validated
  (let [results (:results (tv/validate-source program {}))]
    (is (= #{"algebra" "const-prop" "self-mov"} (set (map :pass results))) (pr-str results))
    (is (every? #(= :equivalent (:status %)) results) (pr-str (remove #(= :equivalent (:status %)) results)))))

(deftest broken-pass-is-caught-on-real-program
  (let [broken (fn [instrs]
                 (mapv (fn [[op o d a b :as i]] (if (and (= :bin op) (= :mul o)) [:mov d a] i)) instrs))
        results (:results (tv/validate-source program {:passes {"broken-mul" broken}}))]
    (is (some #(= :different (:status %)) results))
    (is (every? #(seq (:model %)) (filter #(= :different (:status %)) results)))))
