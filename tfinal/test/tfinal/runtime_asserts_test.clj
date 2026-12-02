(ns tfinal.runtime-asserts-test
  "Бонус: проверки assert/assume во время выполнения (--runtime-asserts)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [t1.compile :as c]
            [tfinal.runtime :as rt]))

(def source
  "pos(x: int) => x > 0;
   small(x: int) => pos(x) and x < 10;
   sorted(a: int[]) => forall (i: int | (0 <= i and i + 1 < length(a)) -> a[i] <= a[i + 1]);

   f(x: int) returns r: int { assume x != 5; r = x; assert r < 100; }
   g(x: int) returns r: int { assert small(x); r = x; }
   h(a: int[]) returns r: int { assert sorted(a); r = 1; }
   guarded(a: int[]) returns r: int { assert length(a) == 0 or a[0] > 0; r = 1; }
   loop(n: int) returns r: int { r = 0; while (r < n) { assert r < 3; r = r + 1; } }")

(defn- build [opts]
  (let [unit (c/compile-source source "funny.Module" opts)]
    (is (nil? (:errors unit)) (pr-str (:errors unit)))
    [unit (let [cls (rt/load-bytes unit)] (fn [f & args] (rt/call cls unit f (vec args))))]))

(deftest without-flag-annotations-do-not-affect-execution
  (doseq [opts [{} {:optimize false}]]
    (let [[unit run] (build opts)]
      (is (= [5] (run "f" 5)))
      (is (= [500] (run "f" 500)))
      (is (= [-1] (run "g" -1)))
      (is (= [1] (run "h" [3 1])))
      (is (= [7] (run "loop" 7)))
      (is (empty? (:warnings unit))))))

(deftest with-flag-violations-throw
  (doseq [opts [{:runtime-asserts true} {:runtime-asserts true :optimize false}]]
    (let [[_ run] (build opts)
          violation (fn [kind line thunk]
                      (try (thunk) (is false "ожидалось AssertionError")
                           (catch AssertionError e
                             (is (str/includes? (.getMessage e) kind) (.getMessage e))
                             (is (str/includes? (.getMessage e) (str "line " line)) (.getMessage e)))))]
      (is (= [4] (run "f" 4)))
      (violation "assume" 5 #(run "f" 5))
      (violation "assert" 5 #(run "f" 500))
      (testing "формулы без кванторов подставляются, в том числе вложенные"
        (is (= [3] (run "g" 3)))
        (violation "assert" 6 #(run "g" -1))
        (violation "assert" 6 #(run "g" 10)))
      (testing "ленивое or защищает чтение массива"
        (is (= [1] (run "guarded" [])))
        (violation "assert" 8 #(run "guarded" [-1])))
      (testing "assert внутри цикла"
        (is (= [3] (run "loop" 3)))
        (violation "assert" 9 #(run "loop" 4))))))

;; кванторы с явными границами

(def quantified-source
  "sorted(a: int[]) => forall (i: int | (0 <= i and i + 1 < length(a)) -> a[i] <= a[i + 1]);
   below(a: int[], v: int) => forall (i: int | 0 <= i -> i < length(a) -> a[i] < v);
   sortedQ(a: int[]) returns r: int { assert sorted(a); r = 1; }
   has(a: int[], x: int) returns r: int { assert exists (k: int | k >= 0 and k < length(a) and a[k] == x); r = 1; }
   distinct(a: int[]) returns r: int {
     assert forall (i: int | 0 <= i and i < length(a) ->
              forall (j: int | i < j and j < length(a) -> a[i] != a[j])); r = 1; }
   capture(a: int[]) returns r: int uses i: int { i = 10; assert below(a, i); r = i; }
   same(a: int[]) returns r: int {
     assert forall (i: int | i >= 0 and i < length(a) -> a[i] > 0) == (length(a) == 0); r = 1; }
   top() returns r: int { assert forall (i: int | i >= 2147483646 and i <= 2147483647 -> i > 0); r = 1; }
   aboveTop() returns r: int { assert forall (i: int | i > 2147483647 and i < 5 -> false); r = 1; }
   belowBottom() returns r: int { assert exists (i: int | i >= 0 and i < -2147483647 - 1 and true); r = 1; }
   flags(x: bool) returns r: int {
     assert forall (b: bool | b or not b);
     assert exists (b: bool | b == x and b); r = 1; }
   inLoop(a: int[]) returns r: int uses n: int {
     n = 0;
     while (n < 3) { assert forall (i: int | 0 <= i and i < n -> i < length(a)); n = n + 1; }
     r = n; }")

(defn- throws-assertion? [thunk]
  (try (thunk) false (catch AssertionError _ true)))

(deftest bounded-quantifiers-are-checked-at-run-time
  (doseq [opts [{:runtime-asserts true} {:runtime-asserts true :optimize false} {:runtime-asserts true :cse true}]]
    (testing (str opts)
      (let [unit (c/compile-source quantified-source "funny.Module" opts)
            _ (is (nil? (:errors unit)) (pr-str (:errors unit)))
            _ (is (empty? (:warnings unit)) (pr-str (:warnings unit)))
            cls (rt/load-bytes unit)
            fails? (fn [f & args] (throws-assertion? #(rt/call cls unit f (vec args))))]
        (testing "случайные массивы: результат совпадает с прямым вычислением предиката"
          (let [rnd (java.util.Random. 11)]
            (dotimes [_ 300]
              (let [a (vec (repeatedly (.nextInt rnd 6) #(.nextInt rnd 6)))
                    x (.nextInt rnd 6)]
                (is (= (not (or (empty? a) (apply <= a))) (fails? "sortedQ" a)) (str "sorted " a))
                (is (= (not (some #{x} a)) (fails? "has" a x)) (str "has " a " " x))
                (is (= (not (or (empty? a) (apply distinct? a))) (fails? "distinct" a)) (str "distinct " a))))))
        (testing "переменная квантора из формулы не захватывает переменную вызывающего"
          (is (not (fails? "capture" [1 9])))
          (is (fails? "capture" [1 10])))
        (testing "квантор как значение bool"
          (is (not (fails? "same" [])))
          (is (not (fails? "same" [1 -1])))
          (is (fails? "same" [1 2])))
        (testing "границы на краях int: без переполнения и зацикливания"
          (is (not (fails? "top")))
          (is (not (fails? "aboveTop")))
          (is (fails? "belowBottom")))
        (testing "квантор по bool - два значения"
          (is (not (fails? "flags" true)))
          (is (fails? "flags" false)))
        (testing "проверка внутри цикла выполняется на каждой итерации"
          (is (not (fails? "inLoop" [1 2])))
          (is (fails? "inLoop" [])))))))

(deftest quantifiers-without-usable-bounds-are-skipped-with-warning
  (doseq [predicate ["forall (i: int | i * i >= 0)"
                     "forall (i: int | i >= 0 -> i > -1)"
                     "exists (i: int | i < 5 and i == 3)"
                     "forall (i: int | i >= 0 or i < 5 -> i > 0)"
                     ;; граница a[0] может бросить исключение там, где предикат до неё не доходит
                     "forall (i: int | length(a) > 0 and i >= 0 and i < a[0] -> i >= 0)"]]
    (let [unit (c/compile-source (str "f(a: int[]) returns r: int { assert " predicate "; r = 1; }")
                                 "funny.Module" {:runtime-asserts true})]
      (is (nil? (:errors unit)))
      (is (= 1 (count (:warnings unit))) (str predicate " " (pr-str (:warnings unit))))
      (is (str/includes? (str (:message (first (:warnings unit)))) "quantifier") predicate)
      (is (= [1] (rt/call (rt/load-bytes unit) unit "f" [[]]))))))

(deftest recursive-formula-is-skipped-with-warning
  (let [unit (c/compile-source "p(n: int) => n == 0 or p(n - 1);\nf(x: int) returns r: int { assert p(x); r = x; }"
                               "funny.Module" {:runtime-asserts true})]
    (is (nil? (:errors unit)))
    (is (str/includes? (:message (first (:warnings unit))) "recursive"))))

(deftest formula-arguments-are-substituted-without-capture
  (let [unit (c/compile-source (str "lt(a: int, b: int) => a < b;\n"
                                    "swapped(b: int, a: int) => lt(b, a);\n"
                                    "f(a: int, b: int) returns r: int { assert swapped(a, b); r = 1; }")
                               "funny.Module" {:runtime-asserts true})
        cls (rt/load-bytes unit)]
    (is (= [1] (rt/call cls unit "f" [1 2])))
    (is (thrown? AssertionError (rt/call cls unit "f" [2 1])))))
