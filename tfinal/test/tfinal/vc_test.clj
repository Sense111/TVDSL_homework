(ns tfinal.vc-test
  "Бонус: условия корректности и Z3. Нужен Z3: переменная Z3 или z3 в PATH."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tfinal.vc :as vc]))

(defn- verify
  ([source] (verify source {}))
  ([source opts] (let [r (vc/verify-source source opts)]
                   (is (nil? (:errors r)) (pr-str (:errors r)))
                   (:results r))))

(defn- failed [results] (remove #(= :proved (:status %)) results))

(defn- proved? [source] (let [r (verify source)] (and (seq r) (empty? (failed r)))))

(defn- refuted
  "Метки целей с контрпримером."
  [source]
  (set (map :label (filter #(= :counterexample (:status %)) (verify source)))))

(defn- files [dir]
  (sort-by str (filter #(str/ends-with? (str %) ".funny") (.listFiles (java.io.File. ^String dir)))))

(deftest correct-examples-are-proved
  (is (<= 3 (count (files "examples/vc/good"))))
  (doseq [f (files "examples/vc/good")]
    (testing (str f)
      (let [results (verify (slurp f))]
        (is (seq results))
        (is (empty? (failed results)) (pr-str (failed results)))))))

(def bad-expectations
  {"wrong_postcondition.funny" "postcondition"
   "wrong_invariant.funny" "invariant is preserved"
   "off_by_one.funny" "array index is in bounds"
   "call_precondition.funny" "precondition of 'inv'"})

(deftest wrong-annotations-have-counterexamples
  (is (= (set (keys bad-expectations)) (set (map #(.getName ^java.io.File %) (files "examples/vc/bad")))))
  (doseq [f (files "examples/vc/bad")
          :let [label (bad-expectations (.getName ^java.io.File f))
                hits (filter #(and (= :counterexample (:status %)) (= label (:label %)))
                             (verify (slurp f)))]]
    (testing (str f)
      (is (seq hits))
      (is (every? #(seq (:model %)) hits) (pr-str hits)))))

(deftest counterexample-is-a-real-one
  (let [[r] (filter #(= :counterexample (:status %))
                    (verify "f(a: int, b: int) returns r: int ensures r >= b { r = a; }"))
        model (into {} (:model r))]
    (is (< (model "a") (model "b")) (pr-str model))))

;; генератор не должен доказывать ложное
(deftest soundness-cases
  (testing "после цикла изменяемые переменные известны только из инварианта"
    (is (= #{"postcondition"}
           (refuted "f() returns r: int ensures r == 0 { r = 0; while (r < 5) r = r + 1; }"))))
  (testing "неизменяемые в цикле сохраняют значения"
    (is (proved? "f(n: int) returns r: int ensures r == 7 uses i: int { r = 7; i = 0; while (i < n) i = i + 1; }")))
  (testing "инвариант должен выполняться на входе"
    (is (contains? (refuted "f() returns r: int { r = 1; while (r < 5) invariant r == 0 r = r + 1; }")
                   "invariant holds on entry")))
  (testing "после вызова известно только постусловие"
    (is (= #{"postcondition"}
           (refuted "g(x: int) returns y: int ensures y > x { y = x + 1; }
                     f() returns r: int ensures r == 1 { r = g(0); }"))))
  (testing "два вызова дают независимые значения"
    (is (= #{"postcondition"}
           (refuted "g() returns y: int ensures true { y = 1; }
                     f() returns r: int ensures r == 0 uses a: int, b: int { a = g(); b = g(); r = a - b; }"))))
  (testing "кортеж с одинаковыми аргументами и целями"
    (is (proved? "sw(a: int, b: int) returns x: int, y: int ensures x == b and y == a { x = b; y = a; }
                  f() returns r: int ensures r == 21 uses a: int, b: int { a = 1; b = 2; a, b = sw(a, b); r = a * 10 + b; }")))
  (testing "assume ограничивает только то, что после него"
    (is (contains? (refuted "f(x: int) returns r: int { assert x > 0; assume x > 0; r = x; }") "assert"))
    (is (proved? "f(x: int) returns r: int ensures true { assume x > 0; assert x > 0; r = x; }")))
  (testing "assume внутри ветки не действует на другую"
    (is (= #{"postcondition"}
           (refuted "f(x: int) returns r: int ensures r > 0 { if (x > 5) { assume false; r = 0; } else r = x; }"))))
  (testing "ленивое and защищает чтение, обратный порядок - нет"
    (is (proved? "f(a: int[], i: int) returns r: int ensures true { r = 0; if (i >= 0 and i < length(a) and a[i] > 0) r = 1; }"))
    (is (contains? (refuted "f(a: int[], i: int) returns r: int { r = 0; if (a[i] > 0 and i >= 0 and i < length(a)) r = 1; }")
                   "array index is in bounds")))
  (testing "precondition вызова под ленивым or проверяется только когда вызов выполняется"
    (is (proved? "pos(x: int) requires x > 0 returns r: int ensures true { r = x; }
                  f(x: int) returns r: int ensures true { r = 0; if (x <= 0 or pos(x) > 0) r = 1; }")))
  (testing "деление усекается к нулю, как в JVM"
    (is (proved? "f() returns r: int ensures r == -3 { r = -7 / 2; }"))
    (is (proved? "f() returns r: int ensures r == -3 { r = 7 / -2; }"))
    (is (proved? "f() returns r: int ensures r == 3 { r = -7 / -2; }"))
    (is (contains? (refuted "f(x: int) returns r: int { r = 1 / x; }") "divisor is not zero")))
  (testing "связанная переменная не захватывает переменные программы"
    (is (= #{"postcondition"}
           (refuted "gt(x: int) => exists (k: int | k > x);
                     all(x: int) => forall (m: int | m > x);
                     f(k: int) returns r: int ensures gt(k) and all(r) { r = k; }"))))
  (testing "чтение неинициализированной переменной не даёт знаний о ней"
    (is (= #{"postcondition"} (refuted "f() returns r: int ensures r == 0 uses t: int { r = t; t = 0; }"))))
  (testing "имена, совпадающие с зарезервированными в SMT-LIB"
    (is (proved? "select(store: int, div: int) returns let: int ensures let == store + div { let = store + div; }")))
  (testing "bool в контрактах и вызовах"
    (is (proved? "g(x: bool) returns y: bool ensures y != x { y = not x; }
                  f(b: bool) returns r: bool ensures r == b uses t: bool { t = g(b); r = g(t); }"))))

(deftest range-assumptions-never-make-proofs-vacuous
  ;; без :overflow арифметика математическая, и вычисленное значение может выйти за диапазон int:
  ;; допущение о диапазоне стало бы противоречием, из которого следует что угодно
  (testing "результат вызова"
    (is (contains? (refuted "g(x: int) returns y: int ensures y > x { y = x + 1; }
                             f() returns r: int { r = g(2147483647); assert 1 == 2; }")
                   "assert")))
  (testing "переменная после цикла"
    (is (contains? (refuted "f() returns r: int uses i: int { r = 2147483647; i = 0;
                               while (i < 1) invariant r == 2147483647 + i and i <= 1 { r = r + 1; i = i + 1; }
                               assert 1 == 2; }")
                   "assert")))
  (testing "элемент массива"
    (is (contains? (refuted "f(a: int[]) requires length(a) > 0 returns r: int uses b: int[], m: int
                             { m = 2147483647; b = a; b[0] = m + 1; r = b[0]; assert 1 == 2; }")
                   "assert")))
  (testing "длина массива из контракта"
    (is (contains? (refuted "g(a: int[]) returns b: int[] ensures length(b) == length(a) + 1 { assume false; b = a; }
                             f(a: int[]) requires length(a) == 2147483647 returns r: int uses c: int[]
                             { c = g(a); r = 0; assert 1 == 2; }")
                   "assert"))))

(deftest overflow-obligations-are-optional
  (let [source "inc(x: int) requires x >= 0 returns y: int ensures y > x { y = x + 1; }"]
    (is (proved? source))
    (let [bad (failed (verify source {:overflow true}))]
      (is (= ["no int overflow"] (map :label bad)))
      (is (= 2147483647 (get (into {} (:model (first bad))) "x"))))
    (is (empty? (failed (verify (str "inc(x: int) requires 0 <= x and x < 100 returns y: int ensures y > x "
                                     "{ y = x + 1; }") {:overflow true}))))
    (testing "элементы массива в диапазоне int"
      (is (empty? (failed (verify "f(a: int[]) requires length(a) > 0 returns r: int ensures true { r = a[0] / 2 + 1; }"
                                  {:overflow true})))))))

(deftest unsupported-constructs-are-reported
  (is (str/includes? (:message (first (:errors (vc/verify-source
                                                "g() returns r: int r = 1; f() returns r: int ensures r == g() r = 1;"
                                                {}))))
                     "function calls in predicates"))
  (testing "противоречивая рекурсивная формула не позволяет доказать ложное"
    (let [r (vc/verify-source "p() => not p(); f() returns r: int ensures r == 1 { r = 0; }" {})]
      (is (nil? (:results r)))
      (is (str/includes? (:message (first (:errors r))) "recursive formulas")))))

(def omitted "postcondition (ensures is omitted, so it is false)")

(deftest omitted-ensures-is-false
  (testing "funny.md: без ensures постусловие ложно"
    (is (= #{omitted} (refuted "f() returns r: int r = 1;"))))
  (testing "явное ensures true проверку проходит"
    (is (empty? (failed (verify "f() returns r: int ensures true r = 1;")))))
  (testing "недостижимый конец функции: частичная корректность доказывает и false"
    (is (proved? "f() returns r: int { r = 0; while (true) r = r + 1; }"))
    (is (empty? (failed (verify "f(x: int) requires false returns r: int r = x;")))))
  (testing "вызывающий код не получает false в посылки"
    (let [results (verify "g() returns y: int y = 1;
                           f() returns r: int ensures true { r = g(); assert 1 == 2; }")]
      (is (= #{["g" omitted] ["f" "assert"]}
             (set (map (juxt :function :label) (failed results))))))))
