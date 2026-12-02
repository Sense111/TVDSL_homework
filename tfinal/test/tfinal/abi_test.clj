(ns tfinal.abi-test
  "Бонусные варианты ABI: record/POJO для нескольких возвратов (--tuple record)
  и голые int[] вместо ImmutableIntArray (--arrays raw)."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [t1.compile :as c]
            [tfinal.programs-test :as programs]
            [tfinal.runtime :as rt])
  (:import (java.lang.reflect Method Modifier)))

(def variants
  (for [tuple [:array :record] arrays [:immutable :raw]] {:tuple tuple :arrays arrays}))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "abi" (into-array java.nio.file.attribute.FileAttribute []))))

(deftest all-ok-programs-give-same-results-in-every-abi
  (doseq [abi variants
          opts [abi (assoc abi :optimize false)]
          [file cases] programs/expected
          :let [unit (c/compile-source (slurp (str "examples/ok/" file ".funny")) "funny.Module" opts)
                _ (is (nil? (:errors unit)) (pr-str file opts (:errors unit)))
                cls (rt/load-bytes unit)]
          [function args result] cases]
    (testing (str file "/" function " " args " " opts)
      (is (= result (rt/call cls unit function args))))))

(def seeded-source
  "two(x: int) returns lo: int, hi: int { lo = x; hi = x + 1; }
   three(a: int[], x: int) returns n: int, b: int[], first: int { n = length(a); b = a; b[0] = x; first = a[0]; }
   both(a: int[], x: int) returns s: int uses p: int, q: int, u: int, b: int[], v: int {
     if (x > 0) { p, q = two(x); s = p * 100 + q; } else { u, b, v = three(a, x); s = u * 100 + b[0] * 10 + v; }
     while (s < 1000) { p, q = two(s); u, b, v = three(a, q); s = s + b[0] + 500; }
   }")

(deftest two-and-three-returns-are-unpacked-by-the-caller
  (doseq [abi variants
          :let [unit (c/compile-source seeded-source "funny.Module" abi)
                _ (is (nil? (:errors unit)) (pr-str (:errors unit)))
                cls (rt/load-bytes unit)]]
    (testing (str abi)
      (is (= [4 5] (rt/call cls unit "two" [4])))
      (is (= [2 [9 2] 1] (rt/call cls unit "three" [[1 2] 9])))
      ;; x=3: s=304 -> цикл: q=305, b[0]=305, s=1109
      (is (= [1109] (rt/call cls unit "both" [[5 6] 3])))
      ;; x=-1: s = 2*100 + -1*10 + 5 = 195 -> q=196, s=891 -> q=892, s=2283
      (is (= [2283] (rt/call cls unit "both" [[5 6] -1]))))))

(deftest record-classes-have-named-public-final-fields
  (let [unit (c/compile-source seeded-source "funny.Module" {:tuple :record})
        cls (rt/load-bytes unit)
        by-name (fn [n] (first (filter #(= n (.getName ^Method %)) (.getDeclaredMethods ^Class cls))))
        result (.getReturnType ^Method (by-name "three"))]
    (is (= #{"funny.Module$twoResult" "funny.Module$threeResult"} (set (keys (:classes unit)))))
    (is (= "funny.Module$threeResult" (.getName result)))
    (is (Modifier/isFinal (.getModifiers result)))
    (is (= [["n" "int"] ["b" "t1.ImmutableIntArray"] ["first" "int"]]
           (for [^java.lang.reflect.Field f (.getDeclaredFields result)]
             (do (is (Modifier/isPublic (.getModifiers f)))
                 (is (Modifier/isFinal (.getModifiers f)))
                 [(.getName f) (.getName (.getType f))]))))
    (testing "функции с одним возвратом не меняются"
      (is (= Integer/TYPE (.getReturnType ^Method (by-name "both")))))))

(deftest raw-arrays-are-plain-jvm-arrays-and-never-mutated
  (let [unit (c/compile-source seeded-source "funny.Module" {:arrays :raw})
        cls (rt/load-bytes unit)
        m (first (filter #(= "three" (.getName ^Method %)) (.getDeclaredMethods ^Class cls)))
        input (int-array [1 2])
        result (.invoke ^Method m nil (object-array [input (int 9)]))]
    (is (= "[I" (.getName ^Class (first (.getParameterTypes ^Method m)))))
    (is (= [1 2] (vec input)) "обновление копирует массив")
    (is (= [9 2] (vec (aget ^objects result 1))))))

(deftest raw-arrays-keep-jvm-exceptions
  (let [unit (c/compile-source (slurp "examples/runtime/faults.funny") "funny.Module" {:arrays :raw})
        cls (rt/load-bytes unit)]
    (doseq [[f args] [["at" [[1 2] 2]] ["put" [[] 0]] ["deadRead" [[]]]]]
      (is (thrown? ArrayIndexOutOfBoundsException (rt/call cls unit f args))))))

(deftest written-output-is-self-contained-in-every-abi
  (doseq [abi variants
          :let [dir (temp-dir)
                unit (c/compile-source seeded-source "demo.M" abi)
                files (rt/write-output! dir unit)]]
    (is (every? #(.isFile ^java.io.File %) files))
    (with-open [loader (java.net.URLClassLoader.
                        (into-array java.net.URL [(.toURL (.toURI ^java.io.File dir))])
                        (ClassLoader/getPlatformClassLoader))]
      (let [cls (Class/forName "demo.M" true loader)
            m (first (filter #(= "two" (.getName ^Method %)) (.getDeclaredMethods cls)))]
        (is (some? (.invoke ^Method m nil (object-array [(int 1)])))
            (str abi))))))
