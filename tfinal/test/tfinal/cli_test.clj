(ns tfinal.cli-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tfinal.main :as main]))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory
            "funnyc" (into-array java.nio.file.attribute.FileAttribute []))))

(defn- cli
  "Запускает CLI в процессе: {:code N :out строка :err строка}."
  [& args]
  (let [out (java.io.StringWriter.)
        err (java.io.StringWriter.)
        code (binding [*out* out *err* err] (main/execute (vec args)))]
    {:code code :out (str out) :err (str err)}))

(def multi "examples/ok/multi_return.funny")
(def faults "examples/runtime/faults.funny")

(deftest compile-writes-self-contained-class-files
  (let [dir (temp-dir)
        r (cli "compile" multi "-o" (str dir) "--class" "demo.Multi")]
    (is (= 0 (:code r)) (:err r))
    (is (.isFile (io/file dir "demo/Multi.class")))
    (is (.isFile (io/file dir "t1/ImmutableIntArray.class")))
    (testing "каталога достаточно: родительский загрузчик не видит классы компилятора"
      (with-open [loader (java.net.URLClassLoader.
                          (into-array java.net.URL [(.toURL (.toURI dir))])
                          (ClassLoader/getPlatformClassLoader))]
        (let [cls (.loadClass loader "demo.Multi")
              m (.getMethod cls "divmod" (into-array Class [Integer/TYPE Integer/TYPE]))]
          (is (= [3 2] (vec (.invoke m nil (object-array [(int 17) (int 5)]))))))))))

(deftest run-prints-named-results
  (let [dir (str (temp-dir))]
    (is (= {:code 0 :out "q = 3\nr = 2\n" :err ""} (cli "run" multi "divmod" "17" "5" "-o" dir)))
    (is (= "b = [9,9,4]\nmx = 9\n" (:out (cli "run" multi "withMax" "[2, 9, 4]" "-o" dir))))
    (testing "отрицательные числа - аргументы, а не флаги"
      (is (= "q = -3\nr = -2\n" (:out (cli "run" multi "divmod" "-17" "5" "-o" dir)))))
    (testing "пустой массив"
      (is (= "r = 0\n" (:out (cli "run" "examples/ok/recursion.funny" "sumFrom" "[]" "0" "-o" dir)))))
    (testing "без оптимизаций результат тот же"
      (is (= "q = 3\nr = 2\n" (:out (cli "run" multi "divmod" "17" "5" "-o" dir "--no-optimize")))))))

(deftest run-reports-jvm-exceptions-with-code-3
  (let [dir (str (temp-dir))]
    (doseq [[args exception] [[["div" "1" "0"] "java.lang.ArithmeticException"]
                              [["at" "[1]" "5"] "java.lang.ArrayIndexOutOfBoundsException"]
                              [["forever" "0"] "java.lang.StackOverflowError"]]]
      (let [r (apply cli "run" faults (concat args ["-o" dir]))]
        (is (= 3 (:code r)))
        (is (str/includes? (:err r) exception) (:err r))))))

(deftest compile-errors-have-code-1-and-write-nothing
  (let [dir (io/file (temp-dir) "never")
        r (cli "compile" "examples/errors/modify_param.funny" "-o" (str dir))]
    (is (= 1 (:code r)))
    (is (str/includes? (:err r) "examples/errors/modify_param.funny:2:5: semantic error: Cannot assign to parameter"))
    (is (not (.exists dir)))))

(deftest usage-errors-have-code-2
  (let [dir (str (temp-dir))]
    (doseq [args [[]
                  ["frobnicate" multi]
                  ["compile"]
                  ["compile" "no-such-file.funny" "-o" dir]
                  ["compile" multi "-o"]
                  ["compile" multi "--bogus"]
                  ["compile" multi "--class" "../Evil" "-o" dir]
                  ["run" multi "-o" dir]
                  ["run" multi "nope" "-o" dir]
                  ["run" multi "divmod" "1" "-o" dir]
                  ["run" multi "divmod" "1" "x" "-o" dir]
                  ["run" multi "divmod" "1" "[2]" "-o" dir]
                  ["run" multi "divmod" "1" "99999999999" "-o" dir]
                  ["run" multi "withMax" "5" "-o" dir]]]
      (let [r (apply cli args)]
        (is (= 2 (:code r)) (pr-str args r))
        (is (seq (:err r)) (pr-str args))))))

(deftest runtime-asserts-flag
  (let [dir (str (temp-dir))
        file "examples/ok/contracts.funny"]
    (is (= {:code 0 :out "r = 5\n" :err ""} (cli "run" file "ignored" "5" "-o" dir)))
    (let [r (cli "run" file "ignored" "5" "-o" dir "--runtime-asserts")]
      (is (= 3 (:code r)))
      (is (str/includes? (:err r) "java.lang.AssertionError: assume violated in ignored") (:err r)))))

(deftest abi-flags
  (let [dir (temp-dir)]
    (is (= {:code 0 :out "q = 3\nr = 2\n" :err ""}
           (cli "run" multi "divmod" "17" "5" "-o" (str dir) "--tuple" "record" "--arrays" "raw")))
    (is (.isFile (io/file dir "funny/Module$divmodResult.class")))
    (is (.isFile (io/file dir "t1/RawArrays.class")))
    (is (= 2 (:code (cli "compile" multi "--tuple" "xml" "-o" (str dir)))))
    (is (= 2 (:code (cli "compile" multi "--arrays"))))))

(deftest bool-arguments-and-results
  (let [dir (str (temp-dir))
        file "examples/ok/types.funny"]
    (is (= "both = false\neither = true\ndiffer = true\n"
           (:out (cli "run" file "logic" "true" "false" "-o" dir))))
    (is (= 2 (:code (cli "run" file "negate" "1" "-o" dir))))))

(deftest verify-command
  (let [dir (temp-dir)
        ok (cli "verify" "examples/vc/good/divmod.funny" "--smt-dir" (str dir))
        bad (cli "verify" "examples/vc/bad/wrong_postcondition.funny")]
    (is (= 0 (:code ok)) (pr-str ok))
    (is (str/includes? (:out ok) "divmod: postcondition"))
    (is (some #(str/ends-with? (.getName ^java.io.File %) ".smt2") (.listFiles dir)))
    (is (= 4 (:code bad)))
    (is (re-find #"КОНТРПРИМЕР  \[a = -?\d+, b = -?\d+\]" (:out bad)) (:out bad))
    (is (= 1 (:code (cli "verify" "examples/errors/type_mismatch.funny"))))
    (is (= 2 (:code (cli "verify" "examples/vc/good/divmod.funny" "--timeout" "x"))))))

(deftest validate-command
  (let [dir (temp-dir)
        ok (cli "validate" "examples/tv/correct/algebra.edn" "--smt-dir" (str dir))
        bad (cli "validate" "examples/tv/broken/div_self.edn")
        whole (cli "validate" "examples/ok/control_flow.funny")]
    (is (= 0 (:code ok)) (pr-str ok))
    (is (.isFile (io/file dir "01_pair.smt2")))
    (is (= 4 (:code bad)))
    (is (str/includes? (:out bad) "[x = 0]") (:out bad))
    (is (= 0 (:code whole)) (pr-str whole))
    (is (str/includes? (:out whole) "Эквивалентны"))
    (is (= 2 (:code (cli "validate" "examples/ok/missing.edn"))))))

(deftest llvm-command
  (let [dir (temp-dir)
        r (cli "llvm" "examples/llvm/subset.funny" "-o" (str dir))]
    (is (= 0 (:code r)) (:err r))
    (is (str/includes? (slurp (io/file dir "module.ll")) "define i32 @fn_fib"))
    (is (= 1 (:code (cli "llvm" multi "-o" (str dir)))))
    (is (= 2 (:code (cli "llvm" "examples/llvm/subset.funny" "--arrays" "raw"))))))
