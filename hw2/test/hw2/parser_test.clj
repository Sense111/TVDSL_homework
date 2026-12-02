(ns hw2.parser-test
  (:require [clojure.test :refer [deftest is testing]]
            [hw2.parser :as parser]))

(defn- without-positions [value]
  (cond
    (map? value) (into {} (map (fn [[key child]] [key (without-positions child)]))
                       (dissoc value :position))
    (vector? value) (mapv without-positions value)
    :else value))

(deftest parser-reports-one-based-token-positions
  (let [result (parser/parse-expression "a +\n")
        error (first (:errors result))]
    (is (= {:line 2 :column 1} (select-keys error [:line :column])))))

(deftest parser-builds-arithmetic-ast-with-precedence
  (let [{:keys [ast errors]} (parser/parse-expression "1 + 2 * 3")]
    (is (empty? errors))
    (is (= {:node :binary :operator :PLUS
            :left {:node :int :value 1}
            :right {:node :binary :operator :STAR
                    :left {:node :int :value 2}
                    :right {:node :int :value 3}}}
           (without-positions ast)))))

(deftest parser-parses-array-reads-and-calls
  (let [{:keys [ast errors]} (parser/parse-expression "f(a[0], length(xs))")]
    (is (empty? errors))
    (is (= {:node :call :name "f"
            :args [{:node :index
                    :target {:node :name :name "a"}
                    :index {:node :int :value 0}}
                   {:node :call :name "length"
                    :args [{:node :name :name "xs"}]}]}
           (without-positions ast)))))

(deftest parser-respects-boolean-precedence-and-implication-associativity
  (let [ast (:ast (parser/parse-expression "not x == 0 and y > 0 or true -> a -> b"))]
    (is (= :IMPLIES (:operator ast)))
    (is (= :IMPLIES (get-in ast [:right :operator])))
    (is (= :OR (get-in ast [:left :operator])))
    (is (= :AND (get-in ast [:left :left :operator])))
    (is (= :NOT (get-in ast [:left :left :left :operator])))
    (is (= :EQEQ (get-in ast [:left :left :left :operand :operator])))))

(deftest parser-builds-function-and-control-flow-ast
  (let [{:keys [ast errors]} (parser/parse
                              "function f(x:int) requires x >= 0 returns r:int ensures r >= 0 uses t:int { t = x + 1; if (t > 1) { r = t; } else r = 0; while (r < 2) invariant r >= 0 { r = r + 1; } assert r >= 0; assume true; }")
        function (first (:functions ast))
        statements (get-in function [:body :statements])]
    (is (empty? errors))
    (is (= "f" (:name function)))
    (is (= "x" (:name (first (:params function)))))
    (is (= "r" (:name (first (:returns function)))))
    (is (some? (:requires function)))
    (is (some? (:ensures function)))
    (is (= "t" (:name (first (:locals function)))))
    (is (= [:assign :if :while :assert :assume] (mapv :node statements)))))

(deftest parser-builds-array-update-and-tuple-call-nodes
  ;; :array-update - это target = set(target, i1, ..., v), а a[i][j] = v - это
  ;; a = set(a, i, set(a[i], j, v)). Индексы лежат в том порядке, как записаны.
  (let [{:keys [ast errors]} (parser/parse
                              "function g(a:int[]) returns x:int, y:int uses b:int[] { b = a; b[0] = 2; b[1][2] = 3; x, y = pair(1); }")
        statements (get-in ast [:functions 0 :body :statements])]
    (is (empty? errors))
    (is (= [:assign :array-update :array-update :tuple-assign] (mapv :node statements)))
    (is (= {:node :array-update :target "b"
            :indices [{:node :int :value 0}]
            :value {:node :int :value 2}}
           (without-positions (nth statements 1))))
    (is (= {:node :array-update :target "b"
            :indices [{:node :int :value 1} {:node :int :value 2}]
            :value {:node :int :value 3}}
           (without-positions (nth statements 2))))
    (is (= ["x" "y"] (:targets (nth statements 3))))
    (is (= :call (get-in statements [3 :value :node])))))

(deftest parser-recovers-from-unclosed-block-at-next-function
  (doseq [[source unclosed-expected]
          [["function bad() returns r:int { r = 1;\nfunction good() returns r:int { r = 2; }" 1]
           ["function bad() returns r:int { { { r = 1;\nfunction good() returns r:int { r = 2; }" 1]
           ["function bad() returns r:int { if (true) { while (true) { r = 1;\nfunction good() returns r:int { r = 2; }" 1]]]
    (let [result (deref (future (parser/parse source)) 1000 ::timeout)]
      (is (not= ::timeout result))
      (when-not (= ::timeout result)
        (let [{:keys [ast errors]} result]
          (is (= ["bad" "good"] (mapv :name (:functions ast))))
          (is (= unclosed-expected (count errors)))
          (is (= "'}'" (:expected (first errors))))
          (is (= :FUNCTION (:found-type (first errors))))
          (is (= 2 (:line (first errors))))
          (is (= 1 (:column (first errors)))))))))

(deftest parser-reports-missing-delimiters-and-extra-tokens
  (let [{:keys [errors]} (parser/parse "function f() returns r:int { r = 1 } junk")
        empty-errors (:errors (parser/parse ""))
        missing-paren (:errors (parser/parse
                                "function f() returns r:int { if (true { r = 1; } }"))
        invalid-operator (:errors (parser/parse "function f() returns r:int { r = 1 + ; }"))
        invalid-not (:errors (parser/parse "function f() returns r:int { r = 1 + not 2; }"))
        missing-return (:errors (parser/parse "function f() returns ensures true {}"))]
    (is (= 2 (count errors)))
    (is (= "';'" (:expected (first errors))))
    (is (= :RBRACE (:found-type (first errors))))
    (is (= :IDENT (:found-type (second errors))))
    (is (= "function declaration" (:expected (first empty-errors))))
    (is (= "')'" (:expected (first missing-paren))))
    (is (= "expression" (:expected (first invalid-operator))))
    (is (= "expression" (:expected (first invalid-not))))
    (is (= "return variable" (:expected (first missing-return))))))

(deftest parser-recovers-at-block-end-without-looping
  (let [{:keys [ast errors]} (parser/parse
                              "function f() returns r:int { r = 1; r = 2 }")
        statements (get-in ast [:functions 0 :body :statements])]
    (is (= 1 (count errors)))
    (is (= 1 (count statements)))
    (is (= :assign (:node (first statements))))))

(deftest parser-recovers-at-end-of-input
  (let [result (deref (future (parser/parse
                               "function f() returns r:int { r = 1; r = 2"))
                       1000 ::timeout)]
    (is (not= ::timeout result))
    (when-not (= ::timeout result)
      (is (= ["';'" "'}'"] (mapv :expected (:errors result))))
      (is (= 1 (count (get-in result [:ast :functions 0 :body :statements])))))))

(deftest parser-recovers-after-invalid-tuple-assignment
  (doseq [[bad-assignment expected]
          [["x, y = 1;" "function call after tuple assignment"]
           ["x[0], y = pair();" "unindexed tuple assignment targets"]]]
    (let [source (str "function f() returns x:int, y:int, r:int { "
                      bad-assignment " r = 2; }")
          bad-fragment (if (= expected "function call after tuple assignment") "1;" "x[0]")
          error-column (+ 1 (.indexOf ^String source bad-assignment)
                          (.indexOf ^String bad-assignment bad-fragment))
          {:keys [ast errors]} (parser/parse source)
          statements (get-in ast [:functions 0 :body :statements])]
      (is (= 1 (count errors)))
      (is (= expected (:expected (first errors))))
      (is (= error-column (:column (first errors))))
      (is (= :assign (:node (last statements))))
      (is (= "r" (:target (last statements)))))))

(deftest parser-accepts-upstream-syntax-without-function-keyword
  (let [bare (parser/parse "f(x: int) returns r: int { r = x; }\ng() returns r: int { r = 1; }")
        with-keyword (parser/parse "function f(x: int) returns r: int { r = x; }\nfunction g() returns r: int { r = 1; }")
        mixed (parser/parse "function f() returns r: int { r = 1; }\ng() returns r: int { r = 2; }")]
    (is (empty? (:errors bare)))
    (is (= ["f" "g"] (mapv :name (:functions (:ast bare)))))
    (is (= (without-positions (:ast bare)) (without-positions (:ast with-keyword))))
    (is (empty? (:errors mixed)))
    (is (= ["f" "g"] (mapv :name (:functions (:ast mixed)))))))

(deftest parser-recovers-at-next-function-without-keyword
  (let [{:keys [ast errors]} (parser/parse "bad() returns r: int { r = 1;\ngood() returns r: int { r = 2; }")]
    (is (= ["bad" "good"] (mapv :name (:functions ast))))
    (is (= 1 (count errors)))
    (is (= {:line 2 :column 1} (select-keys (first errors) [:line :column])))))

(deftest call-at-statement-start-is-not-a-function-header
  (let [{:keys [ast errors]} (parser/parse "f() returns r: int { foo(1); r = 1; }")]
    (is (= ["f"] (mapv :name (:functions ast))))
    (is (= 1 (count errors)))))

(deftest parser-parses-formula-and-quantifier
  (let [{:keys [ast errors]} (parser/parse (str "pos(a: int[]) => forall (k: int | k >= 0 → a[k] > 0);\n"
                                                "f(a: int[]) returns r: int { assert pos(a); r = 1; }"))
        formula (first (:formulas ast))]
    (is (empty? errors) (pr-str errors))
    (is (= ["f"] (mapv :name (:functions ast))))
    (is (= "pos" (:name formula)))
    (is (= {:node :quantifier :quantifier :forall} (select-keys (:body formula) [:node :quantifier])))
    (is (= {:name "k" :type :int} (select-keys (:variable (:body formula)) [:name :type])))
    (is (= :IMPLIES (:operator (:body (:body formula)))))))

(deftest parser-reports-broken-quantifier-and-formula
  (is (seq (:errors (parser/parse "p(a: int) => exists (k: int k > a); f() returns r: int r = 1;"))))
  (is (seq (:errors (parser/parse "p(a: int) => a > 0 f() returns r: int r = 1;")))))

(deftest recovery-skips-whole-block-of-broken-statement
  (testing "ошибка в заголовке if/while: блок пропускается целиком, следующие операторы разбираются"
    (doseq [broken ["if (a > ) { r = 1; r = 2; }"
                    "if a > 0) { r = 1; } else { r = 2; }"
                    "if (a > ) r = 1; else r = 2;"
                    "if (a > ) { r = 1; } else if (a < 0) { r = 2; } else r = 4;"
                    "while (a > 0 { r = 1; { r = 2; } }"
                    "while (a > 0) invariant (a > { r = 1; }"
                    "if (a > 0) r = ; else { r = 2; r = 5; }"]]
      (let [{:keys [ast errors]} (parser/parse (str "f(a: int) returns r: int { " broken " r = 3; }\n"
                                                    "g() returns x: int x = 1;"))]
        (is (= 1 (count errors)) (str broken " " (pr-str (map :message errors))))
        (is (= ["f" "g"] (mapv :name (:functions ast))) broken)
        (is (= ["r"] (mapv :target (:statements (:body (first (:functions ast)))))) broken))))
  (testing "незакрытый пропускаемый блок не поглощает следующую функцию"
    (let [{:keys [ast]} (parser/parse "f() returns r: int { if (r > ) { r = 1; \ng() returns x: int x = 1;")]
      (is (= "g" (:name (last (:functions ast))))))))

(deftest all-lexical-errors-are-reported-without-duplicates
  (testing "обе ошибки, без вторичных синтаксических на тех же местах"
    (let [{:keys [errors ast]} (parser/parse "f() returns r: int { r = @; r = $; r = 3; }\ng() returns x: int { x = 01; }")]
      (is (= [[1 26] [1 33] [2 27]] (mapv (juxt :line :column) (sort-by (juxt :line :column) errors)))
          (pr-str (map :message errors)))
      (is (= ["f" "g"] (mapv :name (:functions ast))))))
  (testing "настоящая синтаксическая ошибка рядом с лексической не теряется"
    (let [{:keys [errors]} (parser/parse "f() returns r: int { r = @; r = ; }")]
      (is (= [[1 26] [1 33]] (mapv (juxt :line :column) errors)) (pr-str (map :message errors)))))
  (testing "мусор в заголовке и на верхнем уровне"
    (doseq [source ["f(a@: int) returns r: int r = 1;" "@ f() returns r: int r = 1;" "f() returns r: int r = 1; #"
                    "f() returns r: int { r = 1 @ 2; }" "@"]]
      (let [{:keys [errors]} (parser/parse source)]
        (is (= 1 (count errors)) (str source " " (pr-str (map :message errors))))))))
