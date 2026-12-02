(ns hw2.parser
  (:require [hw1.lexer :as lexer]))

(def ^:private eof-token {:type :EOF :text ""})
(defonce ^:private compiled-lexer (delay (lexer/compile-lexer)))

(defn- source-end-position [source]
  (loop [index 0, line 1, column 1]
    (if (= index (count source))
      {:line line :column column}
      (let [ch (.charAt ^String source index)
            next-ch (when (< (inc index) (count source)) (.charAt ^String source (inc index)))]
        (cond
          (= ch \newline) (recur (inc index) (inc line) 1)
          (= ch \return) (if (= next-ch \newline)
                            (recur (inc index) line (inc column))
                            (recur (inc index) (inc line) 1))
          :else (recur (inc index) line (inc column)))))))

(defn- context [tokens end-position]
  {:tokens (vec tokens) :end-position end-position :index (atom 0)})

(defn- current-token [ctx]
  (or (get (:tokens ctx) @(:index ctx))
      (merge eof-token (:end-position ctx))))

(defn- advance! [ctx]
  (let [token (current-token ctx)]
    (when-not (= :EOF (:type token))
      (swap! (:index ctx) inc))
    token))

(defn- match! [ctx type]
  (when (= type (:type (current-token ctx)))
    (advance! ctx)))

(defn- parse-error! [ctx expected]
  (let [{:keys [type text line column]} (current-token ctx)
        found (if (= type :EOF) "end of input" (str (:text (current-token ctx)) " (" (name type) ")"))]
    (throw (ex-info (str "Expected " expected ", found " found
                         " at line " line ", column " column)
                    {:line line :column column :expected expected
                     :found (when-not (= type :EOF) text) :found-type type}))))

(defn- located-error! [position expected found found-type]
  (let [{:keys [line column]} position]
    (throw (ex-info (str "Expected " expected ", found " found
                         " at line " line ", column " column)
                    {:line line :column column :expected expected
                     :found found :found-type found-type}))))

(defn- expect! [ctx type description]
  (or (match! ctx type) (parse-error! ctx description)))

(defn- node [tag position fields]
  (merge {:node tag :position (select-keys position [:line :column])} fields))

(defn- parse-type!
  "int | int[] | array<int> | bool. `array` и `bool` - не ключевые слова: они значимы только здесь."
  [ctx]
  (let [{:keys [type text]} (current-token ctx)]
    (cond
      (and (= :IDENT type) (= "bool" text)) (do (advance! ctx) :bool)
      (and (= :IDENT type) (= "array" text))
      (do (advance! ctx)
          (expect! ctx :LT "'<'")
          (expect! ctx :INT_TYPE "type 'int'")
          (expect! ctx :GT "'>'")
          :int-array)
      :else (do (expect! ctx :INT_TYPE "type 'int'")
                (if (match! ctx :LBRACKET)
                  (do (expect! ctx :RBRACKET "']'") :int-array)
                  :int)))))

(defn- parse-tokens-expression [ctx]
  (letfn [(parse-arguments []
            (expect! ctx :LPAREN "'('")
            (if (match! ctx :RPAREN)
              []
              (loop [args [(parse-implication)]]
                (if (match! ctx :COMMA)
                  (recur (conj args (parse-implication)))
                  (do (expect! ctx :RPAREN "')'") args)))))
          (parse-postfix [base]
            (if-let [bracket (match! ctx :LBRACKET)]
              (let [index (parse-implication)]
                (expect! ctx :RBRACKET "']'")
                (recur (node :index bracket {:target base :index index})))
              base))
          (parse-quantifier []
            (let [token (advance! ctx)]
              (expect! ctx :LPAREN "'('")
              (let [name-token (expect! ctx :IDENT "quantified variable")
                    _ (expect! ctx :COLON "':'")
                    type (parse-type! ctx)
                    _ (expect! ctx :BAR "'|'")
                    body (parse-implication)]
                (expect! ctx :RPAREN "')'")
                (node :quantifier token
                      {:quantifier (if (= :FORALL (:type token)) :forall :exists)
                       :variable {:name (:text name-token) :type type
                                  :position (select-keys name-token [:line :column])}
                       :body body}))))
          (parse-primary []
            (let [{:keys [type text] :as token} (current-token ctx)]
              (case type
                :INT (do (advance! ctx)
                         (node :int token {:value (bigint text)}))
                :TRUE (do (advance! ctx) (node :bool token {:value true}))
                :FALSE (do (advance! ctx) (node :bool token {:value false}))
                (:FORALL :EXISTS) (parse-quantifier)
                :LPAREN (do
                          (advance! ctx)
                          (let [expression (parse-implication)]
                            (expect! ctx :RPAREN "')'")
                            expression))
                :IDENT (do
                         (advance! ctx)
                         (parse-postfix
                          (if (= :LPAREN (:type (current-token ctx)))
                            (node :call token {:name text :args (parse-arguments)})
                            (node :name token {:name text}))))
                :LENGTH (do
                          (advance! ctx)
                          (parse-postfix
                           (if (= :LPAREN (:type (current-token ctx)))
                             (node :call token {:name text :args (parse-arguments)})
                             (node :name token {:name text}))))
                (parse-error! ctx "expression"))))
          (parse-unary []
            (if-let [operator (match! ctx :MINUS)]
              (node :unary operator
                    {:operator (:type operator) :operand (parse-unary)})
              (parse-primary)))
          (parse-multiplicative []
            (loop [left (parse-unary)]
              (if (contains? #{:STAR :SLASH} (:type (current-token ctx)))
                (let [operator (advance! ctx)
                      right (parse-unary)]
                  (recur (node :binary operator
                               {:operator (:type operator) :left left :right right})))
                left)))
          (parse-additive []
            (loop [left (parse-multiplicative)]
              (if (contains? #{:PLUS :MINUS} (:type (current-token ctx)))
                (let [operator (advance! ctx)
                      right (parse-multiplicative)]
                  (recur (node :binary operator
                               {:operator (:type operator) :left left :right right})))
                left)))
          (parse-comparison []
            (let [left (parse-additive)]
              (if (contains? #{:EQEQ :NE :LE :GE :LT :GT} (:type (current-token ctx)))
                (let [operator (advance! ctx)
                      right (parse-additive)]
                  (node :binary operator
                        {:operator (:type operator) :left left :right right}))
                left)))
          (parse-not []
            (if-let [operator (match! ctx :NOT)]
              (node :unary operator {:operator :NOT :operand (parse-not)})
              (parse-comparison)))
          (parse-and []
            (loop [left (parse-not)]
              (if-let [operator (match! ctx :AND)]
                (recur (node :binary operator
                             {:operator :AND :left left :right (parse-not)}))
                left)))
          (parse-or []
            (loop [left (parse-and)]
              (if-let [operator (match! ctx :OR)]
                (recur (node :binary operator
                             {:operator :OR :left left :right (parse-and)}))
                left)))
          (parse-implication []
            (let [left (parse-or)]
              (if-let [operator (match! ctx :IMPLIES)]
                (node :binary operator
                      {:operator :IMPLIES :left left :right (parse-implication)})
                left)))]
    (parse-implication)))

(defn parse-expression
  "Разбирает одно выражение Funny и возвращает его AST или ошибку с позицией."
  [source]
  (try
    (let [source (str source)
          tokens (lexer/scan @compiled-lexer source)
          ctx (context tokens (source-end-position source))
          ast (parse-tokens-expression ctx)]
      (when-not (= :EOF (:type (current-token ctx)))
        (parse-error! ctx "end of expression"))
      {:ast ast :errors []})
    (catch clojure.lang.ExceptionInfo error
      (let [data (ex-data error)]
        {:ast nil
         :errors [(merge {:message (.getMessage error)}
                         (select-keys data [:line :column :expected :found :found-type]))]}))))

(defn- error-map [error]
  (merge {:message (.getMessage error)}
         (select-keys (ex-data error) [:line :column :expected :found :found-type])))

(defn- record-error! [ctx error]
  ;; на месте токена :ERROR уже есть лексическая ошибка, вторая о том же не нужна
  (when-not (= :ERROR (:found-type (ex-data error)))
    (swap! (:errors ctx) conj (error-map error))))

;; Заголовок функции без `function` выглядит как `имя ( ... ) requires|returns`,
;; заголовок формулы - как `имя ( ... ) =>`.
;; Вызов в начале оператора так выглядеть не может, поэтому по `)` и следующему
;; ключевому слову начало функции отличается от обычного кода.
(defn- bare-function-start? [ctx]
  (let [tokens (:tokens ctx) i @(:index ctx)]
    (boolean
     (and (= :IDENT (:type (get tokens i)))
          (= :LPAREN (:type (get tokens (inc i))))
          (loop [j (+ i 2), depth 1]
            (when-let [t (get tokens j)]
              (case (:type t)
                :LPAREN (recur (inc j) (inc depth))
                :RPAREN (if (= depth 1)
                          (contains? #{:REQUIRES :RETURNS :FARROW} (:type (get tokens (inc j))))
                          (recur (inc j) (dec depth)))
                (recur (inc j) depth))))))))

(defn- function-start? [ctx]
  (or (= :FUNCTION (:type (current-token ctx)))
      (bare-function-start? ctx)))

;; Пропускает сломанный оператор целиком: до `;` вне фигурных скобок или до конца его блока,
;; вместе с веткой `else`. `;` и `}` внутри блока не граница: иначе `}` этого блока закрыла бы
;; внешний, и одна ошибка превращалась бы в каскад ложных. Непарная `}` принадлежит внешнему блоку.
(defn- recover-statement! [ctx before]
  (loop [depth 0]
    (let [type (:type (current-token ctx))]
      (cond
        (or (= :EOF type) (function-start? ctx)) nil
        (and (= :RBRACE type) (zero? depth)) nil
        :else
        (let [depth' (case type :LBRACE (inc depth) :RBRACE (dec depth) depth)
              statement-end? (and (zero? depth') (contains? #{:SEMI :RBRACE} type))]
          (advance! ctx)
          (cond
            (not statement-end?) (recur depth')
            (match! ctx :ELSE) (recur 0)
            :else nil)))))
  (when (and (= before @(:index ctx))
             (not (contains? #{:EOF :RBRACE :FUNCTION} (:type (current-token ctx)))))
    (advance! ctx)))

(defn- recover-function! [ctx before]
  (when (= before @(:index ctx))
    (advance! ctx))
  (loop []
    (when-not (or (= :EOF (:type (current-token ctx))) (function-start? ctx))
      (advance! ctx)
      (recur))))

(defn- parse-program-tokens [ctx]
  (letfn [(parse-type [] (parse-type! ctx))
          (parse-variable []
            (let [name-token (expect! ctx :IDENT "identifier")]
              (expect! ctx :COLON "':'")
              {:name (:text name-token) :type (parse-type)
               :position (select-keys name-token [:line :column])}))
          (parse-local []
            (let [name-token (expect! ctx :IDENT "identifier")]
              (if (match! ctx :COLON)
                {:name (:text name-token) :type (parse-type)
                 :position (select-keys name-token [:line :column])}
                {:name (:text name-token) :type nil
                 :position (select-keys name-token [:line :column])})))
          (parse-comma-list [parse-one closing-type]
            (if (= closing-type (:type (current-token ctx)))
              []
              (loop [items [(parse-one)]]
                (if (match! ctx :COMMA)
                  (recur (conj items (parse-one)))
                  items))))
          (parse-block [open-token]
            (loop [statements []]
              (case (if (function-start? ctx) :FUNCTION (:type (current-token ctx)))
                :RBRACE (do (advance! ctx)
                            (node :block open-token {:statements statements}))
                :EOF (do (record-error! ctx
                                        (try (parse-error! ctx "'}'")
                                             (catch clojure.lang.ExceptionInfo error error)))
                         (node :block open-token {:statements statements}))
                ;; Встретили `function` внутри блока - значит, `}` забыли. Ошибку
                ;; пишем один раз, вложенные блоки закрываем молча, а сам токен
                ;; не трогаем: пусть его разберёт верхний уровень.
                :FUNCTION (do (when-not (= @(:index ctx) @(:unwound-at ctx))
                                (reset! (:unwound-at ctx) @(:index ctx))
                                (record-error! ctx
                                               (try (parse-error! ctx "'}'")
                                                    (catch clojure.lang.ExceptionInfo error error))))
                              (node :block open-token {:statements statements}))
                (let [before @(:index ctx)
                      result (try {:statement (parse-statement)}
                                  (catch clojure.lang.ExceptionInfo error {:error error}))]
                  (if-let [error (:error result)]
                    (do
                      (record-error! ctx error)
                      (recover-statement! ctx before)
                      (recur statements))
                    (recur (conj statements (:statement result))))))))
          (parse-lvalue []
            (let [name-token (expect! ctx :IDENT "assignment target")
                  base (node :name name-token {:name (:text name-token)})]
              (loop [indices []]
                (if-let [bracket (match! ctx :LBRACKET)]
                  (let [index (parse-tokens-expression ctx)]
                    (expect! ctx :RBRACKET "']'")
                    (recur (conj indices index)))
                  {:name (:text name-token) :base base :indices indices :token name-token}))))
          (parse-assignment []
            (let [targets (loop [targets [(parse-lvalue)]]
                            (if (match! ctx :COMMA)
                              (recur (conj targets (parse-lvalue)))
                              targets))
                  equals (expect! ctx :EQ "'='")
                  value (parse-tokens-expression ctx)]
              (cond
                (> (count targets) 1)
                (do
                  (when-let [target (first (filter #(seq (:indices %)) targets))]
                    (located-error! (:token target)
                                    "unindexed tuple assignment targets"
                                    "indexed assignment target" :IDENT))
                  (when-not (= :call (:node value))
                    (located-error! (:position value)
                                    "function call after tuple assignment"
                                    (str (name (:node value)) " expression")
                                    (case (:node value)
                                      :int :INT
                                      :bool (if (:value value) :TRUE :FALSE)
                                      :name :IDENT
                                      :binary (:operator value)
                                      :unary (:operator value)
                                      :call :IDENT
                                      nil)))
                  (expect! ctx :SEMI "';'")
                  (node :tuple-assign equals
                        {:targets (mapv :name targets)
                         :target-positions (mapv #(select-keys (:token %) [:line :column]) targets)
                         :value value}))

                (seq (:indices (first targets)))
                (do
                  (expect! ctx :SEMI "';'")
                  (node :array-update (:token (first targets))
                        {:target (:name (first targets))
                         :indices (:indices (first targets)) :value value}))

                :else
                (do
                  (expect! ctx :SEMI "';'")
                  (node :assign (:token (first targets))
                        {:target (:name (first targets)) :value value})))))
          (parse-if []
            (let [if-token (advance! ctx)]
              (expect! ctx :LPAREN "'('")
              (let [condition (parse-tokens-expression ctx)]
                (expect! ctx :RPAREN "')'")
                (let [then-branch (parse-statement)
                      else-branch (when (match! ctx :ELSE) (parse-statement))]
                  (cond-> (node :if if-token {:condition condition :then then-branch})
                    else-branch (assoc :else else-branch))))))
          (parse-while []
            (let [while-token (advance! ctx)]
              (expect! ctx :LPAREN "'('")
              (let [condition (parse-tokens-expression ctx)]
                (expect! ctx :RPAREN "')'")
                (let [invariant (when (match! ctx :INVARIANT)
                                  (parse-tokens-expression ctx))
                      body (parse-statement)]
                  (cond-> (node :while while-token {:condition condition :body body})
                    invariant (assoc :invariant invariant))))))
          (parse-statement []
            (case (:type (current-token ctx))
              :LBRACE (parse-block (advance! ctx))
              :IF (parse-if)
              :WHILE (parse-while)
              :ASSERT (let [token (advance! ctx)
                            predicate (parse-tokens-expression ctx)]
                        (expect! ctx :SEMI "';'")
                        (node :assert token {:predicate predicate}))
              :ASSUME (let [token (advance! ctx)
                            predicate (parse-tokens-expression ctx)]
                        (expect! ctx :SEMI "';'")
                        (node :assume token {:predicate predicate}))
              :IDENT (parse-assignment)
              (parse-error! ctx "statement")))
          (parse-function []
            (let [function-token (or (match! ctx :FUNCTION) (current-token ctx))
                  name-token (expect! ctx :IDENT "function name")]
              (expect! ctx :LPAREN "'('")
              (let [params (parse-comma-list parse-variable :RPAREN)]
                (expect! ctx :RPAREN "')'")
                (if (match! ctx :FARROW)
                 (let [body (parse-tokens-expression ctx)]
                   (expect! ctx :SEMI "';'")
                   (node :formula function-token
                         {:name (:text name-token) :params params :body body}))
                (let [requires (when (match! ctx :REQUIRES)
                                 (parse-tokens-expression ctx))]
                  (expect! ctx :RETURNS "'returns'")
                  (let [returns (let [values (parse-comma-list parse-variable :ENSURES)]
                                  (when (empty? values)
                                    (parse-error! ctx "return variable"))
                                  values)
                        ensures (when (match! ctx :ENSURES)
                                  (parse-tokens-expression ctx))
                        locals (when (match! ctx :USES)
                                 (loop [items [(parse-local)]]
                                   (if (match! ctx :COMMA)
                                     (recur (conj items (parse-local)))
                                     items)))
                        body (parse-statement)]
                    (cond-> (node :function function-token
                                  {:name (:text name-token)
                                   :params params :returns returns :body body})
                      requires (assoc :requires requires)
                      ensures (assoc :ensures ensures)
                      locals (assoc :locals locals))))))))
          (module-node [position items]
            (let [{formulas true functions false} (group-by #(= :formula (:node %)) items)]
              (node :module position
                    (cond-> {:functions (vec functions)}
                      formulas (assoc :formulas (vec formulas))))))
          (parse-module []
            (loop [functions []]
              (case (if (bare-function-start? ctx) :FUNCTION (:type (current-token ctx)))
                :EOF (if (and (empty? functions) (empty? (:tokens ctx)))
                       (do (record-error! ctx
                                          (try (parse-error! ctx "function declaration")
                                               (catch clojure.lang.ExceptionInfo error error)))
                           (module-node (current-token ctx) functions))
                       (module-node (or (first (:tokens ctx)) (current-token ctx)) functions))
                :FUNCTION
                (let [before @(:index ctx)
                      result (try {:function (parse-function)}
                                  (catch clojure.lang.ExceptionInfo error {:error error}))]
                  (if-let [error (:error result)]
                    (do (record-error! ctx error)
                        (recover-function! ctx before)
                        (recur functions))
                    (recur (conj functions (:function result)))))
                (let [before @(:index ctx)
                      error (try (parse-error! ctx "function declaration")
                                 (catch clojure.lang.ExceptionInfo error error))]
                  (record-error! ctx error)
                  (when (= before @(:index ctx)) (advance! ctx))
                  (recur functions)))))]
    (parse-module)))

(defn parse
  "Разбирает программу Funny в AST модуля и собирает синтаксические ошибки, после которых возможно восстановление."
  [source]
  (let [source (str source)]
    (try
      (let [{:keys [tokens errors]} (lexer/scan-all @compiled-lexer source)
            ctx (assoc (context tokens (source-end-position source))
                       :errors (atom []) :unwound-at (atom -1))
            ast (parse-program-tokens ctx)]
        {:ast ast
         :errors (vec (sort-by (juxt :line :column)
                               (concat (map #(select-keys % [:message :line :column :found]) errors)
                                       @(:errors ctx))))})
      (catch clojure.lang.ExceptionInfo error
        {:ast nil :errors [(error-map error)]}))))
