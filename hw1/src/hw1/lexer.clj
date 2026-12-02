(ns hw1.lexer
  (:require [hw1.automata :as automata]
            [hw1.regex :as regex]))

(def ^:private ascii (set (map char (range 128))))
(def ^:private regex-metacharacters #{\\ \. \^ \$ \| \? \* \+ \( \) \[ \] \{ \}})

(defn- literal-pattern [text]
  (apply str (map (fn [ch]
                    (if (contains? regex-metacharacters ch)
                      (str \\ ch)
                      ch))
                  text)))

(def ^:private keywords
  [["function" :FUNCTION] ["returns" :RETURNS] ["uses" :USES]
   ["requires" :REQUIRES] ["ensures" :ENSURES] ["while" :WHILE]
   ["if" :IF] ["else" :ELSE] ["true" :TRUE] ["false" :FALSE]
   ["assert" :ASSERT] ["assume" :ASSUME] ["invariant" :INVARIANT]
   ["length" :LENGTH] ["int" :INT_TYPE] ["not" :NOT]
   ["and" :AND] ["or" :OR]
   ["forall" :FORALL] ["exists" :EXISTS]])

(def ^:private operators
  [["==" :EQEQ] ["=>" :FARROW] ["!=" :NE] ["<=" :LE] [">=" :GE] ["->" :IMPLIES]
   ["+" :PLUS] ["-" :MINUS] ["*" :STAR] ["/" :SLASH]
   ["<" :LT] [">" :GT] ["=" :EQ] ["," :COMMA] [";" :SEMI] [":" :COLON]
   ["(" :LPAREN] [")" :RPAREN] ["[" :LBRACKET] ["]" :RBRACKET]
   ["{" :LBRACE] ["}" :RBRACE] ["|" :BAR]])

(def ^:private token-specs
  (vec (concat
        [{:token :WS :pattern "[ \\t\\r\\n]+" :skip? true}
         {:token :COMMENT :pattern "//[^\\r\\n]*" :skip? true}
         {:token :INT :pattern "0|[1-9][0-9]*"}]
        (map (fn [[text token]] {:token token :pattern (literal-pattern text)}) keywords)
        [{:token :IDENT :pattern "[A-Za-z_][A-Za-z0-9_]*"}]
        (map (fn [[text token]] {:token token :pattern (literal-pattern text)}) operators))))

(defn compile-lexer
  "Строит и минимизирует объединённый автомат токенов Funny."
  []
  (let [entries (mapv (fn [priority {:keys [token pattern]}]
                        {:token token
                         :priority priority
                         :nfa (automata/compile-nfa (regex/parse pattern))})
                      (range)
                      token-specs)
        nfa (automata/combine-nfas entries)
        dfa (automata/determinize nfa ascii)
        minimized (automata/minimize dfa)]
    (assoc minimized
           :state-counts {:before (count (:transitions dfa))
                          :after (count (:transitions minimized))}
           :skip-types (set (map :token (filter :skip? token-specs))))))

(defn- advance-position [text line column]
  (loop [index 0, line line, column column]
    (if (= index (count text))
      [line column]
      (let [ch (.charAt ^String text index)
            next-ch (when (< (inc index) (count text)) (.charAt ^String text (inc index)))]
        (cond
          (= ch \newline) (recur (inc index) (inc line) 1)
          (= ch \return) (if (= next-ch \newline)
                            (recur (inc index) line (inc column))
                            (recur (inc index) (inc line) 1))
          :else (recur (inc index) line (inc column)))))))

(defn- lexical-error [message source index line column]
  (let [found (when (< index (count source)) (subs source index (inc index)))]
    (throw (ex-info (str message " at line " line ", column " column
                          (when found (str ": " (pr-str found))))
                    {:line line :column column :index index :found found}))))

(defn- match-at
  "Самый длинный токен с позиции `index`: [конец тип] или nil."
  [lexer ^String source index]
  (if (= \→ (.charAt source index))
    ;; `→` из спецификации Funny - синоним `->`; ДКА работает только по ASCII
    [(inc index) :IMPLIES]
    (loop [state (:start lexer), cursor index, last-match nil]
      (if (>= cursor (count source))
        last-match
        (let [ch (.charAt source cursor)
              next-state (when (contains? ascii ch)
                           (get-in lexer [:transitions state ch]))]
          (if (or (nil? next-state) (= next-state (:trap lexer)))
            last-match
            (let [next-cursor (inc cursor)
                  token (get-in lexer [:accepts next-state])]
              (recur next-state next-cursor
                     (if token [next-cursor token] last-match)))))))))

(defn- leading-zero? [^String source end token-type text]
  (and (= token-type :INT) (= text "0") (< end (count source))
       (Character/isDigit (.charAt source (int end)))))

(defn- bad-end
  "Конец ошибочного фрагмента с позиции `index`: число с ведущим нулём целиком
  или подряд идущие символы, с которых не начинается ни один токен."
  [lexer ^String source index]
  (if (match-at lexer source index)
    (or (some (fn [i] (when-not (Character/isDigit (.charAt source (int i))) i))
              (range index (count source)))
        (count source))
    (or (some (fn [i] (when (match-at lexer source i) i))
              (range (inc index) (count source)))
        (count source))))

(defn- scan*
  "Общий цикл. `on-error` получает ex-info лексической ошибки: может бросить его или вернуться,
  тогда на месте ошибочного фрагмента появляется токен :ERROR и разбор продолжается."
  [lexer source on-error]
  (let [source (str source)
        size (count source)
        skip-types (:skip-types lexer)
        error! (fn [message at line column]
                 (try (lexical-error message source at line column)
                      (catch clojure.lang.ExceptionInfo e (on-error e))))
        skip-bad (fn [index line column tokens]
                   (let [end (bad-end lexer source index)
                         text (subs source index end)
                         [next-line next-column] (advance-position text line column)]
                     [end next-line next-column
                      (conj tokens {:type :ERROR :text text :line line :column column})]))]
    (loop [index 0, line 1, column 1, tokens []]
      (if (= index size)
        tokens
        (if-let [match (match-at lexer source index)]
          (let [[end token-type] match
                ;; в комментарии допустим любой символ до конца строки (в т.ч. не-ASCII):
                ;; ДКА останавливается на первом не-ASCII символе, поэтому дочитываем остаток
                end (if (= token-type :COMMENT)
                      (or (some (fn [i] (when (#{\newline \return} (.charAt ^String source (int i))) i))
                                (range end size))
                          size)
                      end)
                text (subs source index end)]
            (if (leading-zero? source end token-type text)
              (do (error! "Invalid leading zero in integer" end line (inc column))
                  (let [[end line column tokens] (skip-bad index line column tokens)]
                    (recur end line column tokens)))
              (let [[next-line next-column] (advance-position text line column)
                    token {:type token-type :text text :line line :column column}]
                (recur end next-line next-column
                       (if (contains? skip-types token-type) tokens (conj tokens token))))))
          (do (error! "Unrecognized input" index line column)
              (let [[end line column tokens] (skip-bad index line column tokens)]
                (recur end line column tokens))))))))

(defn scan
  "Сканирует исходный текст по правилу максимального совпадения и возвращает токены с позициями, кроме пропускаемых.
  На первой лексической ошибке бросает ex-info."
  [lexer source]
  (scan* lexer source (fn [error] (throw error))))

(defn scan-all
  "Как `scan`, но не останавливается на ошибке: {:tokens [...] :errors [...]}. На месте каждого
  ошибочного фрагмента стоит токен :ERROR; в :found записи об ошибке - весь фрагмент."
  [lexer source]
  (let [errors (atom [])
        tokens (scan* lexer source
                      (fn [error]
                        (swap! errors conj (assoc (select-keys (ex-data error) [:line :column :index])
                                                  :message (ex-message error)))))
        ;; токены :ERROR идут в порядке ошибок
        fragments (map :text (filter #(= :ERROR (:type %)) tokens))]
    {:tokens tokens
     :errors (mapv #(assoc %1 :found %2) @errors fragments)}))
