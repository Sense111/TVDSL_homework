(ns tfinal.llvm
  "Альтернативный бэкенд: IR (hw4) -> текстовый LLVM IR.
  Подмножество: int и bool, арифметика, присваивания, if/while, вызовы с одним результатом.
  Массивы и многозначные возвраты отклоняются.

  ABI и отличия от JVM (подробно в REPORT.md): функция f -> `define i32 @fn_f(i32, ...)`,
  bool - i32 со значениями 0/1; переменные - alloca (в регистры их переводит mem2reg в clang).
  Сгенерированный @main запускает функцию по имени: ./prog <функция> [аргументы]."
  (:require [clojure.string :as str]
            [hw4.ir :as ir]
            [t1.compile :as compiler]))

(def ^:private bin-op {:add "add" :sub "sub" :mul "mul"})
(def ^:private cmp-op {:eq "eq" :ne "ne" :lt "slt" :le "sle" :gt "sgt" :ge "sge"})

(defn- unsupported
  "Причина, по которой функция не входит в подмножество, или nil."
  [{:keys [name returns var-types code]}]
  (let [reason (cond
                 (some #{:int-array} (vals var-types)) "arrays"
                 (< 1 (count returns)) "multiple return values"
                 (some (fn [[op dsts]] (and (= :call op) (< 1 (count dsts)))) code)
                 "tuple assignments")]
    (when reason
      {:phase :codegen :message (str "LLVM backend does not support " reason " (function '" name "')")})))

;; строковые константы

(defn- escape [^String s]
  (apply str (for [b (.getBytes s "UTF-8")
                   :let [c (bit-and (int b) 0xff)]]
               (if (and (<= 32 c 126) (not= c 34) (not= c 92))
                 (str (char c))
                 (format "\\%02X" c)))))

(defn- intern!
  "Имя глобальной константы со строкой `s` (с нулём на конце)."
  [strings s]
  (or (get @strings s)
      (let [n (str "@.str" (count @strings))]
        (swap! strings assoc s n)
        n)))

(defn- constants [strings]
  (str/join (for [[s n] (sort-by val strings)]
              (str n " = private constant [" (inc (alength (.getBytes ^String s "UTF-8")))
                   " x i8] c\"" (escape s) "\\00\"\n"))))

;; функции

(defn- slot [name] (str "%\"v." name "\""))

(defn- function-text [strings {:keys [name params returns var-types code]}]
  (let [lines (atom [])
        counter (atom 0)
        emit (fn [& parts] (swap! lines conj (str "  " (apply str parts))))
        label (fn [l] (swap! lines conj (str l ":")))
        register (fn [] (str "%r" (swap! counter inc)))
        load (fn [operand]
               (if (integer? operand)
                 (str operand)
                 (let [r (register)]
                   (emit r " = load i32, ptr " (slot operand))
                   r)))
        store (fn [value dst] (emit "store i32 " value ", ptr " (slot dst)))
        compute (fn [dst & parts]
                  (let [r (register)]
                    (apply emit r " = " parts)
                    (store r dst)))]
    (doseq [v (sort (keys var-types))]
      (emit (slot v) " = alloca i32")
      (store 0 v))
    (doseq [[i p] (map-indexed vector params)]
      (store (str "%a" i) p))
    ;; `open?` - не завершён ли текущий блок: каждый блок LLVM обязан кончаться переходом
    (loop [[[op & args :as instr] & more] code, open? true]
      (when instr
        (if (= :label op)
          (do (when open? (emit "br label %" (first args)))
              (label (first args))
              (recur more true))
          (do
            (when-not open? (label (str "dead" (swap! counter inc))))
            (case op
              :mov (let [[d a] args] (store (load a) d))
              :neg (let [[d a] args] (compute d "sub i32 0, " (load a)))
              :bin (let [[o d a b] args
                         a (load a)
                         b (load b)]
                     (if (= :div o)
                       (compute d "call i32 @funny_div(i32 " a ", i32 " b ")")
                       (compute d (bin-op o) " i32 " a ", " b)))
              :call (let [[[d] callee as] args
                          values (mapv load as)]
                      (compute d "call i32 @fn_" callee "("
                               (str/join ", " (map #(str "i32 " %) values)) ")"))
              :jmp (emit "br label %" (first args))
              :cjmp (let [[c a b lt lf] args
                          a (load a)
                          b (load b)
                          r (register)]
                      (emit r " = icmp " (cmp-op c) " i32 " a ", " b)
                      (emit "br i1 " r ", label %" lt ", label %" lf))
              :ret (emit "ret i32 " (load (first returns)))
              :trap (let [[kind line] args]
                      (emit "call void @funny_trap(ptr "
                            (intern! strings (str "java.lang.AssertionError: " (clojure.core/name kind)
                                                  " violated in " name " at line " line))
                            ")")
                      (emit "unreachable")))
            (recur more (not (ir/terminator? instr)))))))
    (str "define i32 @fn_" name "("
         (str/join ", " (map #(str "i32 %a" %) (range (count params)))) ") {\n"
         "entry:\n" (str/join "\n" @lines) "\n}\n")))

;; запуск из командной строки

(defn- dispatch-branch
  "Блок @main для одной функции: проверка числа аргументов, разбор, вызов, печать."
  [strings i {:keys [name params returns var-types]}]
  (let [branch (str "f" i)
        args (for [[j p] (map-indexed vector params)
                   :let [parser (if (= :bool (var-types p)) "funny_bool" "funny_int")]]
               [(str "  %" branch ".p" j " = getelementptr ptr, ptr %argv, i64 " (+ j 2) "\n"
                     "  %" branch ".s" j " = load ptr, ptr %" branch ".p" j "\n"
                     "  %" branch ".a" j " = call i32 @" parser "(ptr %" branch ".s" j ")\n")
                (str "i32 %" branch ".a" j)])
        result (first returns)
        printed (if (= :bool (var-types result))
                  (str "  %" branch ".c = icmp ne i32 %" branch ".r, 0\n"
                       "  %" branch ".w = select i1 %" branch ".c, ptr " (intern! strings "true")
                       ", ptr " (intern! strings "false") "\n"
                       "  call i32 (ptr, ...) @printf(ptr " (intern! strings (str result " = %s\n"))
                       ", ptr %" branch ".w)\n")
                  (str "  call i32 (ptr, ...) @printf(ptr " (intern! strings (str result " = %d\n"))
                       ", i32 %" branch ".r)\n"))]
    (str "  %" branch ".cmp = call i32 @strcmp(ptr %command, ptr " (intern! strings name) ")\n"
         "  %" branch ".is = icmp eq i32 %" branch ".cmp, 0\n"
         "  br i1 %" branch ".is, label %" branch ".count, label %" branch ".next\n"
         branch ".count:\n"
         "  %" branch ".ok = icmp eq i32 %argc, " (+ 2 (count params)) "\n"
         "  br i1 %" branch ".ok, label %" branch ".run, label %usage\n"
         branch ".run:\n"
         (str/join (map first args))
         "  %" branch ".r = call i32 @fn_" name "(" (str/join ", " (map second args)) ")\n"
         printed
         "  ret i32 0\n"
         branch ".next:\n")))

(defn- main-text [strings functions]
  (str "define i32 @main(i32 %argc, ptr %argv) {\n"
       "entry:\n"
       "  %enough = icmp sge i32 %argc, 2\n"
       "  br i1 %enough, label %dispatch, label %usage\n"
       "dispatch:\n"
       "  %command.p = getelementptr ptr, ptr %argv, i64 1\n"
       "  %command = load ptr, ptr %command.p\n"
       (str/join (map-indexed #(dispatch-branch strings %1 %2) functions))
       "  br label %usage\n"
       "usage:\n"
       "  call void @funny_usage()\n"
       "  unreachable\n"
       "}\n"))

(defn- runtime-text
  "Вспомогательные функции: исключения (код 3), деление как в JVM, разбор аргументов (код 2)."
  [strings]
  (let [message (intern! strings "usage: <function> [arguments]; int: 32-bit number, bool: true|false")
        zero (intern! strings "java.lang.ArithmeticException: / by zero")
        yes (intern! strings "true")
        no (intern! strings "false")]
    (str "declare i32 @printf(ptr, ...)
declare i32 @dprintf(i32, ptr, ...)
declare i32 @strcmp(ptr, ptr)
declare i64 @strtoll(ptr, ptr, i32)
declare void @exit(i32)

define void @funny_fail(ptr %message, i32 %code) {
  call i32 (i32, ptr, ...) @dprintf(i32 2, ptr " (intern! strings "%s\n") ", ptr %message)
  call void @exit(i32 %code)
  unreachable
}

define void @funny_trap(ptr %message) {
  call void @funny_fail(ptr %message, i32 3)
  unreachable
}

define void @funny_usage() {
  call void @funny_fail(ptr " message ", i32 2)
  unreachable
}

; sdiv в LLVM не определён для b = 0 и MIN / -1
define i32 @funny_div(i32 %a, i32 %b) {
entry:
  %is.zero = icmp eq i32 %b, 0
  br i1 %is.zero, label %zero, label %nonzero
zero:
  call void @funny_trap(ptr " zero ")
  unreachable
nonzero:
  %is.minus = icmp eq i32 %b, -1
  br i1 %is.minus, label %minus, label %plain
minus:
  %negated = sub i32 0, %a
  ret i32 %negated
plain:
  %q = sdiv i32 %a, %b
  ret i32 %q
}

define i32 @funny_int(ptr %text) {
entry:
  %end = alloca ptr
  %value = call i64 @strtoll(ptr %text, ptr %end, i32 10)
  %stop = load ptr, ptr %end
  %consumed = icmp ne ptr %stop, %text
  %last = load i8, ptr %stop
  %whole = icmp eq i8 %last, 0
  %low = icmp sge i64 %value, -2147483648
  %high = icmp sle i64 %value, 2147483647
  %a = and i1 %consumed, %whole
  %b = and i1 %low, %high
  %ok = and i1 %a, %b
  br i1 %ok, label %good, label %bad
good:
  %narrow = trunc i64 %value to i32
  ret i32 %narrow
bad:
  call void @funny_usage()
  unreachable
}

define i32 @funny_bool(ptr %text) {
entry:
  %t = call i32 @strcmp(ptr %text, ptr " yes ")
  %is.true = icmp eq i32 %t, 0
  br i1 %is.true, label %yes, label %other
yes:
  ret i32 1
other:
  %f = call i32 @strcmp(ptr %text, ptr " no ")
  %is.false = icmp eq i32 %f, 0
  br i1 %is.false, label %no, label %bad
no:
  ret i32 0
bad:
  call void @funny_usage()
  unreachable
}
")))

(defn generate
  "Текст модуля LLVM для функций IR из поддерживаемого подмножества."
  [functions]
  (let [strings (atom {})
        runtime (runtime-text strings)
        bodies (mapv #(function-text strings %) functions)
        main (main-text strings functions)]
    (str (constants @strings) "\n" runtime "\n" (str/join "\n" bodies) "\n" main)))

(defn compile-source
  "Фронтенд, IR и оптимизации - те же, что для JVM (опции t1.compile/compile-source).
  {:text \"...\" :warnings [...]} или {:errors [...]}."
  [source opts]
  (let [{:keys [ir errors warnings]} (compiler/compile-source source "funny.Module" opts)]
    (cond
      errors {:errors errors}
      (some unsupported ir) {:errors (vec (keep unsupported ir))}
      :else {:text (generate ir) :warnings warnings})))
