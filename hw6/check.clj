;; Проверка спецификаций HW6 на ограниченных областях. Это не доказательство.
;; 1) скомпилированные функции: на всех входах из области, где верно P, проверяется Q;
;; 2) условия корректности из REPORT.md: проверяются на всех состояниях из области,
;;    включая недостижимые, поэтому ловят и неиндуктивный инвариант;
;; 3) контроль самой проверки: для намеренно испорченных условий должен найтись контрпример.
;; Предикаты переписаны на Clojure вручную: изменения в hw6.funny нужно переносить сюда.
(require '[t1.compile :as c]
         '[tfinal.runtime :as rt])

(def source (or (first *command-line-args*) "../hw6/hw6.funny"))
(def unit (c/compile-source (slurp source)))
(when (:errors unit)
  (run! prn (:errors unit))
  (System/exit 1))
(def module (rt/load-bytes unit))
(defn run [f & args] (rt/call module unit f (vec args)))

(def failed (atom false))

(defn check
  "Ищет в `cases` контрпример к `ok?`."
  [title cases ok?]
  (let [n (atom 0)
        bad (some (fn [x] (swap! n inc) (when-not (ok? x) [x])) cases)]
    (cond
      bad (do (reset! failed true) (println "FAIL" title "контрпример:" (first bad)))
      (zero? @n) (do (reset! failed true) (println "FAIL" title "- ни одного случая"))
      :else (println "ok  " title (str "(" @n " случаев)")))))

(defn refute
  "Условие заведомо неверно: проверка обязана найти контрпример."
  [title cases ok?]
  (if-let [x (first (remove ok? cases))]
    (println "ok  " title "- найден контрпример" x)
    (do (reset! failed true) (println "FAIL" title "- контрпример не найден"))))

(defn implies [p q] (or (not p) q))

;; 1. max3
(defn Q-max [a b c m] (and (>= m a) (>= m b) (>= m c) (or (= m a) (= m b) (= m c))))
(defn R-max [a b c m] (and (implies (> c m) (Q-max a b c c)) (implies (<= c m) (Q-max a b c m))))
(defn wp-max [a b c] (and (implies (> b a) (R-max a b c b)) (implies (<= b a) (R-max a b c a))))

(def triples (for [a (range -6 7) b (range -6 7) c (range -6 7)] [a b c]))
(check "max3: P => wp" triples (fn [[a b c]] (wp-max a b c)))
(check "max3: байт-код, Q" (concat triples [[Integer/MIN_VALUE 0 Integer/MAX_VALUE]])
       (fn [[a b c]] (Q-max a b c (first (run "max3" a b c)))))

;; 2. divmod
(defn I-div [a b q r] (and (= a (+ (* q b) r)) (>= r 0) (> b 0)))
(defn Q-div [a b q r] (and (= a (+ (* q b) r)) (<= 0 r) (< r b)))

(def div-inputs (for [a (range 0 60) b (range 1 15)] [a b]))
(def div-states (for [a (range -20 40) b (range -3 10) q (range -5 20) r (range -10 30)] [a b q r]))
(check "divmod: инициализация  P => I[0/q, a/r]" div-inputs (fn [[a b]] (I-div a b 0 a)))
(check "divmod: сохранение     I & r>=b => wp(тело, I)"
       (filter (fn [[a b q r]] (and (I-div a b q r) (>= r b))) div-states)
       (fn [[a b q r]] (I-div a b (inc q) (- r b))))
(check "divmod: выход          I & r<b => Q"
       (filter (fn [[a b q r]] (and (I-div a b q r) (< r b))) div-states)
       (fn [[a b q r]] (Q-div a b q r)))
(check "divmod: вариант r      >= 0 и убывает"
       (filter (fn [[a b q r]] (and (I-div a b q r) (>= r b))) div-states)
       (fn [[_ b _ r]] (and (>= r 0) (< (- r b) r))))
(check "divmod: байт-код, Q" (concat div-inputs [[Integer/MAX_VALUE 65536]])
       (fn [[a b]] (let [[q r] (run "divmod" a b)] (Q-div (long a) (long b) (long q) (long r)))))

;; 3. sumOdd
(defn I-odd [n i s] (and (<= 0 i) (<= i (* 2 n)) (= s (* (quot i 2) (quot i 2)))))
(defn wp-odd [n i s]
  (let [odd-i? (not= (* (quot i 2) 2) i)]
    (and (implies odd-i? (I-odd n (inc i) (+ s i)))
         (implies (not odd-i?) (I-odd n (inc i) s)))))

(def odd-states (for [n (range 0 15) i (range -3 35) s (range 0 230)] [n i s]))
(def odd-loop (filter (fn [[n i s]] (and (I-odd n i s) (< i (* 2 n)))) odd-states))
(check "sumOdd: инициализация  P => I[0/s, 0/i]" (range 0 200) #(I-odd % 0 0))
(check "sumOdd: сохранение     I & i<2n => wp(тело, I)" odd-loop (fn [[n i s]] (wp-odd n i s)))
(check "sumOdd: выход          I & i>=2n => s=n*n"
       (filter (fn [[n i s]] (and (I-odd n i s) (>= i (* 2 n)))) odd-states)
       (fn [[n _ s]] (= s (* n n))))
(check "sumOdd: вариант 2n-i   >= 0 и убывает" odd-loop
       (fn [[n i _]] (and (>= (- (* 2 n) i) 0) (< (- (* 2 n) (inc i)) (- (* 2 n) i)))))
(check "sumOdd: байт-код, Q (с границей 46340)" (concat (range 0 500) [46339 46340])
       (fn [n] (= (long (first (run "sumOdd" n))) (* (long n) n))))

;; 4. gcd. Делители симметричны по знаку, а 0 не делит положительные числа,
;; поэтому квантор по d достаточно проверить на 1..bound.
(def bound 25)
(defn divides? [d n] (zero? (rem n d)))
(defn common-divisors [x y] (set (filter #(and (divides? % x) (divides? % y)) (range 1 (inc (max x y))))))
(def cd (memoize common-divisors))
(defn I-gcd [x y a b] (and (> a 0) (> b 0) (= (cd a b) (cd x y))))
(defn is-gcd? [g x y] (and (> g 0) (divides? g x) (divides? g y) (every? #(<= % g) (cd x y))))

(def pairs (for [x (range 1 (inc bound)) y (range 1 (inc bound))] [x y]))
(def gcd-states (for [[x y] pairs, [a b] pairs :when (I-gcd x y a b)] [x y a b]))
(check "gcd: инициализация     P => I[x/a, y/b]" pairs (fn [[x y]] (I-gcd x y x y)))
(check "gcd: сохранение        I & a!=b => wp(тело, I)"
       (filter (fn [[_ _ a b]] (not= a b)) gcd-states)
       (fn [[x y a b]] (and (implies (> a b) (I-gcd x y (- a b) b))
                            (implies (<= a b) (I-gcd x y a (- b a))))))
(check "gcd: выход             I & a=b => isGcd(a, x, y)"
       (filter (fn [[_ _ a b]] (= a b)) gcd-states)
       (fn [[x y a _]] (is-gcd? a x y)))
(check "gcd: вариант a+b       > 0 и убывает"
       (filter (fn [[_ _ a b]] (not= a b)) gcd-states)
       (fn [[_ _ a b]] (let [[a' b'] (if (> a b) [(- a b) b] [a (- b a)])]
                         (and (> (+ a b) 0) (< (+ a' b') (+ a b))))))
(check "gcd: байт-код, Q" pairs (fn [[x y]] (is-gcd? (first (run "gcd" x y)) x y)))

;; контроль проверки: каждое из этих условий неверно
(refute "max3 без второго if"
        triples (fn [[a b c]] (Q-max a b c (if (> b a) b a))))
(refute "divmod: инвариант без r>=0 не даёт Q на выходе"
        (filter (fn [[a b q r]] (and (= a (+ (* q b) r)) (> b 0) (< r b))) div-states)
        (fn [[a b q r]] (Q-div a b q r)))
(refute "sumOdd: инвариант без i<=2n не даёт Q на выходе"
        (filter (fn [[n i s]] (and (<= 0 i) (= s (* (quot i 2) (quot i 2))) (>= i (* 2 n)))) odd-states)
        (fn [[n _ s]] (= s (* n n))))
(refute "gcd: без условия цикла a!=b ветка else даёт b=0"
        (filter (fn [[_ _ a b]] (= a b)) gcd-states)
        (fn [[x y a b]] (I-gcd x y a (- b a))))

(if @failed
  (do (println "ЕСТЬ ОШИБКИ") (System/exit 1))
  (println "Все проверки прошли."))
(shutdown-agents)
