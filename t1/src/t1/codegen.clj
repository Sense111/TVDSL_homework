(ns t1.codegen
  "Кодогенерация T1: IR (TAC из hw4.ir, возможно оптимизированный hw4.opt) -> JVM-байт-код через ASM
  (ClassWriter + COMPUTE_FRAMES). Конвейер: AST -> hw4.ir/gen-module -> hw4.opt/optimize-module -> generate
  (см. t1.compile).

  ABI (см. спецификацию проекта):
  - один модуль -> один `public final` класс; одна функция -> один `public static` метод с тем же именем;
  - int -> JVM int (I); bool -> JVM boolean (Z); int[] (он же array<int>) -> t1/ImmutableIntArray
    (настоящий JVM-класс из java/t1); в кортеже Object[] bool упаковывается в java/lang/Boolean;
  - несколько `returns`, порядок элементов = порядок `returns`, длина фиксирована:
    * только int -> JVM int[] ([I), как требует спецификация; вызывающая сторона читает через IALOAD;
    * есть хотя бы один int[] -> JVM Object[] ([Ljava/lang/Object;): int[] кортеж не может хранить
      ImmutableIntArray. Выбран именно Object[] (а не record/generic): это остаётся «кортежем как массивом
      фиксированной длины», не требует генерации лишних классов (record — бонус-вариант ABI) и не меняет
      ABI чисто int-кортежей. Элементы: int упаковывается в java/lang/Integer, массив лежит как есть
      (ImmutableIntArray). Вызывающая сторона распаковывает: AALOAD + CHECKCAST Integer + intValue()
      либо AALOAD + CHECKCAST ImmutableIntArray;
  - IR-инструкция `:aset` (функциональное обновление a[i] = v) -> ImmutableIntArray.with(i, v).

  Стратегия проверок времени выполнения: явных проверок НЕТ, полагаемся на JVM:
  - деление на ноль -> java.lang.ArithmeticException (команда IDIV);
  - выход за границы -> java.lang.ArrayIndexOutOfBoundsException (ImmutableIntArray.get/with
    обращаются к int[] напрямую; `with` бросает его до создания нового объекта).

  Прочее:
  - `requires`/`ensures`/`invariant` в байт-код не попадают; `assert`/`assume` попадают, только если IR
    построен с :asserts (инструкция :trap -> AssertionError);
  - все переменные IR (возвраты, локальные, временные %tN) в начале метода получают 0 (int) или пустой
    массив (int[]): верификатор JVM требует определённого присваивания, а Funny оставляет чтение
    неинициализированного неопределённым;
    такие программы компилируются, а запись в ни разу не присвоенный массив выходит за границы;
  - оператора `return` в Funny нет: IR-инструкция `:ret` возвращает текущие значения `returns`."
  (:import (org.objectweb.asm ClassWriter Label MethodVisitor Opcodes)))

(def ^:private array-class "t1/ImmutableIntArray")
(def ^:private raw-class "t1/RawArrays")

(def default-abi
  "Обязательный вариант ABI. Бонусные: :arrays :raw (голые int[] и t1.RawArrays),
  :tuple :record (класс с полями вместо массива для нескольких возвратов)."
  {:arrays :immutable :tuple :array})

(defn- raw? [abi] (= :raw (:arrays abi)))

(defn- array-desc [abi] (if (raw? abi) "[I" (str "L" array-class ";")))

(defn- array-internal
  "Имя типа массива для CHECKCAST."
  [abi]
  (if (raw? abi) "[I" array-class))

(defn- desc [abi t] (case t :int "I" :bool "Z" :int-array (array-desc abi)))

(defn- primitive?
  "int и boolean в байт-коде живут в целочисленных слотах и командах."
  [t]
  (contains? #{:int :bool} t))

(defn- fail [message data]
  (throw (ex-info message (assoc data :phase :codegen))))


(defn- signature
  "Сигнатура IR-функции: {:params [тип ...] :returns [тип ...]}."
  [{:keys [params returns var-types]}]
  {:params (mapv var-types params) :returns (mapv var-types returns)})

(defn- tuple-desc
  "JVM-тип кортежа из нескольких возвратов: [I для чистых int, иначе [Ljava/lang/Object;."
  [returns]
  (if (every? #{:int} returns) "[I" "[Ljava/lang/Object;"))

(defn- record-class
  "Внутреннее имя класса результата функции."
  [owner function]
  (str owner "$" function "Result"))

(defn- method-desc [abi owner function {:keys [params returns]}]
  (str "(" (apply str (map #(desc abi %) params)) ")"
       (cond (= 1 (count returns)) (desc abi (first returns))
             (= :record (:tuple abi)) (str "L" (record-class owner function) ";")
             :else (tuple-desc returns))))


(defn- push-int [^MethodVisitor mv n]
  (let [n (.intValue (biginteger n))]
    (cond (<= -1 n 5) (.visitInsn mv (+ Opcodes/ICONST_0 n))
          (<= -128 n 127) (.visitIntInsn mv Opcodes/BIPUSH n)
          (<= -32768 n 32767) (.visitIntInsn mv Opcodes/SIPUSH n)
          :else (.visitLdcInsn mv (Integer/valueOf n)))))

(defn- empty-array [abi ^MethodVisitor mv]
  (.visitInsn mv Opcodes/ICONST_0)
  (.visitIntInsn mv Opcodes/NEWARRAY Opcodes/T_INT)
  (when-not (raw? abi)
    (.visitMethodInsn mv Opcodes/INVOKESTATIC array-class "of" (str "([I)" (array-desc abi)) false)))

(defn- slot-of [{:keys [slots]} name]
  (or (get slots name) (fail (str "Unknown variable '" name "'") {:name name})))

(defn- var-type [{:keys [var-types]} name] (get var-types name))

(defn- load-var [{:keys [^MethodVisitor mv] :as ctx} name]
  (.visitVarInsn mv (if (primitive? (var-type ctx name)) Opcodes/ILOAD Opcodes/ALOAD) (slot-of ctx name)))

(defn- store-var [{:keys [^MethodVisitor mv] :as ctx} name]
  (.visitVarInsn mv (if (primitive? (var-type ctx name)) Opcodes/ISTORE Opcodes/ASTORE) (slot-of ctx name)))

(defn- push-operand
  "Операнд IR: целое число — константа, строка — переменная."
  [{:keys [^MethodVisitor mv] :as ctx} operand]
  (if (integer? operand) (push-int mv operand) (load-var ctx operand)))


(def ^:private bin-op {:add Opcodes/IADD :sub Opcodes/ISUB :mul Opcodes/IMUL :div Opcodes/IDIV})

(def ^:private cmp-jump
  {:eq Opcodes/IF_ICMPEQ :ne Opcodes/IF_ICMPNE :lt Opcodes/IF_ICMPLT
   :ge Opcodes/IF_ICMPGE :gt Opcodes/IF_ICMPGT :le Opcodes/IF_ICMPLE})

(defn- label-for [{:keys [labels]} name]
  (let [ls (swap! labels (fn [m] (if (contains? m name) m (assoc m name (Label.)))))]
    (get ls name)))

(def ^:private boxes
  "Тип -> [класс-обёртка дескриптор-примитива метод-распаковки] для кортежа Object[]."
  {:int ["java/lang/Integer" "I" "intValue"]
   :bool ["java/lang/Boolean" "Z" "booleanValue"]})

(defn- gen-record-return [{:keys [^MethodVisitor mv returns abi owner function] :as ctx}]
  (let [record (record-class owner function)]
    (.visitTypeInsn mv Opcodes/NEW record)
    (.visitInsn mv Opcodes/DUP)
    (doseq [r returns] (load-var ctx r))
    (.visitMethodInsn mv Opcodes/INVOKESPECIAL record "<init>"
                      (str "(" (apply str (map #(desc abi (var-type ctx %)) returns)) ")V") false)
    (.visitInsn mv Opcodes/ARETURN)))

(defn- gen-array-return [{:keys [^MethodVisitor mv returns] :as ctx}]
    (let [types (map #(var-type ctx %) returns)
          ints? (every? #{:int} types)]
      (push-int mv (count returns))
      (if ints?
        (.visitIntInsn mv Opcodes/NEWARRAY Opcodes/T_INT)
        (.visitTypeInsn mv Opcodes/ANEWARRAY "java/lang/Object"))
      (doseq [[i r t] (map vector (range) returns types)]
        (.visitInsn mv Opcodes/DUP)
        (push-int mv i)
        (load-var ctx r)
        (cond ints? (.visitInsn mv Opcodes/IASTORE)
              (primitive? t) (let [[box prim] (boxes t)]
                               (.visitMethodInsn mv Opcodes/INVOKESTATIC box "valueOf"
                                                 (str "(" prim ")L" box ";") false)
                               (.visitInsn mv Opcodes/AASTORE))
              :else (.visitInsn mv Opcodes/AASTORE)))
      (.visitInsn mv Opcodes/ARETURN)))

(defn- gen-return [{:keys [^MethodVisitor mv returns abi] :as ctx}]
  (cond
    (= 1 (count returns))
    (do (load-var ctx (first returns))
        (.visitInsn mv (if (primitive? (var-type ctx (first returns))) Opcodes/IRETURN Opcodes/ARETURN)))
    (= :record (:tuple abi)) (gen-record-return ctx)
    :else (gen-array-return ctx)))

(defn- unpack-record
  "Раскладывает поля объекта результата из временного слота по целям."
  [{:keys [^MethodVisitor mv owner tmp-slot abi] :as ctx} function sig dsts]
  (doseq [[d field t] (map vector dsts (:return-names sig) (:returns sig))]
    (.visitVarInsn mv Opcodes/ALOAD tmp-slot)
    (.visitFieldInsn mv Opcodes/GETFIELD (record-class owner function) field (desc abi t))
    (store-var ctx d)))

(defn- gen-call [{:keys [^MethodVisitor mv sigs owner tmp-slot abi] :as ctx} dsts name args]
  (let [sig (or (get sigs name) (fail (str "Unknown function '" name "'") {:name name}))]
    (doseq [a args] (push-operand ctx a))
    (.visitMethodInsn mv Opcodes/INVOKESTATIC owner name (method-desc abi owner name sig) false)
    (case (count dsts)
      0 (.visitInsn mv Opcodes/POP)
      1 (store-var ctx (first dsts))
      (let [ints? (every? #{:int} (:returns sig))]
        (.visitVarInsn mv Opcodes/ASTORE tmp-slot)
        (if (= :record (:tuple abi))
         (unpack-record ctx name sig dsts)
        (doseq [[i d] (map-indexed vector dsts)]
          (.visitVarInsn mv Opcodes/ALOAD tmp-slot)
          (push-int mv i)
          (cond ints? (.visitInsn mv Opcodes/IALOAD)
                (primitive? (var-type ctx d))
                (let [[box prim unbox] (boxes (var-type ctx d))]
                  (.visitInsn mv Opcodes/AALOAD)
                  (.visitTypeInsn mv Opcodes/CHECKCAST box)
                  (.visitMethodInsn mv Opcodes/INVOKEVIRTUAL box unbox (str "()" prim) false))
                :else (do (.visitInsn mv Opcodes/AALOAD)
                          (.visitTypeInsn mv Opcodes/CHECKCAST (array-internal abi))))
          (store-var ctx d)))))))

(defn- gen-trap
  "Нарушенная проверка assert/assume: throw new AssertionError(\"assert violated in f at line N\")."
  [{:keys [^MethodVisitor mv function]} kind line]
  (.visitTypeInsn mv Opcodes/NEW "java/lang/AssertionError")
  (.visitInsn mv Opcodes/DUP)
  (.visitLdcInsn mv (str (name kind) " violated in " function " at line " line))
  (.visitMethodInsn mv Opcodes/INVOKESPECIAL "java/lang/AssertionError" "<init>"
                    "(Ljava/lang/Object;)V" false)
  (.visitInsn mv Opcodes/ATHROW))

(defn- gen-instr [{:keys [^MethodVisitor mv abi] :as ctx} [op & args]]
  (case op
    :label (.visitLabel mv (label-for ctx (first args)))
    :mov (let [[dst a] args] (push-operand ctx a) (store-var ctx dst))
    :neg (let [[dst a] args] (push-operand ctx a) (.visitInsn mv Opcodes/INEG) (store-var ctx dst))
    :bin (let [[o dst a b] args]
           (push-operand ctx a) (push-operand ctx b)
           (.visitInsn mv (bin-op o))
           (store-var ctx dst))
    :aget (let [[dst arr i] args]
            (push-operand ctx arr) (push-operand ctx i)
            (if (raw? abi)
              (.visitInsn mv Opcodes/IALOAD)
              (.visitMethodInsn mv Opcodes/INVOKEVIRTUAL array-class "get" "(I)I" false))
            (store-var ctx dst))
    :aset (let [[dst arr i v] args]
            (push-operand ctx arr) (push-operand ctx i) (push-operand ctx v)
            (if (raw? abi)
              (.visitMethodInsn mv Opcodes/INVOKESTATIC raw-class "with" "([III)[I" false)
              (.visitMethodInsn mv Opcodes/INVOKEVIRTUAL array-class "with"
                                (str "(II)" (array-desc abi)) false))
            (store-var ctx dst))
    :len (let [[dst arr] args]
           (push-operand ctx arr)
           (if (raw? abi)
             (.visitInsn mv Opcodes/ARRAYLENGTH)
             (.visitMethodInsn mv Opcodes/INVOKEVIRTUAL array-class "length" "()I" false))
           (store-var ctx dst))
    :call (let [[dsts name as] args] (gen-call ctx dsts name as))
    :jmp (.visitJumpInsn mv Opcodes/GOTO (label-for ctx (first args)))
    :cjmp (let [[c a b lt lf] args]
            (push-operand ctx a) (push-operand ctx b)
            (.visitJumpInsn mv (cmp-jump c) (label-for ctx lt))
            (.visitJumpInsn mv Opcodes/GOTO (label-for ctx lf)))
    :ret (gen-return ctx)
    :trap (let [[kind line] args] (gen-trap ctx kind line))))


(defn- gen-function [^ClassWriter cw abi owner sigs {:keys [name params returns var-types code] :as f}]
  (let [mv (.visitMethod cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_STATIC) name
                         (method-desc abi owner name (signature f)) nil nil)
        others (sort (remove (set params) (keys var-types)))
        slots (into {} (map-indexed (fn [i n] [n i])) (concat params others))
        ctx {:mv mv :slots slots :var-types var-types :sigs sigs :owner owner
             :returns returns :labels (atom {}) :tmp-slot (count slots) :function name :abi abi}]
    (.visitCode mv)
    (doseq [n others]
      (if (primitive? (var-types n)) (.visitInsn mv Opcodes/ICONST_0) (empty-array abi mv))
      (store-var ctx n))
    (run! #(gen-instr ctx %) code)
    (.visitMaxs mv 0 0)
    (.visitEnd mv)))

(defn- class-writer
  "ClassWriter с COMPUTE_FRAMES. Во временный слот кортежа на разных путях попадают разные типы,
  и ASM спрашивает общий суперкласс; сгенерированные классы он загрузить не может, а точный тип
  там и не нужен: после слияния слот не читается без новой записи."
  ^ClassWriter []
  (proxy [ClassWriter] [ClassWriter/COMPUTE_FRAMES]
    (getCommonSuperClass [_ _] "java/lang/Object")))

(defn- header! [^ClassWriter cw class-name]
  (.visit cw Opcodes/V21 (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_FINAL Opcodes/ACC_SUPER)
          class-name nil "java/lang/Object" nil))

(defn- record-bytes
  "public final класс с public final полями (имена и порядок - как в returns) и конструктором."
  ^bytes [abi class-name names types]
  (let [cw (class-writer)]
    (header! cw class-name)
    (doseq [[n t] (map vector names types)]
      (.visitEnd (.visitField cw (bit-or Opcodes/ACC_PUBLIC Opcodes/ACC_FINAL) n (desc abi t) nil nil)))
    (let [mv (.visitMethod cw Opcodes/ACC_PUBLIC "<init>"
                           (str "(" (apply str (map #(desc abi %) types)) ")V") nil nil)]
      (.visitCode mv)
      (.visitVarInsn mv Opcodes/ALOAD 0)
      (.visitMethodInsn mv Opcodes/INVOKESPECIAL "java/lang/Object" "<init>" "()V" false)
      ;; все типы полей (int, boolean, ссылки) занимают по одному слоту
      (doseq [[i n t] (map vector (iterate inc 1) names types)]
        (.visitVarInsn mv Opcodes/ALOAD 0)
        (.visitVarInsn mv (if (primitive? t) Opcodes/ILOAD Opcodes/ALOAD) i)
        (.visitFieldInsn mv Opcodes/PUTFIELD class-name n (desc abi t)))
      (.visitInsn mv Opcodes/RETURN)
      (.visitMaxs mv 0 0)
      (.visitEnd mv))
    (.visitEnd cw)
    (.toByteArray cw)))

(defn record-classes
  "{внутреннее-имя байты} классов результата; пусто, если :tuple не :record."
  [functions class-name abi]
  (let [abi (merge default-abi abi)]
    (into {}
          (for [f functions
                :when (and (= :record (:tuple abi)) (< 1 (count (:returns f))))]
            (let [record (record-class class-name (:name f))]
              [record (record-bytes abi record (:returns f) (:returns (signature f)))])))))

(defn generate
  "Строит байт-код модуля. `functions` — вектор IR-функций (hw4.ir/gen-module, при желании после
  hw4.opt/optimize-module); `class-name` — внутреннее имя класса (например \"funny/Module\");
  `abi` — см. default-abi. Возвращает byte[]. Классы результата для :tuple :record строит
  record-classes."
  (^bytes [functions class-name] (generate functions class-name {}))
  (^bytes [functions class-name abi]
   (let [abi (merge default-abi abi)
         cw (class-writer)
         sigs (into {} (map (fn [f] [(:name f) (assoc (signature f) :return-names (:returns f))]))
                    functions)]
     (header! cw class-name)
     (doseq [f functions] (gen-function cw abi class-name sigs f))
     (.visitEnd cw)
     (.toByteArray cw))))
