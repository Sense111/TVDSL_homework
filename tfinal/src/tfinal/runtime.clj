(ns tfinal.runtime
  "Исполнитель: запись .class на диск, загрузка и вызов функций скомпилированного модуля.
  `unit` - результат t1.compile/compile-source ({:class-name :bytes :ir}).
  Значения на стороне Clojure: int - число, int[] - вектор чисел."
  (:require [clojure.java.io :as io]
            [t1.loader :as loader])
  (:import (java.lang.reflect InvocationTargetException Method)
           (t1 ImmutableIntArray)))

(defn- runtime-resource
  "Класс рантайма, нужный сгенерированному коду при данном варианте массивов."
  [{:keys [abi]}]
  (if (= :raw (:arrays abi)) "t1/RawArrays.class" "t1/ImmutableIntArray.class"))

(defn- class-file ^java.io.File [dir ^String class-name]
  (io/file dir (str (.replace class-name \. \/) ".class")))

(defn- write-bytes! [^java.io.File file ^bytes bytes]
  (io/make-parents file)
  (with-open [out (io/output-stream file)]
    (.write out bytes))
  file)

(defn write-output!
  "Пишет в `dir` класс модуля, классы результата и класс рантайма: каталога достаточно
  для classpath. Возвращает записанные файлы, первым - класс модуля."
  [dir {:keys [class-name bytes classes] :as unit}]
  (let [module (write-bytes! (class-file dir class-name) bytes)
        extra (mapv (fn [[n b]] (write-bytes! (class-file dir n) b)) (sort-by key classes))
        resource (runtime-resource unit)
        runtime (io/file dir resource)]
    (io/make-parents runtime)
    (with-open [in (io/input-stream (io/resource resource))]
      (io/copy in runtime))
    (vec (concat [module] extra [runtime]))))

(defn load-bytes
  "Загружает класс из памяти."
  ^Class [{:keys [class-name bytes classes]}]
  (loader/define-class class-name bytes (or classes {})))

(defn- read-bytes ^bytes [^java.io.File file]
  (java.nio.file.Files/readAllBytes (.toPath file)))

(defn load-file!
  "Загружает модуль из записанных в `dir` файлов. Рантайм берётся у компилятора (тот же класс),
  чтобы значения массивов были совместимы с вызывающим кодом."
  ^Class [dir {:keys [class-name classes]}]
  (load-bytes {:class-name class-name
               :bytes (read-bytes (class-file dir class-name))
               :classes (into {} (map (fn [n] [n (read-bytes (class-file dir n))])) (keys classes))}))

(defn signature
  "{:params [тип ...] :returns [тип ...] :return-names [имя ...]} функции или nil, если её нет."
  [unit function]
  (when-let [{:keys [params returns var-types]} (some #(when (= function (:name %)) %) (:ir unit))]
    {:params (mapv var-types params)
     :returns (mapv var-types returns)
     :return-names returns}))

(defn- ->jvm [abi type value]
  (case type
    :int (Integer/valueOf (int value))
    :bool (Boolean/valueOf (boolean value))
    :int-array (if (= :raw (:arrays abi))
                 (int-array value)
                 (ImmutableIntArray/of (int-array value)))))

(def ^:private int-array-class (Class/forName "[I"))

(defn- ->clj [value]
  (cond
    (instance? ImmutableIntArray value)
    (let [^ImmutableIntArray a value]
      (mapv #(.get a (int %)) (range (.length a))))
    (instance? int-array-class value) (vec value)
    :else value))

(defn call
  "Вызывает функцию модуля. Возвращает вектор возвращаемых значений в порядке `returns`.
  Исключение из байт-кода пробрасывается как есть (без InvocationTargetException)."
  [^Class cls {:keys [abi] :as unit} function args]
  (let [{:keys [params returns return-names]} (signature unit function)
        ^Method method (some (fn [^Method m] (when (= function (.getName m)) m)) (.getDeclaredMethods cls))
        result (try (.invoke method nil (object-array (map #(->jvm abi %1 %2) params args)))
                    (catch InvocationTargetException e (throw (.getCause e))))]
    (cond
      (= 1 (count returns)) [(->clj result)]
      (= :record (:tuple abi)) (mapv (fn [^String n]
                                       (->clj (.get (.getField (.getClass ^Object result) n) result)))
                                     return-names)
      (every? #{:int} returns) (vec result)
      :else (mapv ->clj result))))
