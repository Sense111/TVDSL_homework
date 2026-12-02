(ns t1.loader
  "Загрузка сгенерированного байт-кода через clojure.lang.DynamicClassLoader.
  Родитель — загрузчик t1.ImmutableIntArray, поэтому сгенерированный класс видит рантайм.")

(defn define-class
  "Определяет класс `class-name` (с точками: \"funny.Module\") из `bytes` в новом загрузчике.
  `extra` - дополнительные классы {имя byte[]} (классы результата), нужные основному."
  (^Class [^String class-name ^bytes bytes] (define-class class-name bytes {}))
  (^Class [^String class-name ^bytes bytes extra]
   (let [loader (clojure.lang.DynamicClassLoader. (.getClassLoader t1.ImmutableIntArray))]
     (doseq [[n b] extra]
       (.defineClass loader n b nil))
     (.defineClass loader class-name bytes nil))))
