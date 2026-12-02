(defproject tvdsl-tfinal "0.1.0-SNAPSHOT"
  :description "TVDSL final project: Funny -> JVM .class compiler with CLI"
  :dependencies [[org.clojure/clojure "1.12.5"]
                 [org.ow2.asm/asm "9.9.1"]]
  :source-paths ["src" "../t1/src" "../t0/src" "../hw4/src" "../hw3/src" "../hw2/src" "../hw1/src"]
  :java-source-paths ["../t1/java"]
  :javac-options ["--release" "21"]
  :test-paths ["test"]
  :main tfinal.main
  :uberjar-name "funnyc.jar"
  :profiles {:uberjar {:aot [tfinal.main]}})
