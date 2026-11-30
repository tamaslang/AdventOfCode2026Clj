(ns build
  (:refer-clojure :exclude [test])
  (:require [clojure.tools.build.api :as b]
            [clojure.tools.namespace.find :as find]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def lib 'net.clojars.com/AdventOfCode2025Clj)
(def version "0.1.0-SNAPSHOT")
(def main 'com.App)
(def class-dir "target/classes")

(defn- find-test-namespaces []
  (let [src-dir (io/file "src")
        clj-files (find/find-clojure-sources-in-dir src-dir)
        test-namespaces (->> clj-files
                             (keep (fn [file]
                                     (try
                                       (let [content (slurp file)]
                                         (when (re-find #"\bdeftest\b" content)
                                           (when-let [ns-match (re-find #"\(ns\s+([^\s\)]+)" content)]
                                             (symbol (second ns-match)))))
                                       (catch Exception _ nil)))))]
    test-namespaces))

(defn test "Run all the tests." [opts]
  (let [test-namespaces (find-test-namespaces)
        basis    (b/create-basis {:aliases [:test]})
        main-args (if (seq test-namespaces)
                    (into ["-m" "cognitect.test-runner" "--dir" "src"]
                          (mapcat (fn [ns] ["--namespace" (str ns)]) test-namespaces))
                    ["-m" "cognitect.test-runner" "--dir" "src"])
        cmds     (b/java-command
                  {:basis     basis
                   :main      'clojure.main
                   :main-args main-args})
        {:keys [exit]} (b/process cmds)]
    (when-not (zero? exit) (throw (ex-info "Tests failed" {}))))
  opts)

(defn- uber-opts [opts]
  (assoc opts
         :lib lib :main main
         :uber-file (format "target/%s-%s.jar" lib version)
         :basis (b/create-basis {})
         :class-dir class-dir
         :src-dirs ["src"]
         :ns-compile [main]))

(defn ci "Run the CI pipeline of tests (and build the uberjar)." [opts]
  (test opts)
  (b/delete {:path "target"})
  (let [opts (uber-opts opts)]
    (println "\nCopying source...")
    (b/copy-dir {:src-dirs ["resources" "src"] :target-dir class-dir})
    (println (str "\nCompiling " main "..."))
    (b/compile-clj opts)
    (println "\nBuilding JAR...")
    (b/uber opts))
  opts)
