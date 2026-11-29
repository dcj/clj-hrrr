(ns build
  (:refer-clojure :exclude [test])
  (:require [clojure.tools.build.api :as b]
            [build-provenance.write :as prov]
            [codox.md.build :as doc]
            [deps-deploy.deps-deploy :as dd]))

(def lib 'com.dcj/clj-hrrr)
(def version "0.1.0-SNAPSHOT")
(def class-dir "target/classes")

(defn test "Run all the tests." [opts]
  (let [basis (b/create-basis {:aliases [:test]})
        cmds (b/java-command {:basis basis :main 'clojure.main
                              :main-args ["-m" "kaocha.runner"]})
        {:keys [exit]} (b/process cmds)]
    (when-not (zero? exit) (throw (ex-info "Tests failed" {}))))
  opts)

(defn- jar-opts [opts]
  (assoc opts
         :lib lib :version version
         :jar-file (format "target/%s-%s.jar" (name lib) version)
         :description (str "Clojure access to NOAA HRRR: S3 discovery, GRIB index "
                           "parsing, byte-range subset fetch, and Lambert Conformal "
                           "lat/lon to grid conversion")
         :url "https://github.com/dcj/clj-hrrr"
         :pom-data [[:licenses
                     [:license
                      [:name "MIT"]
                      [:url "https://opensource.org/licenses/MIT"]]]]
         :scm {:tag (str "v" version)
               :url "https://github.com/dcj/clj-hrrr"}
         :basis (b/create-basis {})
         :class-dir class-dir
         :target "target"
         :src-dirs ["src"]))

(defn ci "Run the tests and build the JAR." [opts]
  (test opts)
  (b/delete {:path "target"})
  (let [opts (jar-opts opts)]
    (println "\nWriting pom.xml...")
    (b/write-pom opts)
    (println "\nGenerating API docs...")
    (doc/generate-docs {:lib lib :version version
                        :description (:description opts)
                        :source-uri (str (get-in opts [:scm :url])
                                         "/blob/{git-commit}/{filepath}#L{line}")})
    (println "\nWriting build provenance...")
    ;; So a value traced back to this library names the commit that produced it,
    ;; which matters because a wind field feeds a derived airspeed that is then
    ;; stored: the number outlives the run that made it.
    (prov/write! {:lib lib :version version :class-dir class-dir})
    (println "\nCopying source...")
    (b/copy-dir {:src-dirs ["resources" "src" "target/doc-resources"]
                 :target-dir class-dir})
    (println "\nBuilding JAR...")
    (b/jar opts))
  opts)

(defn install "Install the JAR locally." [opts]
  (b/install (jar-opts opts))
  opts)

(defn deploy "Deploy the JAR to Clojars." [opts]
  (let [{:keys [jar-file] :as opts} (jar-opts opts)]
    (dd/deploy {:installer :remote :artifact (b/resolve-path jar-file)
                :pom-file (b/pom-path (select-keys opts [:lib :class-dir]))}))
  opts)
