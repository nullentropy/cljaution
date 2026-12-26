(ns build
  (:require [clojure.string :as str]
            [clojure.tools.build.api :as b]
            [deps-deploy.deps-deploy :as dd]))

(def lib 'io.github.nullentropy/caution)

(def class-dir "target/classes")

(defn- version
  [{:keys [version]}]
  (or (some-> version str)
      (some-> (b/git-process {:git-args "describe --tags --exact-match"}) (str/replace #"^v" ""))
      (throw (ex-info "No version: tag the commit vX.Y.Z or pass :version" {}))))

(defn- jar-file [v] (format "target/%s-%s.jar" (name lib) v))

(defn jar
  "Builds the jar into target. Returns the version."
  [opts]
  (let [v (version opts)
        basis (b/create-basis {:project "deps.edn"})]
    (b/delete {:path "target"})
    (b/write-pom {:class-dir class-dir
                  :lib lib
                  :version v
                  :basis basis
                  :src-dirs ["src"]
                  :resource-dirs ["resources"]
                  :scm {:url "https://github.com/nullentropy/cljaution"
                        :connection "scm:git:https://github.com/nullentropy/cljaution.git"
                        :developerConnection "scm:git:ssh://git@github.com/nullentropy/cljaution.git"
                        :tag (str "v" v)}
                  :pom-data [[:description "The Clojure server SDK for caution."]
                             [:url "https://github.com/nullentropy/cljaution"]
                             [:licenses
                              [:license
                               [:name "MIT License"]
                               [:url "https://opensource.org/licenses/MIT"]]]]})
    (b/copy-dir {:src-dirs ["src" "resources"] :target-dir class-dir})
    (b/copy-file {:src "LICENSE" :target (str class-dir "/LICENSE")})
    (b/jar {:class-dir class-dir :jar-file (jar-file v)})
    (println "built" (jar-file v))
    v))

(defn deploy
  "Builds the jar and deploys it to Clojars with CLOJARS_USERNAME and CLOJARS_PASSWORD."
  [opts]
  (let [v (jar opts)]
    (dd/deploy {:installer :remote
                :artifact (b/resolve-path (jar-file v))
                :pom-file (b/pom-path {:lib lib :class-dir class-dir})})))
