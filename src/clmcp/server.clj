(ns ^:impure clmcp.server
  "Integration the system"
  (:require
   [clmcp.core :as core]
   [clmcp.mcp :as mcp]
   [cheshire.core :as json]
   [clj-yaml.core :as yaml]
   [clojure.java.io :as io]
   ;;async
   [manifold.stream :as ms]
   [manifold.deferred :as md]

   [malli.core :as m]
   ;;logging
   [taoensso.telemere :as tel]
   [babashka.cli :as cli])
  (:import
    [java.io StringReader StringWriter]))

(defn read-stream! 
  "read json object from `input` (a stream or reader) and put them in a manifold stream `stm`"
  [stm input]
  (md/future
      (with-open [rdr (io/reader input)]
        (try
          (doseq [msg (json/parsed-seq rdr keyword)]
            (tel/log! (assoc msg :msg/type :request))
            (ms/put! stm msg)) 
         (catch Exception e
           (tel/error! e)
           (ms/close! stm)))) 
      (ms/close! stm)))

(defn handle-io!
  "read json object from `input`, using a `resolver` function to manipulate, write to the `output`,
   a resolver is a xf, which transforms input parsed json objects into another object"
  [resolver input output]
  (let [stm (ms/stream 16 (core/handle-requests resolver))]
    (read-stream! stm input)
    (ms/consume (fn [v]
                  (let [v (json/generate-string v)]
                    (tel/log! v)
                    (.write output v))
                  (.write output "\n")
                  (.flush output))
                stm)))

(def ^:private ^:dynamic *db*
  "The one and only state storage for the system, make it global because I can check/manipulate
   in a REPL"
  (atom {}))

(defn- house-keeping!
  "Do all system env setup jobs, including log configurations"
  []
  (tel/stop-handlers!)
  (tel/add-handler! :file-logger (tel/handler:file {:path "mcp.log"}))
  (Thread/setDefaultUncaughtExceptionHandler
    (reify Thread$UncaughtExceptionHandler
      (uncaughtException [_ _ ex]
        (tel/error! ex)))))

(defn- resources-of!
  "returns a sequence of resource file (in classpath) in `dir`"
  [dir]
  (some->> (io/resource dir)
           io/file
           .listFiles
           (filter #(re-matches #".*\.yaml$" (.getName %)))))

(def CliSpec
  "Command line spec for tool"
  [:map-of
   :keyword
   [:map
    [:description :string]
    [:alias {:optional true} :string]
    [:type {:optional true} [:enum "string" "long" "boolean"]]]])

(defn cli->spec
  "turn a clispec into babashka spec"
  [spec]
  (if (m/validate CliSpec spec)
    (->> spec (map (fn [[name {:keys [description type] :as m}]]
                     [name
                      (-> (into {} m) (assoc :desc description) (assoc :coerce (keyword type)))]))
              (into {}))
    (throw (ex-info "Invalid cliSpec" (m/explain CliSpec spec)))))

^:rct/test
(comment
  (cli->spec {:base {:description "base" :type "long"}}) ;=>>
  {:base {:desc "base"}}
  )

(defn- load-resources!
  "load resources into *db*, returns a merged cli spec"
  [root db]
  (let [cli-spec (volatile! {})
        resource-types [["prompts" mcp/prompt-errors :prompts mcp/prompt]
                        ["tools" mcp/tool-errors :tools
                         (fn [m]
                           (when-let [cli (:cliSpec m)] (vswap! cli-spec merge (cli->spec cli)))
                           (-> (update m :function (comp var-get resolve symbol))
                                     mcp/tool))]]]
    (doseq [[res error-checker resource-root postprocess] resource-types]
      (doseq [resource-file (resources-of! (str root "/" res))]
        (try
          (let [obj (-> (slurp resource-file) (yaml/parse-string) postprocess)]
            (if-let [errors (error-checker obj)]
              (tel/error! (ex-info "Resource error" (assoc errors :file-name resource-file)))
              (swap! db update resource-root (fn [ps] (assoc ps (:name obj) obj)))))
          (catch Exception ex
            (tel/error! ex)))))
    @cli-spec))

^:rct/test
(comment
  (def db (atom {}))
  (load-resources! "clmcp" db) ;=>>
  {:base {:desc some?}}
  )

(defn stdio
  "serve on stdio transport"
  [db]
  (house-keeping!)
  (let [state (deref db)]
    (tel/log! state)
    (let [method-resolver (mcp/method-resolver state (::env state))]
      (handle-io! method-resolver System/in (io/writer System/out))
      (deref (promise)))))

(defn -main
  [& args]
  (let [db (atom {})
        tools-cli-specs (load-resources! "clmcp" db)
        cli-specs {:spec (merge tools-cli-specs {:stdio {:desc "Start STDIO serving" :coerce :boolean}})}
        cli-opts (cli/parse-opts args cli-specs)]
    (cond
      (:stdio cli-opts)
      (do
        (swap! db assoc ::env cli-opts)
        (stdio db))
      :else
      (println (cli/format-opts cli-specs)))))

;; a test function for the inc-dec dev tool
(defn inc-dec [{:keys [n base]}]
  ((juxt inc dec) (+ n (or base 0))))

^:rct/test
(comment
  ;;json-stream read json values from a reader
  (def stm (ms/stream))
  (read-stream! stm (StringReader. "\"hello\" [3,5] 5\n{\"a\": 3, \"b\": 234}"))
  (ms/stream->seq stm) ;=>
  ["hello", [3, 5], 5, {:a 3, :b 234}]
 
  ;;test io route 
  (def input (StringReader. "{\"jsonrpc\": \"2.0\", \"id\": 1, \"method\": \"echo\", \"params\": [42]}\n{\"jsonrpc\": \"2.0\", \"id\": 2, \"method\": \"echo\", \"params\": [43]}"))
  (def output (StringWriter.))
  (handle-io! {:echo identity} input output)
  (str output) ;=>>
  some?
  )
