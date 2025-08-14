(ns clmcp.server
  "Integration the system"
  (:require
    [clmcp.core :as core]
    [clmcp.mcp :as mcp]
    [cheshire.core :as json]
    [clojure.java.io :as io]
    [manifold.stream :as ms]
    [manifold.deferred :as md]
    [taoensso.telemere :as tel])
  (:import
    [java.io StringReader StringWriter]))

(defn ^:impure read-stream! 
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

(defn ^:impure handle-io!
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

(def ^:private ^:dynamic *db* (atom {}))

(defn- ^:impure house-keeping! []
  (tel/stop-handlers!)
  (tel/add-handler! :file-logger (tel/handler:file {:path "mcp.log"}))
  (Thread/setDefaultUncaughtExceptionHandler
    (reify Thread$UncaughtExceptionHandler
      (uncaughtException [_ _ ex]
        (tel/error! ex)))))

(defn- resources-of! [dir]
  (some->> (io/resource dir)
           io/file
           .listFiles
           (filter #(re-matches #".*\.yaml$" (.getName %)))))

(defn- ^:impure load-resources!
  "load resources into db"
  []
  (doseq [prompt-file (resources-of! "prompts")]
    (let [p (mcp/yaml->prompt! (slurp prompt-file))]
      (swap! *db* update :prompts (fn [ps] (assoc ps (-> p mcp/-data :name) p))))))

(defn ^:impure -main
  []
  (house-keeping!)
  (load-resources!)
  (tel/log! @*db*)
  (let [method-resolver (mcp/method-resolver @*db*)]
    (handle-io! method-resolver System/in (io/writer System/out))
   (deref (promise))))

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
  some?)
