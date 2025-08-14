(ns clmcp.server
  (:require
    [clmcp.core :as core]
    [clmcp.mcp :as mcp]
    [cheshire.core :as json]
    [clojure.java.io :as io]
    [manifold.stream :as ms]
    [manifold.deferred :as md])
  (:import
    [java.io StringReader StringWriter]))

(defn ^:impure read-stream! 
  [stm input]
  (md/future
      (with-open [rdr (io/reader input)]
        (try
           (doseq [msg (json/parsed-seq rdr keyword)]
             (ms/put! stm msg)) 
         (catch Exception _e
           (ms/close! stm)))) 
      (ms/close! stm)))

(defn ^:impure handle-io!
  [resolver input output]
  (let [stm (ms/stream 16 (core/handle-requests resolver))]
    (read-stream! stm input)
    (ms/consume (fn [v] (json/generate-stream v output)) stm)))

(def ^:private ^:dynamic *db* (atom {}))

(defn ^:impure -main
  []
  (let [method-resolver (mcp/method-resolver @*db*)]
    (handle-io! method-resolver System/in (io/writer System/out)))
  (deref (promise)))

(defn ^:impure add-prompt!
  [name arguments-schema]
  (swap! *db* assoc-in [:prompts name] {:name name :arguments arguments-schema}))

^:rct/test
(comment
  ;;json-stream read json values from a reader
  (def stm (ms/stream))
  (read-stream! stm (StringReader. "\"hello\" [3,5] 5 \n {\"a\": 3, \"b\": 234}"))
  (ms/stream->seq stm) ;=>
  ["hello", [3, 5], 5, {:a 3, :b 234}]
 
  ;;test io route 
  (def f-input (StringReader. "{\"jsonrpc\": \"2.0\", \"id\": 1, \"method\": \"echo\", \"params\": [42]}"))
  (def output (StringWriter.))
  (handle-io! {:echo identity} f-input output)
  (str output) ;=>>
  #"\"result\":42")
