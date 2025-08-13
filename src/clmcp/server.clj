(ns clmcp.server
  (:require
    [clmcp.core :as core]
    [clmcp.schema :as sch]
    [clmcp.mcp :as mcp]
    [jsonista.core :as json]
    [manifold.stream :as ms]
    [manifold.deferred :as md])
  (:import
    [java.io StringReader StringWriter]))

(defn ^:impure read-stream! 
  "Returns a manifold stream for a reader constructor `f-reade`,
   if any exception raised while reading, the stream closes"
  [stm f-reader]
  (let [mapper json/keyword-keys-object-mapper]
    (md/future
      (with-open [rdr (f-reader)]
        (try
         (doseq [v (json/read-values rdr mapper)]
           (ms/put! stm v))
         (catch Exception _
           (ms/close! stm)))) 
      (ms/close! stm))))

(defn ^:impure handle-io!
  [resolver f-input output]
  (let [stm (ms/stream 10 (core/handle-requests resolver))]
    (read-stream! stm f-input)
    (ms/consume (fn [v] (json/write-value output v)) stm)))

(defn ^:impure -main
  []
  (let [db (atom {})
        method-resolver (fn [method] (get-in @db [:tools method]))]))
    

^:rct/test
(comment
  ;;json-stream read json values from a reader
  (def stm (ms/stream))
  (read-stream! stm #(StringReader. "\"hello\" [3,5] 5 \n {\"a\": 3, \"b\": 234}"))
  (ms/stream->seq stm) ;=>
  ["hello", [3, 5], 5, {:a 3, :b 234}]
 
  ;;test io route 
  (def f-input #(StringReader. "{\"jsonrpc\": \"2.0\", \"id\": 1, \"method\": \"echo\", \"params\": [42]}"))
  (def output (StringWriter.))
  (handle-io! {:echo identity} f-input output)
  (str output) ;=>>
  #"\"result\":42")

