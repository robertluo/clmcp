(ns clmcp.core
  (:require [malli.core :as m]))

(def ^:private jsonrpc-version "2.0")

(def error-codes
  {:parse-error -32700
   :invalid-request -32600
   :method-not-found -32601
   :invalid-params -32602
   :internal-error -32603})

(defn error-code? [code]
  (= (get error-codes code ::none) ::none))

(defn- assoc-some [m & kvs]
  (loop [m m, kvs kvs]
    (if (seq kvs)
      (let [[k v & r] kvs]
        (recur (if (some? v) (assoc m k v) m) r))
      m)))

(defn request [id method params]
  (assoc-some {:jsonrpc jsonrpc-version :id id :method method}
              :params params))

(defn notification [method params]
  (assoc-some {:jsonrpc jsonrpc-version :method method}
              :params params))

(defn result [id result]
  {:jsonrpc jsonrpc-version :id id :result result})

(defn- error-object [type message data]
  (assoc-some {:code type :message message}
              :data data))

(defn error [id type message data]
  {:jsonrpc jsonrpc-version :id id 
   :error (error-object (get error-codes type (ex-info "Invalid type" {:type type})) message data)})

^:rct/test
(comment
  (request 1 "echo" nil) ;=>
  {:jsonrpc "2.0" :id 1 :method "echo"}
  (error 1 :parse-error "parse error" nil) ;=>
  {:jsonrpc "2.0", :id 1, :error {:code -32700, :message "parse error"}}
  (notification "list-changed" nil) ;=>
  {:jsonrpc "2.0" :method "list-changed"}
  (result 1 "hello") ;=>
  {:jsonrpc "2.0" :id 1 :result "hello"})
