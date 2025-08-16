(ns clmcp.core
  "Core structures"
  (:require
    [clmcp.schema :as sch]
    [taoensso.telemere :as tel]))

(def ^:private jsonrpc-version "2.0")

(def error-codes
  {:parse-error      -32700
   :invalid-request  -32600
   :method-not-found -32601
   :invalid-params   -32602
   :internal-error   -32603})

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

(defn- error?
  [response]
  (:error response))

(defn single-req
  "returns a single request handler function which take a type, content pair."
  [method-resolver]
  (let [apply-f (fn [method params]
                  (if-let [handler (method-resolver (keyword method))]
                    (try
                     (if (or (nil? params) (vector? params))
                       (apply handler params)
                       (handler params))
                     (catch clojure.lang.ExceptionInfo e
                       (if-let [reason (some-> (ex-data e) :error/reason)]
                         (error nil reason (ex-message e) nil)
                         (tel/error! e)))
                     (catch Exception e
                       ;;TODO log the internal error
                       (tel/error! e)
                       (error nil :internal-error "Internal error" nil)))
                   (error nil :method-not-found "Message not found" nil)))]
   (fn inner [[req-type req-content]]
     (case req-type
       :method-call
       (let [{:keys [id method params]} req-content
             rslt (apply-f method params)]
         (if (error? rslt)
           [(assoc rslt :id id)]
           [(result id rslt)])) 
       :notification 
       (let [{:keys [method params]} req-content]
         (apply-f method params)
         [])    
       :batch
       (mapcat inner req-content)
       (throw (ex-info "Unknown req-type" {:req-type req-type}))))))
  
(defn handle-requests
  [method-resolver]
  (comp 
     (map sch/parse-req)
     (mapcat (single-req method-resolver))))

^:rct/test
(comment
  (def method-table {:echo    identity
                     :inc (comp inc :i)
                     :const   (constantly :ok)
                     :ex-info #(throw (ex-info "example" {:error/reason :invalid-params}))
                     :notify  (constantly :ok)
                     :err     #(throw (Exception. ":-)"))})
  (def handler (single-req method-table))
  ;;test single-req with different call
  (handler [:method-call {:id 1 :method "echo" :params ["hello"]}]) ;=>>
  [{:jsonrpc "2.0", :id 1, :result "hello"}]
  ;; for a notification, returns an empty vector
  (handler [:notification {:method "notify"}]) ;=>
  []
  (handler [:batch [[:method-call {:id 2 :method "inc" :params {:i 3}}]
                    [:notification {:method "notify"}]]]) ;=>>
  [{:id 2 :result 4}]
  ;; this should never happen
  (handler [:non-exist {}]) ; throws=>>
  {}
  ;; calling a non-exist method, return the corresponding code
  (handler [:method-call {:id 3 :method "none-exist"}]) ;=>>
  [{:id 3 :error {:code -32601}}]
  ;; for an internal error, return internal code
  (handler [:method-call {:id 3 :method "err"}]) ;=>>
  [{:id 3 :error {:code -32603}}]
  ;; for a handled exception, return a known error code
  (handler [:method-call {:id 4 :method "ex-info"}]) ;=>>
  [{:error {:code neg?}}]
  (handler [:method-call {:id 3 :method "const"}]) ;=>>
  [{:result :ok}]

  ;;test handle-requests xf
  (into [] (handle-requests {:echo identity}) [(request 1 "echo" ["hello"])]) ;=>>
  [{:id 1 :result "hello"}])
