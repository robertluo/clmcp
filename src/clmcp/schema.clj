(ns clmcp.schema
  (:require [malli.core :as m]))

(def jsonrpc-version "2.0")

(def Id [:or :string :int])
(def Params [:or [:vector :any] :map])

(def MethodCall
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:id Id]
   [:method :string]
   [:params {:optional true} Params]])

(def Batch
  [:and
   [:vector {:min 1} MethodCall]])

(def Notification
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:method :string]
   [:params {:optional true} Params]])

(def Request
  [:orn
   [:method-call MethodCall]
   [:notification Notification]
   [:batch Batch]])

(def SuccessResponse
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:id Id]
   [:result :any]])

(def ErrorObject
  [:map
   [:code :int]
   [:message :string]
   [:data {:optional true} :any]])

(def ErrorResponse
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:id Id]
   [:error ErrorObject]])

(def Response
  [:orn 
   [:response SuccessResponse] 
   [:error ErrorResponse]])

(defn parse-req
  "parse the `req`, returns a pair of type and its value"
  [req]
  (let [parser (m/parser Request)
        f (comp (juxt :key :value) parser)
        rslt (f req)]
    (if (= :batch (first rslt))
       [:batch (map f (second rslt))]
       rslt)))

^:rct/test
(comment
  (parse-req {:jsonrpc "2.0" :id 3 :method "echo" :params {:message "hello"}}) ;=>>
  [:method-call {:id 3}]
  (parse-req [{:jsonrpc "2.0" :id 1 :method "hello"}]) ;=>>
  [:batch [[:method-call {:id 1}]]] 
  (parse-req {:jsonrpc "2.0" :method "notify"}) ;=>>
  [:notification {:method "notify"}])
