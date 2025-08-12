(ns clmcp.schema
  (:require [malli.core :as m]))

(def jsonrpc-version "2.0")

(def id-schema [:or :string :int])
(def params-schema [:or [:vector :any] :map])

(def request-schema
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:id id-schema]
   [:method :string]
   [:params {:optional true} params-schema]])

(def notification-schema
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:method :string]
   [:params {:optional true} params-schema]])

(def success-response-schema
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:id id-schema]
   [:result :any]])

(def error-object-schema
  [:map
   [:code :int]
   [:message :string]
   [:data {:optional true} :any]])

(def error-response-schema
  [:map
   [:jsonrpc [:= jsonrpc-version]]
   [:id id-schema]
   [:error error-object-schema]])

(def batch-schema
  [:and
   [:vector {:min 1} request-schema]])

(def message-schema
  [:orn [:request request-schema]
        [:notification notification-schema] 
        [:response success-response-schema] 
        [:error error-response-schema]
        [:batch batch-schema]])

^:rct/test
(comment
  (m/parse message-schema {:jsonrpc "2.0" :id 3 :method "echo" :params {:message "hello"}}) ;=>>
  {:key :request}
  (m/parse message-schema [{:jsonrpc "2.0" :id 1 :method "hello"}]) ;=>>
  {:key :batch}
  (m/parse message-schema []) ;=>
  ::m/invalid)
