(ns clmcp.mcp
  "MCP"
  (:require 
    [selmer.parser :refer [render]]))

;; MCP specification
;; https://modelcontextprotocol.io/specification/2025-06-18

(def Prompt
  [:map
   [:name :string]
   [:arguments :any]])

(def State
  [:map
   [:prompts [:map-of :string Prompt]]])

(defn method-resolver
  "returns a method-resolver from map `state`"
  [state]
  {:initialize (constantly {:protocolVersion "2025-06-18"
                            :capabilities {:prompts {}}
                            :serverInfo {:name "clmcp" :version "0.1.0"}})
   :notifications/initialized (constantly nil)
   :ping (constantly {})
   :prompts/list (fn [_params] (-> (get state :prompts) vals))
   :prompts/get (fn [{:keys [name arguments]}] (if-let [p (get-in state [:prompts name])]
                                                 ((:handler p) arguments)
                                                 (throw (ex-info "Unknown prompt" {:name name}))))})

(defn call-method 
  [table method-name arguments]
  (if-let [f (get table method-name)]
    (if arguments (f arguments) (f))
    (throw (ex-info "Invalid method" {:method method-name}))))
    
^:rct/test
(comment
  ;;method-table calling
  (def call
    (partial call-method
     (method-resolver 
       {:prompts {"hello" {:name "hello"
                           :arguments [:map [:user :string]]
                           :handler (fn [args] (render "Hello, {{user}}" args))}}})))
  (call :initialize nil) ;=>>
  {:protocalVersion string?}
  (call :notifications/initialized nil) ;=>
  nil
  (call :ping nil) ;=>
  {}
  (call :prompts/list {}) ;=>>
  [{:name "hello"}]
  (call :prompts/get {:name "hello" :arguments {:user "robert"}}) ;=>
  "Hello, robert")
