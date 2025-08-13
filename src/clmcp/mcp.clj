(ns clmcp.mcp
  (:require [clojure.pprint :refer [cl-format]]))

(defn method-table
  [state]
  {:initialize (constantly {:protocalVersion "2025-03-26"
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
     (method-table 
       {:prompts {"hello" {:name "hello"
                           :arguments [:map [:user :string]]
                           :handler (fn [{:keys [user]}] (cl-format nil "Hello, ~a" user))}}})))
  (call :initialize nil) ;=>>
  {:protocalVersion string?}
  (call :notifications/initialized nil) ;=>
  nil
  (call :ping nil) ;=>
  {}
  (call :prompts/list {}) ;=>>
  []
  (call :prompts/get {:name "hello" :arguments {:user "robert"}}) ;=>
  "Hello, robert")
                 
