(ns clmcp.mcp
  "MCP"
  (:require
    [malli.core :as m]
    [selmer.parser :refer [render]]))

;; MCP specification
;; https://modelcontextprotocol.io/specification/2025-06-18

(def Argument
  "Schema for a MCP argument"
  [:map
   [:name :string]
   [:type :string]
   [:required {:optional true} :boolean]])

(def Arguments
  [:sequential Argument])

(def Prompt
  "Schema for a MCP prompt"
  [:map
   [:name :string]
   [:title {:optional true} :string]
   [:description {:optional true} :string]
   [:arguments Arguments]])

(defn prompt-errors
  "returns errors (in a map) for a given prompt, nil for none"
  [prom]
  (m/explain Prompt prom))

^:rct/test
(comment
  (prompt-errors {:name "foo" :arguments [{:name "arg1" :type "string"}]}) ;=>
  nil
  )

(defn json-type->type
  [type]
  (case type
    "number"  number?
    "object"  :map
    "null"    :nil
    "integer" :int
    (keyword type)))

(defn arguments->schema
  "returns a malli schema for json style arguments"
  [arguments]
  (->> arguments
       (mapv (fn [{:keys [name type required]}]
               [(keyword name) {:optional (not required)}
                (json-type->type type)]))
       (into [:map])))

(defn prompt
  "returns a new prompt of `name`,
    - `arguments` a malli schema for the prompt
    - `template` a selmer template"
  [{:keys [arguments template] :as m}]
  (let [schema (arguments->schema arguments)
        render (partial render template)]
    (assoc m :handler
           (fn [arg-map]
             (if (m/validate schema arg-map)
               (render arg-map)
               (throw (ex-info "Arguments does not conform to schema"
                               (merge {:error/reason :invalid-params}
                                      (m/explain schema arg-map)))))))))

(defn prompt-data [prompt]
  (dissoc prompt :template :handler))

(defn call-prompt [p arguments]
  ((:handler p) arguments))

^:rct/test
(comment
  (arguments->schema [{:name "user" :type "string" :required true}
                      {:name "age" :type "number"}]) ;=>>
  [:map [:user {:optional false} :string] [:age {:optional true}]]
  ;;prompt returns an McpObject and is callable
  (def p (prompt {:name "hello"
                  :arguments [{:name "user" :type "string" :required true}]
                  :template "Hello, {{user}}"}))
  (prompt-data p) ;=>>
  {:name "hello"
   :arguments [{}]}
  (call-prompt p {:user "Robert"}) ;=>
  "Hello, Robert"
  (call-prompt p {}) ;throws=>>
  {:error/data {:error/reason :invalid-params}}
 )

(def Tool
  "Schema for a MCP tool"
  [:map
   [:name :string]
   [:inputSchema [:map
                  [:properties
                   [:map-of
                    :keyword
                    [:map
                     [:type :string]
                     [:description {:optional true} :string]]]]
                  [:required {:optional true} [:sequential :string]]]]
   [:function fn?]])

(defn tool-errors
  "return errors in tool, return nil if ok"
  [tool]
  (m/explain Tool tool))

^:rct/test
(comment
  (tool-errors {:name "inc"
                :inputSchema {:properties {:n {:type "string"}} :required ["n"]}
                :function inc}) ;=>
  nil
  )

(defn tool-data [tool]
  (-> tool (dissoc :function :handler) (assoc-in [:inputSchema :type] "object")))

(defn json-schema->schema
  "returns a schema from *Schema of mcp"
  [{:keys [properties required]}]
  (let [required (set required)]
    (->> (for [[name {:keys [type]}] properties]
           [(keyword name) {:optional (not (contains? required name))} (json-type->type type)])
         (into [:map]))))

(defn tool
  [{:keys [name inputSchema function] :as m}]
  (let [arg-map (json-schema->schema inputSchema)]
    (assoc m :handler
           (fn [argument]
             (if (m/validate arg-map argument)
               (function argument)
               (throw (ex-info "Tool arguments error"
                               (merge {:error/reason :invalid-params
                                       :name name}
                                      (m/explain arg-map argument)))))))))

^:rct/test
(comment
  (def prop {:properties {"n" {:type "number"} "s" {:type "string"}} :required ["n"]})
  (json-schema->schema prop) ;=>>
  [:map [:n] [:s {:optional true} :string]]
  ;;tool-data regulate tool into mcp specification
  (tool-data (tool {:name "inc" :inputSchema prop})) ;=>>
  {:name "inc" :inputSchema {:type "object"}})

(defn tool-call [tool argument]
  ((:handler tool) argument))

^:rct/test
(comment
  (def tool-desc {:name "inc"
                  :inputSchema {:properties {:n {:type "number"}} :required ["n"]}
                  :function (fn [{:keys [n]}] (inc n))})
  (tool-errors tool-desc) ;=>
  nil
  (tool-call (tool tool-desc) {:n 3}) ;=>
  4
  )

(defn method-resolver
  "returns a method-resolver from map `state`"
  ([state]
   (method-resolver state nil))
  ([state tool-env]
   (letfn [(locator [root] (or (some->> (get state root) vals) []))]
     {:initialize (constantly {:protocolVersion "2024-11-05"
                               :capabilities {:prompts {}
                                              :tools {}}
                               :serverInfo {:name "clmcp" :version "0.1.0"}})
      :notifications/initialized (constantly nil)
      :ping (constantly {})
      :prompts/list 
      (fn [_params]
        {:prompts (->> (locator :prompts) (map prompt-data))})
      :prompts/get
      (fn [{:keys [name arguments]}]
        (if-let [p (get-in state [:prompts name])]
          {:messages [{:role "user", :content {:type "text" :text (call-prompt p arguments)}}]}
          (throw (ex-info "Unknown prompt" {:error/reason :invalid-params :name name}))))
      :tools/list
      (fn [_params]
        {:tools (->> (locator :tools) (map tool-data))})
      :tools/call
      (fn [{:keys [name arguments]}]
        (if-let [t (get-in state [:tools name])]
          (try
            (let [rslt ((:handler t) (merge arguments tool-env))]
              {:content [{:type "text" :text (pr-str rslt)}]})
            (catch Exception e
              {:content [{:type "text" :text (ex-message e)}] :isError true}))
          (throw (ex-info "Unknown tool" {:error/reason :invalid-params :name name}))))})))

(defn call-method 
  "call in a method-table with `method-name` and `arguments`"
  [table method-name arguments]
  (if-let [f (get table method-name)]
    (if arguments (f arguments) (f))
    (throw (ex-info "Invalid method" {:method method-name :error/reason :invalid-request}))))

^:rct/test
(comment
  ;;method-table calling
  (def call
    (partial call-method
             (method-resolver
              {:prompts {"hello" (prompt {:name "hello"
                                          :arguments [{:name "user" :type "string"}]
                                          :template "Hello, {{user}}"})}
               :tools {"merge" (tool {:name "merge"
                                      :inputSchema {:properties {"a" {:type "object"}
                                                                 "b" {:type "object"}}
                                                    :required ["a", "b"]}
                                      :function (fn [{:keys [a b]}] (merge a b))} )}})))
  (call :initialize nil) ;=>>
  {:protocolVersion string?}
  (call :notifications/initialized nil) ;=>
  nil
  (call :ping nil) ;=>
  {}
  ;;test prompts
  (call :prompts/list {}) ;=>>
  {:prompts [{:name "hello"}]}
  (call :prompts/get {:name "hello" :arguments {:user "robert"}}) ;=>>
  {:messages [{:role "user" :content {:text "Hello, robert"}}]}
  ;;test tools
  (call :tools/list {}) ;=>>
  {:tools [{:name "merge"}]}
  (call :tools/call {:name "merge" :arguments {:a {:foo 3} :b {:bar 4}}}) ;=>
  {:content [{:type "text" :text "{:foo 3, :bar 4}"}]}
  )
