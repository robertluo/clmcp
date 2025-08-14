(ns clmcp.mcp
  "MCP"
  (:require
    [malli.core :as m]
    [malli.json-schema :as json-schema]
    [clj-yaml.core :as yaml]
    [clojure.java.io :as io]
    [clojure.edn :as edn]
    [selmer.parser :refer [render]]))

;; MCP specification
;; https://modelcontextprotocol.io/specification/2025-06-18

(defprotocol McpObject
  (-data [obj]
    "returns the data conform to mcp"))

(defn arguments->schema
  "returns a malli schema for json style arguments"
  [arguments]
  (->> arguments
       (mapv (fn [{:keys [name type required]}]
               [(keyword name) {:optional (not required)} (case type "number" number? (keyword type))]))
       (into [:map])))

(defn prompt
  "returns a new prompt of `name`,
    - `arg-schema` a malli schema for the prompt
    - `template` a selmer template"
  [{:keys [arguments template] :as m}]
  (let [schema (arguments->schema arguments)
        render (partial render template)]
    (reify
      McpObject
      (-data [_]
        (dissoc m :template))
      clojure.lang.IFn
      (invoke [_ arg-map]
        (if (m/validate schema arg-map)
          (render arg-map)
          (throw (ex-info "Arguments does not conform to schema"
                          (m/explain arguments arg-map))))))))

(defn ^:impure yaml->prompt!
  [s]
  (-> (yaml/parse-string s) prompt))

^:rct/test
(comment
  (arguments->schema [{:name "user" :type "string" :required true}
                      {:name "age" :type "number"}]) ;=>>
  [:map [:user {:optional false} :string] [:age {:optional true}]]
  ;;prompt returns an McpObject and is callable
  (def p (prompt {:name "hello" :arguments [{:name "user" :type "string" :required true}] :template "Hello, {{user}}"}))
  (-data p) ;=>>
  {:name "hello"
   :arguments [{}]}
  (p {:user "Robert"}) ;=>
  "Hello, Robert"
  (p {}) ;throws=>>
  {}
  ;;yaml
  (def p2 (-> (io/resource "prompts/hello.yaml") (slurp) (yaml->prompt!)))
  (-data p2) ;=>>
  {:description some?})

(defn method-resolver
  "returns a method-resolver from map `state`"
  [state]
  {:initialize (constantly {:protocolVersion "2025-06-18"
                            :capabilities {:prompts {}}
                            :serverInfo {:name "clmcp" :version "0.1.0"}})
   :notifications/initialized (constantly nil)
   :ping (constantly {})
   :prompts/list 
   (fn [_params]
     {:prompts (or (some->> (get state :prompts) vals (map -data)) [])})
   :prompts/get
   (fn [{:keys [name arguments]}]
     (if-let [p (get-in state [:prompts name])]
       {:messages [{:role "user", :content {:type "text" :text (p arguments)}}]}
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
       {:prompts {"hello" (prompt {:name "hello"
                                   :arguments [{:name "user" :type "string"}]
                                   :template "Hello, {{user}}"})}})))
  (call :initialize nil) ;=>>
  {:protocolVersion string?}
  (call :notifications/initialized nil) ;=>
  nil
  (call :ping nil) ;=>
  {}
  (call :prompts/list {}) ;=>>
  {:prompts [{:name "hello"}]}
  (call :prompts/get {:name "hello" :arguments {:user "robert"}}) ;=>>
  {:messages [{:role "user" :content {:text "Hello, robert"}}]})
