(ns clmcp.mcp)

(def method-table
  {:initialize (constantly {:protocalVersion "2025-03-26"
                            :capabilities {}
                            :serverInfo {:name "clmcp" :version "0.1.0"}})
   :initialized (constantly nil)
   :ping (constantly {})})
                 
