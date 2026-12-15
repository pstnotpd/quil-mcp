;;;; quil-mcp.asd

(asdf:defsystem #:quil-mcp
  :description "MCP server exposing Rigetti's quilc compiler and QVM simulator as tools for LLM agents."
  :version "0.1.0"
  :license "Apache-2.0"
  :depends-on (#:com.inuoe.jzon #:cl-quil #:qvm)
  :components ((:file "quil-mcp")))
