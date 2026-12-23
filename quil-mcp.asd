;;;; quil-mcp.asd

(asdf:defsystem #:quil-mcp
  :description "MCP server exposing Rigetti's quilc compiler and QVM simulator, IBM Quantum and Quantum Inspire as tools for LLM agents."
  :version "0.4.0"
  :license "Apache-2.0"
  :depends-on (#:com.inuoe.jzon #:cl-quil #:qvm #:sb-posix)
  :serial t
  :components ((:file "quil-mcp")           ; MCP protocol, local tools
               (:file "http")               ; curl, private files, small helpers
               (:file "circuit")            ; Quil -> native circuit -> QASM/cQASM
               (:file "sampler")            ; local targets: qvm, qvm-noisy
               (:file "ibm")                ; IBM Quantum
               (:file "quantum-inspire")    ; Quantum Inspire
               (:file "targets")            ; the run_circuit family of tools
               (:file "ml"))                ; training tools, through quil-ml
  :in-order-to ((asdf:test-op (asdf:test-op #:quil-mcp/tests))))

(asdf:defsystem #:quil-mcp/tests
  :description "Offline tests; they use no credentials and no network."
  :license "Apache-2.0"
  :depends-on (#:quil-mcp)
  :components ((:file "tests"))
  :perform (asdf:test-op (o c) (uiop:symbol-call '#:quil-mcp '#:run-tests)))
