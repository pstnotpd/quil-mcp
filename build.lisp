;;;; build.lisp -- build the standalone quil-mcp executable
;;;;
;;;; Usage (from this directory):
;;;;   sbcl --non-interactive --load build.lisp

(unless (find-package '#:ql)
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

(defparameter *here*
  (make-pathname :name nil :type nil :defaults (or *load-truename* *default-pathname-defaults*)))

;; Find quil-mcp.asd in this directory even when the checkout is not under
;; ~/quicklisp/local-projects. Quicklisp fetches the dependencies.
(pushnew *here* asdf:*central-registry* :test #'equal)
(ql:quickload :quil-mcp :silent t)

;; QUIL_MCP_OUT names the output file (quil-mcp.sh uses "quil-mcp.new" and then
;; renames it over quil-mcp, so running servers keep their old binary).
;; :TYPE NIL matters: without it MERGE-PATHNAMES would inherit ".lisp"
;; and the executable would overwrite the source file.
(sb-ext:save-lisp-and-die
 (merge-pathnames (or (uiop:getenv "QUIL_MCP_OUT") "quil-mcp")
                  (make-pathname :name nil :type nil :defaults *here*))
 :executable t
 :toplevel #'quil-mcp:main
 :save-runtime-options nil)
