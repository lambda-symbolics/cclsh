(defsystem "cclsh"
  :version "2.1.0"
  :author "Lukáš Hozda"
  :license "ISC"
  :encoding :utf-8
  :description "Run Unix commands and pipelines from Common Lisp"
  :depends-on (#+sbcl "bordeaux-threads"
               #+sbcl "sb-cltl2"
               #+sbcl "sb-posix"
               #+sbcl "trivial-gray-streams"
               #+sbcl "cffi")
  :in-order-to ((test-op (test-op "cclsh/tests")))
  :components
  ((:module "source"
    :serial t
    :components (#+sbcl (:file "sbcl/compat")
                 (:file "package")
                 (:file "session-state")
                 (:file #+ccl "environment" #+sbcl "sbcl/environment")
                 (:file #+ccl "process" #+sbcl "sbcl/process")
                 (:file #+ccl "terminal" #+sbcl "sbcl/terminal")
                 (:file "command")
                 (:file "jobs")
                 (:file "glob")
                 (:file "pipeline")))))

(defsystem "cclsh/tests"
  :depends-on ("cclsh")
  :components ((:file "tests/library"))
  :perform (test-op (op system)
             (uiop:symbol-call :cclsh-tests :check-library)))

(defsystem "cclsh/shell"
  :description "The interactive CCLSH shell and script interpreter"
  :license "ISC"
  :encoding :utf-8
  :depends-on ("cclsh" "clinedi" "colordiff" "structlisp")
  :pathname "source/"
  :serial t
  :components ((:file "shell-package")
               (:file "presentation")
               (:file #+ccl "prewarm" #+sbcl "sbcl/prewarm")
               (:file "lexer")
               (:file "expand")
               (:file "highlight")
               (:file "history")
               (:file "prompt")
               (:file "directory")
               (:file "complete")
               (:file "edit")
               (:file "builtins")
               (:file "manual")
               (:file "line-editor")
               (:file "dispatch")
               (:file "main")
               #+sbcl (:file "sbcl/session-server")))
