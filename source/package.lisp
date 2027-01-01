;;;; -- Package definitions --

(defpackage #:cclsh
  (:use #:cl)
  #+sbcl (:local-nicknames (#:ccl #:cclsh.ccl))
  (:import-from #+ccl #:ccl #+sbcl #:cclsh.ccl
                #:run-program
                #:external-process-status
                #:external-process-id
                #:external-process-input-stream
                #:external-process-output-stream
                #:current-directory
                #:quit
                #:process-run-function
                #:make-external-format
                #:external-call
                #:*break-hook*
                #:*command-line-argument-list*)
  (:shadow #:export)
  (:export #:command
           #:command-name
           #:command-function
           #:command-documentation
           #:command-arguments
           #:command-declarative-arguments-p
           #:command-argument
           #:command-argument-name
           #:command-argument-kind
           #:command-argument-value-type
           #:command-argument-required-p
           #:command-argument-repeating-p
           #:command-argument-short-name
           #:command-argument-long-name
           #:command-argument-documentation
           #:command-argument-choices
           #:command-argument-completion-function
           #:command-argument-metavariable
           #:command-argument-convert-p
           #:command-argument-converter
           #:command-argument-choice-values
           #:command-completion-context
           #:make-command-completion-context
           #:command-completion-context-command
           #:command-completion-context-argument
           #:command-completion-context-words
           #:command-completion-context-used-options
           #:command-completion-context-positional-index
           #:command-completion-context-options-enabled-p
           #:command-completion-context-prefix
           #:command-completion-context-buffer
           #:command-completion-context-cursor
           #:completion-candidate
           #:make-completion-candidate
           #:completion-candidate-p
           #:completion-candidate-insertion
           #:completion-candidate-display
           #:completion-candidate-description
           #:completion-candidate-kind
           #:command-arguments-context
           #:command-arguments-parse
           #:command-help-string
           #:command-print-help
           #:defcommand
           #:run
           #:cmd
           #:pipe
           #:capture
           #:glob
           #:seq
           #:all
           #:any
           #:*last-status*
           #:jobs
           #:disown
           #:fg
           #:bg
           #:getenv
           #:setenv
           #:env
           #:environment-variables
           #:terminal-name
           #:shell-error
           #:command-not-found-error
           #:command-not-found-name
           #:command-argument-error
           #:pipeline-syntax-error)
  (:documentation "A library for running Unix commands and pipelines from Common Lisp."))

(in-package #:cclsh)

(defvar *argv* nil
  "Argument vector of the running cclsh script, or NIL outside script mode.
The first element is the script path and the remaining elements are the
arguments supplied after it.")
