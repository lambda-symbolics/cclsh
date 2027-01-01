;;;; Interactive shell extensions

(in-package #:cclsh)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (import '(clinedi:*presentation-enabled* clinedi:ansi-colorize
            clinedi:ansi-reverse-video clinedi:ansi-cursor-up
            clinedi:ansi-cursor-column clinedi:ansi-cursor-hide
            clinedi:ansi-cursor-show clinedi:ansi-clear-below
            clinedi:ansi-clear-line-right clinedi:ansi-clear-screen
            clinedi:ansi-strip clinedi:ansi-display-width))
  (cl:export '(main shell-toplevel *cclsh-version* *cclsh-build-commit*
               *cclsh-build-clinedi-commit* *cclsh-build-structlisp-commit*
               *cclsh-build-cl-colorist-commit* *cclsh-build-colorlisp-commit*
               *cclsh-build-colordiff-commit* *argv* *directory-change-hooks*
               *prompt-function* *line-editor-keymap* *line-editor-word-delimiter-mode-p*
               *line-editor-word-delimiters* *semantic-prompt-markers-enabled*
               prompt-default cd directory-change-hook-add directory-change-hook-remove
               zoxide-setup z zi exit rehash commands help edit export unset
               config-directory quicklisp-setup)))

(defpackage #:cclsh-user
  (:use #:cl #+ccl #:ccl #+sbcl #:cclsh.ccl #:cclsh)
  #+sbcl (:local-nicknames (#:ccl #:cclsh.ccl))
  (:shadowing-import-from #:cclsh
                          #:run
                          #:cmd
                          #:pipe
                          #:capture
                          #:seq
                          #:all
                          #:any
                          #:cd
                          #:exit
                          #:rehash
                          #:commands
                          #:help
                          #:edit
                          #:jobs
                          #:disown
                          #:fg
                          #:bg
                          #:export
                          #:unset
                          #:getenv
                          #:setenv
                          #:command
                          #:defcommand)
  (:documentation "The package command lines and startup.lisp are evaluated in."))
