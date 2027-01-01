;;;; Terminal output for the interactive shell

(in-package #:cclsh)

(setf *presentation-variable* 'clinedi:*presentation-enabled*
      *job-fresh-line* 'terminal-fresh-line
      *job-error-text* (lambda (text) (ansi-colorize text :red)))

(defparameter *semantic-prompt-markers-enabled* t
  "Emit OSC 133 prompt lifecycle markers on interactive terminal output.")

(defvar *semantic-command-marker-active* nil
  "True while an interactive command awaits its command-finished marker.")

(defun terminal-semantic-marker (marker &optional (status 0))
  "Return Clinedi's OSC 133 sequence for MARKER and STATUS."
  (clinedi:semantic-prompt-marker-sequence marker :status status))

(defun terminal-write-semantic-marker
    (marker &optional (status 0) (stream *standard-output*)
             (enabled-p (and *semantic-prompt-markers-enabled*
                             (terminal-output-tty-p))))
  "Write and flush one OSC 133 MARKER to STREAM when terminal output permits it."
  (when enabled-p
    (write-string (terminal-semantic-marker marker status) stream)
    (force-output stream))
  (values))

(defun terminal-finish-semantic-command
    (&optional (status 0) (stream *standard-output*)
               (enabled-p (and *semantic-prompt-markers-enabled*
                               (terminal-output-tty-p))))
  "Emit the active command's OSC 133 completion marker exactly once."
  (when *semantic-command-marker-active*
    (terminal-write-semantic-marker ':command-finished status stream enabled-p)
    (setf *semantic-command-marker-active* nil))
  (values))

(defun terminal-colorize (text color &key bold)
  "Colorize TEXT only for terminal presentation output."
  (if (terminal-output-tty-p)
      (ansi-colorize text color :bold bold)
      text))

(defun terminal-fresh-line ()
  "Ensure the next output starts at column 0 of a fresh line. On a
   terminal this uses the fish trick: print a reverse video return
   marker followed by a line of spaces and a carriage return. When the
   previous output ended mid-line the spaces wrap, leaving the marker
   visible; at column 0 the next write simply overwrites it. Off
   terminals this falls back to FRESH-LINE."
  (if (terminal-output-tty-p)
      (multiple-value-bind (rows columns)
          (terminal-size)
        (declare (ignore rows))
        (write-string (ansi-reverse-video "⏎"))
        (loop repeat (max 0 (- columns 2))
              do (write-char #\space))
        (write-char #\return)
        (write-string (ansi-clear-line-right))
        (force-output))
      (fresh-line))
  (values))

(defun shell-quit (status)
  "Signal registered jobs and exit with STATUS. If the final flush fails
because a reader closed the pipe, exit without entering the debugger."
  (terminal-finish-semantic-command status)
  (jobs--signal-exit)
  #+ccl
  (quit status :error-handler (lambda (condition)
                                (declare (ignore condition))
                                (external-call "_exit" :int status)))
  #+sbcl
  (quit status))

(defvar *jobs-exit-warned* nil
  "True after a warning about stopped jobs.")

(defvar *jobs-exit-confirmed* nil
  "True if the previous command produced a warning about stopped jobs.")

(defun jobs-stopped-p ()
  "True when the job table holds a stopped job."
  (and (find-if (lambda (job)
                  (eq (job-refresh job) ':stopped))
                *jobs*)
       t))

(defun jobs-exit-blocked-p ()
  "Warn about stopped jobs and return true if the user must confirm the exit."
  (cond ((not (jobs-stopped-p))
         nil)
        (*jobs-exit-confirmed*
         nil)
        (t
         (format *error-output* "~a~%"
                 (ansi-colorize "cclsh: there are stopped jobs" ':red))
         (force-output *error-output*)
         (setf *jobs-exit-warned* t)
         t)))
