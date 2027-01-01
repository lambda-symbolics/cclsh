;;;; Pathname expansion for GLOB and shell words

(in-package #:cclsh)

(defun home-directory ()
  "Return the home directory as a string without a trailing slash."
  (let ((home (or (getenv "HOME")
                  (namestring (user-homedir-pathname)))))
    (if (string= home "/")
        home
        (string-right-trim "/" home))))

(defun tilde-expand (word)
  "Expand a leading ~ in WORD to the home directory."
  (cond ((string= word "~")
         (home-directory))
        ((and (> (length word) 1)
              (char= (char word 0) #\~)
              (char= (char word 1) #\/))
         (concatenate 'string (home-directory) (subseq word 1)))
        (t
         word)))


;;; Environment variables

(defun variable-name-char-p (char)
  "True when CHAR may appear in an environment variable name."
  (or (alphanumericp char) (char= char #\_)))

(defun variable-reference (text index)
  "Parse a $NAME or ${NAME} reference in TEXT at INDEX (at the $).
   Returns (values expansion next-index), or (values nil nil) when the
   $ does not start a reference. Unset variables expand to an empty
   string."
  (let ((length (length text)))
    (cond ((>= (1+ index) length)
           (values nil nil))
          ((char= (char text (1+ index)) #\{)
           (let ((close (position #\} text :start (+ index 2))))
             (if close
                 (values (or (getenv (subseq text (+ index 2) close)) "")
                         (1+ close))
                 (values nil nil))))
          ((and (variable-name-char-p (char text (1+ index)))
                (not (digit-char-p (char text (1+ index)))))
           (let ((end (or (position-if-not #'variable-name-char-p text
                                           :start (1+ index))
                          length)))
             (values (or (getenv (subseq text (1+ index) end)) "") end)))
          (t
           (values nil nil)))))

(defun variable-expand (text &key keep-escapes)
  "Expand $NAME and ${NAME} references in TEXT. A backslash escapes the
   following character; with KEEP-ESCAPES the backslash itself is kept
   in the output so a later pass can still honor it."
  (with-output-to-string (expanded)
    (let ((index  0)
          (length (length text)))
      (loop while (< index length)
            do (let ((char (char text index)))
                 (cond ((and (char= char #\\) (< (1+ index) length))
                        (when keep-escapes
                          (write-char #\\ expanded))
                        (write-char (char text (1+ index)) expanded)
                        (incf index 2))
                       ((char= char #\$)
                        (multiple-value-bind (expansion next)
                            (variable-reference text index)
                          (cond (expansion
                                 (write-string expansion expanded)
                                 (setf index next))
                                (t
                                 (write-char char expanded)
                                 (incf index)))))
                       (t
                        (write-char char expanded)
                        (incf index))))))))

(defun escape-remove (text)
  "Remove backslash escapes from TEXT, keeping the escaped characters."
  (with-output-to-string (clean)
    (let ((index  0)
          (length (length text)))
      (loop while (< index length)
            do (let ((char (char text index)))
                 (cond ((and (char= char #\\) (< (1+ index) length))
                        (write-char (char text (1+ index)) clean)
                        (incf index 2))
                       (t
                        (write-char char clean)
                        (incf index))))))))


;;; Globbing

(defun glob-pattern-p (text)
  "True when TEXT contains an unescaped * or ? wildcard."
  (loop with index = 0
        while (< index (length text))
        do (let ((char (char text index)))
             (cond ((char= char #\\)
                    (incf index 2))
                   ((member char '(#\* #\?))
                    (return t))
                   (t
                    (incf index))))
        finally (return nil)))

(defun glob-match-p (pattern name)
  "Match NAME against PATTERN with * and ? wildcards. A backslash in
   PATTERN escapes the next character. Hidden names only match when the
   pattern itself starts with a literal dot."
  (let ((pattern-length (length pattern))
        (name-length (length name))
        (pattern-index 0)
        (name-index 0)
        (star-rest nil)
        (star-end 0))
    (when (and (plusp name-length)
               (char= (char name 0) #\.)
               (not (and (plusp pattern-length) (char= (char pattern 0) #\.))))
      (return-from glob-match-p nil))
    ;; On a mismatch, let the last star consume one more character.
    (loop for token = (when (< pattern-index pattern-length)
                        (char pattern pattern-index))
          for escaped-p = (eql token #\\)
          while (< name-index name-length)
          do (cond ((eql token #\*)
                    (setf star-rest (incf pattern-index)
                          star-end name-index))
                   ((if escaped-p
                        (and (< (1+ pattern-index) pattern-length)
                             (char= (char pattern (1+ pattern-index))
                                    (char name name-index)))
                        (or (eql token #\?) (eql token (char name name-index))))
                    (incf pattern-index (if escaped-p 2 1))
                    (incf name-index))
                   (star-rest
                    (setf pattern-index star-rest
                          name-index (incf star-end)))
                   (t (return-from glob-match-p nil))))
    (loop while (and (< pattern-index pattern-length)
                     (char= (char pattern pattern-index) #\*))
          do (incf pattern-index))
    (= pattern-index pattern-length)))

(defun path-exists-p (path)
  "True when PATH names an existing file or directory."
  (not (null (ignore-errors (probe-file path)))))

(defun directory-exists-p (path)
  "True when PATH names an existing directory."
  (let ((found (ignore-errors (probe-file path))))
    (and found (pathname-directory-form-p found) t)))

(defun directory-entry-names (directory)
  "List the entry names in DIRECTORY (a string; empty means the current
   directory). Returns (values file-names directory-names)."
  (let* ((base    (cond ((string= directory "")
                         "./")
                        ((char= (char directory (1- (length directory))) #\/)
                         directory)
                        (t
                         (concatenate 'string directory "/"))))
         (wild    (merge-pathnames (make-pathname :name ':wild :type ':wild) base))
         (entries (ignore-errors
                    #+ccl
                    (directory wild :directories t :files t :follow-links nil)
                    #+sbcl
                    (directory wild :resolve-symlinks nil))))
    (let ((files          nil)
          (subdirectories nil))
      (dolist (entry entries)
        ;; Native namestrings avoid CCL's backslash quoting of wild
        ;; characters, so a file literally named st*ar.txt lists as
        ;; itself rather than as st\*ar.txt.
        (let* ((native  (ignore-errors
                          (ccl:native-translated-namestring entry)))
               (trimmed (and native (string-right-trim "/" native)))
               (name    (and trimmed
                             (subseq trimmed
                                     (1+ (or (position #\/ trimmed
                                                       :from-end t)
                                             -1))))))
          (when (and name (plusp (length name)))
            (if (pathname-directory-form-p entry)
                (push name subdirectories)
                (push name files)))))
      (values files subdirectories))))

(defun glob--split-segments (pattern)
  "Split PATTERN on slashes, dropping empty segments."
  (loop with segments = nil
        with start = 0
        for slash = (position #\/ pattern :start start)
        do (let ((piece (subseq pattern start slash)))
             (when (plusp (length piece))
               (push piece segments))
             (if slash
                 (setf start (1+ slash))
                 (return (nreverse segments))))))

(defun glob--join (prefix name)
  "Join a path PREFIX and an entry NAME with a slash as needed."
  (cond ((string= prefix "")
         name)
        ((string= prefix "/")
         (concatenate 'string "/" name))
        (t
         (concatenate 'string prefix "/" name))))

(defun glob--expand-segment (prefixes segment last-segment-p)
  "Expand one path SEGMENT against each prefix in PREFIXES."
  (loop for prefix in prefixes
        append
        (if (glob-pattern-p segment)
            (multiple-value-bind (files subdirectories)
                (directory-entry-names prefix)
              (loop for name in (if last-segment-p
                                    (append files subdirectories)
                                    subdirectories)
                    when (glob-match-p segment name)
                      collect (glob--join prefix name)))
            (let ((candidate (glob--join prefix (escape-remove segment))))
              (if (if last-segment-p
                      (path-exists-p candidate)
                      (directory-exists-p candidate))
                  (list candidate)
                  nil)))))

(defun glob-expand (pattern)
  "Expand PATTERN against the filesystem. Returns a sorted list of
   matching path strings, or NIL when nothing matches."
  (let* ((absolute (and (plusp (length pattern))
                        (char= (char pattern 0) #\/)))
         (segments (glob--split-segments pattern))
         (prefixes (list (if absolute "/" ""))))
    (loop for (segment . remaining) on segments
          do (setf prefixes (glob--expand-segment prefixes segment (null remaining)))
          while prefixes)
    (sort (remove-duplicates prefixes :test #'string=) #'string<)))

(defun word-expand (text)
  "Expand a bare word: tilde, variables, then globbing. Returns a list
   of resulting words since a glob may produce several."
  (let* ((tilded   (tilde-expand text))
         (expanded (variable-expand tilded :keep-escapes t)))
    (if (glob-pattern-p expanded)
        (or (glob-expand expanded)
            (list (escape-remove expanded)))
        (list (escape-remove expanded)))))

(defun glob (&rest patterns)
  "Expand string PATTERNS into one flat argument list.

Expand tildes, environment variables, * and ? as in command mode.
Sort matches for each pattern and keep unmatched patterns as literal words."
  (loop for pattern in patterns
        do (check-type pattern string)
        append (word-expand pattern)))
