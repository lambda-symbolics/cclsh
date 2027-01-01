;;;; Command line expansion

(in-package #:cclsh)

(defun implicit-directory-path-p (path)
  "True when PATH has the explicit shape required for an implicit cd.

Like fish, cclsh accepts .., absolute paths, paths beginning with ./ or ../,
and paths ending in a slash. A bare directory name remains a command name
unless completion adds its trailing slash."
  (let ((length (length path)))
    (and (plusp length)
         (or (string= path "..")
             (char= (char path 0) #\/)
             (and (>= length 2)
                  (char= (char path 0) #\.)
                  (char= (char path 1) #\/))
             (and (>= length 3)
                  (char= (char path 0) #\.)
                  (char= (char path 1) #\.)
                  (char= (char path 2) #\/))
             (char= (char path (1- length)) #\/)))))

(defun implicit-directory-path (words)
  "Return WORDS' sole explicit directory path, or NIL.

Command expansion may turn one source word into several glob matches, so an
implicit directory change is safe only when the final command has one word."
  (when (and (consp words)
             (null (rest words))
             (implicit-directory-path-p (first words))
             (directory-exists-p (first words)))
    (first words)))

;;; Lisp substitution

(defun lisp-substitution--inner (text)
  "Strip the delimiters from a :lisp token TEXT: a leading ( or $( and
   the closing paren when present."
  (let* ((start (if (char= (char text 0) #\$) 2 1))
         (end   (if (and (> (length text) start)
                         (char= (char text (1- (length text))) #\)))
                    (1- (length text))
                    (length text))))
    (subseq text start end)))

(defun lisp-substitution--forms (inner)
  "Read all forms from the substitution body INNER."
  (let ((forms    nil)
        (position 0)
        (eof      (list nil)))
    (loop
      (multiple-value-bind (form next)
          (read-from-string inner nil eof :start position)
        (when (eq form eof)
          (return (nreverse forms)))
        (push form forms)
        (setf position next)))))

(defun lisp-substitution-value (text)
  "Evaluate the :lisp substitution TEXT and return its value. The
   outer parens are shell delimiters: a single form inside evaluates
   as written, so (*balls*) is the variable *balls*, while several
   forms become one function call, so (+ 1 2) applies +."
  (let ((forms (lisp-substitution--forms (lisp-substitution--inner text))))
    (cond ((null forms)
           nil)
          ((null (rest forms))
           (eval (first forms)))
          (t
           (eval forms)))))

(defun lisp-substitution-words (text)
  "Expand a standalone :lisp substitution into argument words: NIL
   vanishes, a proper list splices into several words, anything else
   is one PRINC-TO-STRINGed word."
  (let ((value (lisp-substitution-value text)))
    (cond ((null value)
           nil)
          ((and (listp value)
                (ignore-errors (list-length value)))
           (mapcar #'princ-to-string value))
          (t
           (list (princ-to-string value))))))

;;; Word level expansion

(defun quote-strip (text)
  "Remove the surrounding quotes from a quote token's TEXT."
  (let ((length (length text)))
    (if (and (>= length 2)
             (char= (char text (1- length)) (char text 0)))
        (subseq text 1 (1- length))
        (subseq text 1))))

(defun double-quote-expand (text)
  "Expand the inside of a double-quoted TEXT (quotes already removed):
   variables expand, a backslash escapes $, \", backslash and backquote
   and stays literal before anything else."
  (with-output-to-string (expanded)
    (let ((index  0)
          (length (length text)))
      (loop while (< index length)
            do (let ((char (char text index)))
                 (cond ((and (char= char #\\)
                             (< (1+ index) length)
                             (find (char text (1+ index)) "$\"\\`"))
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

(defun token-expand (source token)
  "Expand TOKEN into its literal argument text, without globbing.
   Inside a larger word a :lisp substitution concatenates: NIL becomes
   an empty string, other values PRINC-TO-STRING."
  (let ((text (token-text source token)))
    (ecase (token-type token)
      (:word         (escape-remove (variable-expand (tilde-expand text))))
      (:double-quote (double-quote-expand (quote-strip text)))
      (:single-quote (quote-strip text))
      (:lisp         (let ((value (lisp-substitution-value text)))
                       (if (null value)
                           ""
                           (princ-to-string value)))))))


;;; Argument groups

(defun token-groups (tokens)
  "Split TOKENS into argument groups separated by whitespace."
  (let ((groups  nil)
        (current nil))
    (dolist (token tokens)
      (if (eq (token-type token) ':space)
          (when current
            (push (nreverse current) groups)
            (setf current nil))
          (push token current)))
    (when current
      (push (nreverse current) groups))
    (nreverse groups)))

(defun group-expand (source group)
  "Expand one argument GROUP into a list of words. A single bare word
   may glob into several words, a standalone :lisp substitution may
   splice or vanish, and mixed groups concatenate into exactly one."
  (cond ((and (null (rest group))
              (eq (token-type (first group)) ':word))
         (word-expand (token-text source (first group))))
        ((and (null (rest group))
              (eq (token-type (first group)) ':lisp))
         (lisp-substitution-words (token-text source (first group))))
        (t
         (list (apply #'concatenate 'string
                      (mapcar (lambda (token)
                                (token-expand source token))
                              group))))))

(defun command-line-words (line)
  "Lex LINE and expand it into the final list of argument words."
  (loop for group in (token-groups (lex-command-line line))
        append (group-expand line group)))
