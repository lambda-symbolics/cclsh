;;;; -- Lexers --
;;;
;;; Two small lexers over raw command lines: one for shell-style word
;;; splitting and one for Lisp forms. Both produce tokens covering the
;;; whole input so highlighting can recolor it span by span.

(in-package #:cclsh)

(defparameter *whitespace-characters* '(#\space #\tab #\newline #\return)
  "Characters treated as whitespace when splitting command lines.")

(defstruct (token (:constructor token-make (type start end)))
  "One lexed span of a command line."
  (type  ':word :type keyword)
  (start 0      :type fixnum)
  (end   0      :type fixnum))

(defun token-text (source token)
  "Return the substring of SOURCE covered by TOKEN."
  (subseq source (token-start token) (token-end token)))

(defun whitespace-char-p (char)
  "True when CHAR is considered whitespace."
  (and (member char *whitespace-characters*) t))

(defun lexer--line-comment-end (line start)
  "Index of the newline or return ending a line comment in LINE, or
   the length of LINE when the comment reaches the end of input."
  (or (position-if (lambda (char)
                     (or (char= char #\newline)
                         (char= char #\return)))
                   line :start start)
      (length line)))

(defun lisp-symbol-boundary-p (char)
  "True when CHAR terminates a Lisp atom."
  (or (whitespace-char-p char)
      (and (member char '(#\( #\) #\" #\; #\' #\` #\,)) t)))

(defun lexer--lisp-string-end (line start)
  "Return the end and closure status of the string at START in LINE."
  (let ((index  (1+ start))
        (length (length line)))
    (loop while (< index length)
          do (let ((char (char line index)))
               (cond ((char= char #\\)
                      (incf index (if (< (1+ index) length) 2 1)))
                     ((char= char #\")
                      (return-from lexer--lisp-string-end
                        (values (1+ index) t)))
                     (t
                      (incf index)))))
    (values length nil)))

(defun lexer--lisp-multiple-escape-end (line start)
  "Return the end and closure status of the |...| escape at START."
  (let ((index  (1+ start))
        (length (length line)))
    (loop while (< index length)
          do (let ((char (char line index)))
               (cond ((char= char #\\)
                      (incf index (if (< (1+ index) length) 2 1)))
                     ((char= char #\|)
                      (return-from lexer--lisp-multiple-escape-end
                        (values (1+ index) t)))
                     (t
                      (incf index)))))
    (values length nil)))

(defun lexer--lisp-block-comment-end (line start)
  "Return the end and closure status of the nested #|...|# comment at
   START."
  (let ((index  (+ start 2))
        (length (length line))
        (depth  1))
    (loop while (< index length)
          do (cond ((and (< (1+ index) length)
                         (char= (char line index) #\#)
                         (char= (char line (1+ index)) #\|))
                    (incf depth)
                    (incf index 2))
                   ((and (< (1+ index) length)
                         (char= (char line index) #\|)
                         (char= (char line (1+ index)) #\#))
                    (decf depth)
                    (incf index 2)
                    (when (zerop depth)
                      (return-from lexer--lisp-block-comment-end
                        (values index t))))
                   (t
                    (incf index))))
    (values length nil)))

(defun lexer--lisp-character-end (line start)
  "Return the end of the #\\ character literal at START in LINE."
  (let ((index  (+ start 2))
        (length (length line)))
    (when (< index length)
      (let ((first (char line index)))
        (incf index)
        (when (alphanumericp first)
          (loop while (and (< index length)
                           (not (lisp-symbol-boundary-p
                                 (char line index))))
                do (incf index)))))
    index))


;;; Command mode

(defun lex-command-line (line)
  "Lex LINE into :space, :word, :double-quote, :single-quote and :lisp
   tokens. Tokens cover the whole line; quote tokens include their
   quotes and :lisp tokens their delimiting parens (plus a leading $
   for the $(form) spelling). Returns (values tokens open) where OPEN
   is the type of an unterminated quote or substitution, or NIL."
  (let ((tokens nil)
        (index  0)
        (length (length line))
        (open   nil))
    (labels ((emit (type start end)
               (push (token-make type start end) tokens))

             (scan-whitespace (start)
               (loop while (and (< index length)
                                (whitespace-char-p (char line index)))
                     do (incf index))
               (emit ':space start index))

             (scan-quoted (start quote type)
               (incf index)
               (let ((closed nil))
                 (loop while (< index length)
                       do (let ((char (char line index)))
                            (cond ((and (char= quote #\") (char= char #\\))
                                   (incf index (if (< (1+ index) length) 2 1)))
                                  ((char= char quote)
                                   (incf index)
                                   (setf closed t)
                                   (return))
                                  (t
                                   (incf index)))))
                 (unless closed
                   (setf open type)))
               (emit type start index))

             (lisp-opener-p ()
               (or (char= (char line index) #\()
                   (and (char= (char line index) #\$)
                        (< (1+ index) length)
                        (char= (char line (1+ index)) #\())))

             (scan-lisp (start)
               (when (char= (char line index) #\$)
                 (incf index))
               (incf index)
               (let ((depth 1))
                 (loop while (and (< index length) (plusp depth))
                       do (let ((char (char line index)))
                            (cond ((char= char #\\)
                                   (incf index
                                         (if (< (1+ index) length) 2 1)))
                                  ((char= char #\|)
                                   (setf index
                                         (lexer--lisp-multiple-escape-end
                                          line index)))
                                  ((char= char #\")
                                   (setf index
                                         (lexer--lisp-string-end line index)))
                                  ((and (char= char #\#)
                                        (< (1+ index) length)
                                        (char= (char line (1+ index)) #\|))
                                   (setf index
                                         (lexer--lisp-block-comment-end
                                          line index)))
                                  ((and (char= char #\#)
                                        (< (1+ index) length)
                                        (char= (char line (1+ index)) #\\))
                                   (setf index
                                         (lexer--lisp-character-end
                                          line index)))
                                  ((char= char #\()
                                   (incf depth)
                                   (incf index))
                                  ((char= char #\))
                                   (decf depth)
                                   (incf index))
                                  ((char= char #\;)
                                   (setf index
                                         (lexer--line-comment-end line
                                                                  (1+ index))))
                                  (t
                                   (incf index)))))
                 (when (plusp depth)
                   (setf open ':lisp)))
               (emit ':lisp start index))

             (scan-word (start)
               (loop while (< index length)
                     do (let ((char (char line index)))
                          (cond ((char= char #\\)
                                 (incf index (if (< (1+ index) length) 2 1)))
                                ((or (whitespace-char-p char)
                                     (char= char #\")
                                     (char= char #\')
                                     (lisp-opener-p))
                                 (return))
                                (t
                                 (incf index)))))
               (emit ':word start index)))
      (loop while (< index length)
            do (let ((start index)
                     (char  (char line index)))
                 (cond ((whitespace-char-p char)
                        (scan-whitespace start))
                       ((char= char #\")
                        (scan-quoted start #\" ':double-quote))
                       ((char= char #\')
                        (scan-quoted start #\' ':single-quote))
                       ((lisp-opener-p)
                        (scan-lisp start))
                       (t
                        (scan-word start)))))
      (values (nreverse tokens) open))))


(defun command-word--background-ampersand-p (text)
  "True when a word TEXT ends in a background &: one unescaped & that
   is not part of a && pair."
  (let* ((length      (length text))
         (backslashes (loop for index downfrom (- length 2) to 0
                            while (char= (char text index) #\\)
                            count 1)))
    (and (plusp length)
         (char= (char text (1- length)) #\&)
         (evenp backslashes)
         (or (= length 1)
             (not (char= (char text (- length 2)) #\&))))))

(defun command-line-background-split (line)
  "Detect an unescaped trailing & on a command LINE. Returns (values
   line background) where LINE has the & removed when BACKGROUND is
   true. Escaped and quoted ampersands and && stay ordinary text."
  (multiple-value-bind (tokens open)
      (lex-command-line line)
    (let ((final (find-if (lambda (token)
                            (not (eq (token-type token) ':space)))
                          tokens
                          :from-end t)))
      (if (and (null open)
               final
               (eq (token-type final) ':word)
               (command-word--background-ampersand-p (token-text line final)))
          (values (subseq line 0 (1- (token-end final))) t)
          (values line nil)))))


;;; Lisp mode

(defun lisp-number-text-p (text)
  "Crude check whether TEXT looks like a number literal."
  (and (plusp (length text))
       (find-if #'digit-char-p text)
       (every (lambda (char)
                (or (digit-char-p char)
                    (find char "+-./eEsSdDfFlL")))
              text)))

(defun lex-lisp-line (line)
  "Lex LINE as Lisp source into highlight tokens.
   Returns (values tokens open) where OPEN identifies an unfinished
   string, comment or escaped symbol."
  (let ((tokens nil)
        (index  0)
        (length (length line))
        (open   nil))
    (labels ((emit (type start end)
               (push (token-make type start end) tokens))

             (scan-string (start)
               (multiple-value-bind (end closed)
                   (lexer--lisp-string-end line start)
                 (setf index end)
                 (unless closed
                   (setf open ':string))
                 (emit ':string start index)))

             (scan-block-comment (start)
               (multiple-value-bind (end closed)
                   (lexer--lisp-block-comment-end line start)
                 (setf index end)
                 (unless closed
                   (setf open ':comment))
                 (emit ':comment start index)))

             (scan-character (start)
               (setf index (lexer--lisp-character-end line start))
               (emit ':character start index))

             (scan-atom (start)
               (loop while (< index length)
                     do (let ((char (char line index)))
                          (cond ((lisp-symbol-boundary-p char)
                                 (return))
                                ((and (char= char #\#)
                                      (< (1+ index) length)
                                      (member (char line (1+ index))
                                              '(#\| #\\)))
                                 (return))
                                ((char= char #\\)
                                 (if (< (1+ index) length)
                                     (incf index 2)
                                     (progn
                                       (incf index)
                                       (setf open ':symbol))))
                                ((char= char #\|)
                                 (multiple-value-bind (end closed)
                                     (lexer--lisp-multiple-escape-end
                                      line index)
                                   (setf index end)
                                   (unless closed
                                     (setf open ':symbol))))
                                (t
                                 (incf index)))))
               (let ((text (subseq line start index)))
                 (emit (cond ((char= (char text 0) #\:)
                              ':keyword)
                             ((lisp-number-text-p text)
                              ':number)
                             (t
                              ':symbol))
                       start index))))
      (loop while (< index length)
            do (let ((start index)
                     (char  (char line index)))
                 (cond ((whitespace-char-p char)
                        (loop while (and (< index length)
                                         (whitespace-char-p (char line index)))
                              do (incf index))
                        (emit ':space start index))
                       ((char= char #\()
                        (incf index)
                        (emit ':paren-open start index))
                       ((char= char #\))
                        (incf index)
                        (emit ':paren-close start index))
                       ((char= char #\")
                        (scan-string start))
                       ((char= char #\;)
                        (setf index
                              (lexer--line-comment-end line (1+ index)))
                        (emit ':comment start index))
                       ((and (char= char #\#)
                             (< (1+ index) length)
                             (char= (char line (1+ index)) #\|))
                        (scan-block-comment start))
                       ((and (char= char #\#)
                             (< (1+ index) length)
                             (char= (char line (1+ index)) #\\))
                        (scan-character start))
                       ((member char '(#\' #\` #\,))
                        (incf index)
                        (when (and (char= char #\,)
                                   (< index length)
                                   (char= (char line index) #\@))
                          (incf index))
                        (emit ':quote start index))
                       (t
                        (scan-atom start)))))
      (values (nreverse tokens) open))))

(defun lisp-line-open-p (line)
  "True when LINE has unbalanced open parens or an open lexical construct."
  (multiple-value-bind (tokens open)
      (lex-lisp-line line)
    (or (not (null open))
        (plusp (loop for token in tokens
                     sum (case (token-type token)
                           (:paren-open  1)
                           (:paren-close -1)
                           (t            0)))))))


;;; Complete inputs

(defun line-comment-p (line)
  "True when LINE's first non-whitespace character is a semicolon."
  (let ((start (position-if-not #'whitespace-char-p line)))
    (and start (char= (char line start) #\;) t)))

(defun line-lisp-p (line)
  "True when LINE should be treated as a Lisp form."
  (let ((start (position-if-not #'whitespace-char-p line)))
    (and start (char= (char line start) #\() t)))

(defun line-trailing-backslash-p (line)
  "True when LINE ends in an odd run of backslashes, which continues a
   command line sh style."
  (oddp (loop for index downfrom (1- (length line)) to 0
              while (char= (char line index) #\\)
              count 1)))

(defun command-line-open-p (line)
  "True when a command mode LINE is unfinished: an open quote or a
   trailing backslash."
  (multiple-value-bind (tokens open)
      (lex-command-line line)
    (declare (ignore tokens))
    (or (not (null open))
        (line-trailing-backslash-p line))))

(defun input-line-open-p (line)
  "True when LINE is an unfinished input that should continue on the
   next line: an unbalanced Lisp form, an open string in either mode,
   or a trailing backslash."
  (cond ((line-comment-p line)
         nil)
        ((line-lisp-p line)
         (lisp-line-open-p line))
        (t
         (command-line-open-p line))))

(defun input-line-join (line continuation)
  "Join a CONTINUATION line onto LINE. A trailing backslash
   continuation removes the backslash and joins directly, sh style;
   open strings and Lisp forms keep the newline."
  (if (and (not (line-lisp-p line))
           (multiple-value-bind (tokens open)
               (lex-command-line line)
             (declare (ignore tokens))
             (and (null open)
                  (line-trailing-backslash-p line))))
      (concatenate 'string (subseq line 0 (1- (length line))) continuation)
      (concatenate 'string line (string #\newline) continuation)))

(defun word-evaluates-alone-p (word)
  "Return true if WORD alone is a keyword, a number or a bound variable."
  (or (and (> (length word) 1) (char= (char word 0) #\:))
      (multiple-value-bind (symbol found)
          (find-symbol (string-upcase word) *package*)
        (and found (boundp symbol)))
      (and (lisp-number-text-p word)
           (multiple-value-bind (object position)
               (ignore-errors
                 (let ((*read-eval* nil))
                   (read-from-string word)))
             (and (numberp object) (= position (length word)))))))
