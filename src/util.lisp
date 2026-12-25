(defpackage #:almighty-deploy/util
  (:use #:cl)
  (:export #:shell-quote
           #:trim
           #:non-empty-string-p
           #:join-lines
           #:split-lines
           #:format-utc-timestamp
           #:format-file-timestamp
           #:validate-identifier
           #:validate-unix-user
           #:validate-domain
           #:validate-port
           #:validate-safe-path
           #:heredoc-block
           #:read-sexp-file
           #:write-sexp-file
           #:write-text-file
           #:read-text-file))

(in-package #:almighty-deploy/util)

(defun shell-quote (string)
  "Return STRING wrapped in POSIX single quotes, escaping embedded single quotes."
  (let ((s (princ-to-string string)))
    (with-output-to-string (out)
      (write-char #\' out)
      (loop :for ch :across s
            :do (if (char= ch #\')
                    (write-string "'\\''" out)
                    (write-char ch out)))
      (write-char #\' out))))

(defun trim (string)
  "Trim ASCII whitespace around STRING (or return \"\" if NIL)."
  (if (null string)
      ""
      (string-trim '(#\Space #\Tab #\Newline #\Return) (princ-to-string string))))

(defun non-empty-string-p (value)
  "Return true when VALUE is a string containing at least one non-whitespace char."
  (and (stringp value)
       (plusp (length (trim value)))))

(defun join-lines (lines)
  "Join LINES with LF characters."
  (with-output-to-string (out)
    (loop :for (line . rest) :on lines
          :do (write-string line out)
              (when rest
                (write-char #\Newline out)))))

(defun split-lines (string)
  "Split STRING into a list of lines, stripping trailing CR characters."
  (if (or (null string) (zerop (length string)))
      '()
      (let ((len (length string))
            (start 0)
            (lines '()))
        (loop :for i :from 0 :below len
              :when (char= (char string i) #\Newline)
                :do (let ((end (if (and (> i start)
                                        (char= (char string (1- i)) #\Return))
                                   (1- i)
                                   i)))
                      (push (subseq string start end) lines)
                      (setf start (1+ i))))
        (when (< start len)
          (let ((end (if (char= (char string (1- len)) #\Return)
                         (1- len)
                         len)))
            (push (subseq string start end) lines)))
        (nreverse lines))))

(defun format-utc-timestamp (&optional (universal-time (get-universal-time)))
  "Format UNIVERSAL-TIME as ISO-8601 UTC: YYYY-MM-DDTHH:MM:SSZ."
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time universal-time 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ"
            year month day hour min sec)))

(defun format-file-timestamp (&optional (universal-time (get-universal-time)))
  "Format UNIVERSAL-TIME as a filename-safe UTC stamp: YYYYMMDD-HHMMSS."
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time universal-time 0)
    (format nil "~4,'0d~2,'0d~2,'0d-~2,'0d~2,'0d~2,'0d"
            year month day hour min sec)))

(defun ascii-lower-alpha-p (ch)
  (and (char>= ch #\a) (char<= ch #\z)))

(defun ascii-alpha-p (ch)
  (or (ascii-lower-alpha-p ch)
      (and (char>= ch #\A) (char<= ch #\Z))))

(defun ascii-digit-p (ch)
  (and (char>= ch #\0) (char<= ch #\9)))

(defun validate-identifier (string)
  "Return true when STRING matches ^[a-z0-9][a-z0-9-]*$."
  (and (stringp string)
       (plusp (length string))
       (<= (length string) 63)
       (let ((first (char string 0)))
         (or (ascii-lower-alpha-p first) (ascii-digit-p first)))
       (loop :for ch :across string
             :always (or (ascii-lower-alpha-p ch)
                         (ascii-digit-p ch)
                         (char= ch #\-)))))

(defun validate-unix-user (string)
  "Return true when STRING matches ^[a-z_][a-z0-9_-]*$."
  (and (stringp string)
       (plusp (length string))
       (<= (length string) 32)
       (let ((first (char string 0)))
         (or (ascii-lower-alpha-p first) (char= first #\_)))
       (loop :for ch :across string
             :always (or (ascii-lower-alpha-p ch)
                         (ascii-digit-p ch)
                         (char= ch #\_)
                         (char= ch #\-)))))

(defun validate-domain (string)
  "Return true when STRING is a safe hostname/domain containing only [a-zA-Z0-9.-]."
  (and (stringp string)
       (plusp (length string))
       (<= (length string) 253)
       (let ((first (char string 0))
             (last (char string (1- (length string)))))
         (and (or (ascii-alpha-p first) (ascii-digit-p first))
              (or (ascii-alpha-p last) (ascii-digit-p last))))
       (not (search ".." string))
       (loop :for ch :across string
             :always (or (ascii-alpha-p ch)
                         (ascii-digit-p ch)
                         (char= ch #\.)
                         (char= ch #\-)))))

(defun validate-port (value)
  "Return true when VALUE is an integer in 1..65535."
  (and (integerp value) (<= 1 value 65535)))

(defun validate-safe-path (string)
  "Return true when STRING is a non-empty path without NUL, CR, LF, or '..' segments."
  (and (stringp string)
       (plusp (length string))
       (loop :for ch :across string
             :never (member ch '(#\Nul #\Newline #\Return)))
       (not (member ".." (uiop:split-string string :separator "/") :test #'string=))))

(defun heredoc-block (remote-path content &key (mode nil) (tag "ALMIGHTY_EOF"))
  "Return shell commands writing CONTENT to REMOTE-PATH via a unique single-quoted heredoc."
  (let* ((lines (split-lines content))
         (marker (loop :for n :from 0
                       :for candidate = (if (zerop n) tag (format nil "~a_~d" tag n))
                       :unless (find candidate lines :test #'string=)
                         :return candidate))
         (dir (let ((pos (position #\/ remote-path :from-end t)))
                (if (and pos (plusp pos))
                    (subseq remote-path 0 pos)
                    nil)))
         (body (if (and (plusp (length content))
                        (char= (char content (1- (length content))) #\Newline))
                   content
                   (concatenate 'string content (string #\Newline)))))
    (with-output-to-string (out)
      (when dir
        (format out "mkdir -p ~a~%" (shell-quote dir)))
      (format out "cat <<'~a' > ~a~%~a~a~%" marker (shell-quote remote-path) body marker)
      (when mode
        (format out "chmod ~a ~a~%" (shell-quote mode) (shell-quote remote-path))))))

(defun ensure-parent-dir (path)
  (let ((pathname (uiop:ensure-pathname path :want-pathname t)))
    (ensure-directories-exist pathname)
    pathname))

(defun read-sexp-file (path)
  "Read a single S-expression from PATH with *READ-EVAL* bound to NIL.
Returns NIL when PATH does not exist."
  (when (probe-file path)
    (with-open-file (in path :direction :input :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*read-eval* nil))
          (read in nil nil))))))

(defun write-sexp-file (path form)
  "Atomically write FORM to PATH as a readable UTF-8 S-expression."
  (let* ((target (ensure-parent-dir path))
         (tmp (make-pathname :name (format nil ".~a.tmp" (or (pathname-name target) "file"))
                             :type (pathname-type target)
                             :defaults target)))
    (unwind-protect
         (progn
           (with-open-file (out tmp :direction :output
                                    :if-exists :supersede
                                    :if-does-not-exist :create
                                    :external-format :utf-8)
             (with-standard-io-syntax
               (let ((*print-pretty* t)
                     (*print-readably* nil)
                     (*print-case* :downcase)
                     (*package* (find-package :keyword)))
                 (write form :stream out)
                 (terpri out))))
           (uiop:rename-file-overwriting-target tmp target))
      (when (probe-file tmp)
        (ignore-errors (delete-file tmp)))))
  path)

(defun write-text-file (path content)
  "Write UTF-8 text CONTENT to PATH, creating parent directories as needed."
  (let ((target (ensure-parent-dir path)))
    (with-open-file (out target :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create
                                :external-format :utf-8)
      (write-string content out))
    target))

(defun read-text-file (path)
  "Read UTF-8 text from PATH, or return NIL if it does not exist."
  (when (probe-file path)
    (uiop:read-file-string path :external-format :utf-8)))
