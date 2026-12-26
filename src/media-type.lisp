(in-package #:mime-protocol)

;;; RFC 2045 / RFC 9110 media-type: type "/" subtype *( OWS ";" OWS parameter )

(defclass media-type ()
  ((type :initarg :type :accessor media-type-type)
   (subtype :initarg :subtype :accessor media-type-subtype)
   (parameters :initarg :parameters :accessor media-type-parameters :initform nil))
  (:documentation "MIME media type. TYPE/SUBTYPE are lowercase; PARAMETERS is an alist of lowercase names."))

(defun media-type-p (object)
  (typep object 'media-type))

(defun make-media-type (type subtype &optional parameters)
  "A media type TYPE/SUBTYPE with PARAMETERS, an alist of (name . value).
TYPE, SUBTYPE and each parameter name must be an RFC 9110 token (\"*\"
included, for Accept patterns), a value a string or a RAW-HEADER-TEXT:
anything else signals MIME-ENCODE-ERROR, since it could not be written as one
Content-Type field."
  (%check-token type "type")
  (%check-token subtype "subtype")
  (make-instance 'media-type
                 :type (string-downcase type)
                 :subtype (string-downcase subtype)
                 :parameters (%checked-parameters parameters)))

;;; Raw header text. A parsed header field whose octets are not UTF-8 is
;;; kept as a RAW-HEADER-TEXT of those octets, and so are the non-ASCII
;;; parameter values parsed out of it. The raw state is the value's type
;;; (0.3.7, #25), not a mark on a string's identity: two fields of one name
;;; each keep their own, a field moved or copied takes it along, and a new
;;; value (SET-HEADER, any string) has none.

(defstruct (raw-header-text (:copier nil) (:predicate raw-header-text-p))
  "Header text whose octets were not UTF-8, kept as those OCTETS: a parsed
field (or a parameter value parsed out of one) that PRINT-MIME writes back
octet for octet, so a relay keeps it. The state is the type, not the
identity of a string: copying the header alist, moving a field to another
entity, or printing the value readably and reading it back keeps it, while
the text a caller gets (HEADER-VALUE, HEADER-TEXT) is a fresh string whose
edits are new text, written as UTF-8."
  (octets (make-array 0 :element-type '(unsigned-byte 8)) :type vector :read-only t))

(defmethod make-load-form ((object raw-header-text) &optional environment)
  (make-load-form-saving-slots object :environment environment))

(defmethod print-object ((object raw-header-text) stream)
  "With *PRINT-READABLY* the octets go out as a general vector: a Lisp may
refuse an (UNSIGNED-BYTE 8) one, because #(...) reads back without the
element type (CLHS 22.1.3.8). The value read back is EQUALP to OBJECT."
  (let ((octets (raw-header-text-octets object)))
    (if (and *print-readably* (not (typep octets 'simple-vector)))
        (call-next-method (make-raw-header-text :octets (coerce octets 'simple-vector)) stream)
        (call-next-method))))

(defun %mark-raw (string)
  "STRING, one character per octet, as RAW-HEADER-TEXT of those octets."
  (make-raw-header-text :octets (map '(vector (unsigned-byte 8)) #'char-code string)))

(defun %raw-text (raw)
  "RAW-HEADER-TEXT RAW as a fresh string of CHARACTER (any character can be
stored in it), one character per octet."
  (let* ((octets (raw-header-text-octets raw))
         (text (make-string (length octets) :element-type 'character)))
    (map-into text #'code-char octets)))

(defun header-text (value)
  "Header or parameter VALUE as a string: a string as it is, a
RAW-HEADER-TEXT as its ISO-8859-1 reading (a fresh string, one character per
octet), NIL as NIL."
  (etypecase value
    (null nil)
    (string value)
    (raw-header-text (%raw-text value))))

(defun %raw-value-p (value)
  "Is VALUE raw header text (RAW-HEADER-TEXT)?"
  (raw-header-text-p value))

(defvar *octet-parameters* nil
  "True while a Content-Type or Content-Disposition that holds a raw
parameter value is formatted for PRINT-MIME: every plain parameter value is
then written as octets, one character each (a raw one as it is, any other as
its UTF-8), so the whole field can go out as octets.")

(defun %parameter-text (value)
  "VALUE as a plain parameter is written: a raw one as its octets, one
character each; any other as it is, or as its UTF-8 octets under
*OCTET-PARAMETERS*."
  (cond
    ((%raw-value-p value) (%raw-text value))
    (*octet-parameters* (%octet-string value))
    (t value)))

(defun %check-token (string what)
  "Signal MIME-ENCODE-ERROR unless STRING is an RFC 9110 token. → STRING."
  (unless (and (stringp string) (plusp (length string)) (every #'%tchar-p string))
    (error 'mime-encode-error
           :message (format nil "the ~A ~S is not an RFC 9110 token" what string)))
  string)

(defun %checked-parameters (parameters)
  "PARAMETERS, an alist, with lowercase names, each name checked as a token
and each value a string or RAW-HEADER-TEXT (else MIME-ENCODE-ERROR)."
  (mapcar (lambda (p)
            (unless (consp p)
              (error 'mime-encode-error
                     :message (format nil "parameter ~S is not a (name . value) pair" p)))
            (%check-token (car p) "parameter name")
            (unless (typep (cdr p) '(or string raw-header-text))
              (error 'mime-encode-error
                     :message (format nil "parameter ~A: value ~S is not a string"
                                      (car p) (cdr p))))
            (cons (string-downcase (car p)) (cdr p)))
          parameters))

(defun %ows-p (char)
  (or (char= char #\Space) (char= char #\Tab)))

(defun %skip-ows (string start)
  (loop for i from start below (length string)
        while (%ows-p (char string i))
        finally (return i)))

(defun %tchar-p (char)
  ;; RFC 9110 tchar is ASCII only.
  (or (and (< (char-code char) 128) (alphanumericp char))
      (find char "!#$%&'*+-.^_`|~" :test #'char=)))

(defun %read-token (string start)
  (let ((end (or (position-if-not #'%tchar-p string :start start) (length string))))
    (when (= end start)
      (error 'mime-parse-error :message (format nil "expected token at ~D" start)))
    (values (subseq string start end) end)))

(defun %read-quoted-string (string start)
  (unless (and (< start (length string)) (char= (char string start) #\"))
    (error 'mime-parse-error :message "expected quoted-string"))
  (let ((out (make-string-output-stream))
        (i (1+ start)))
    (loop
      (when (>= i (length string))
        (error 'mime-parse-error :message "unterminated quoted-string"))
      (let ((c (char string i)))
        (cond
          ((char= c #\\)
           (incf i)
           (when (>= i (length string))
             (error 'mime-parse-error :message "truncated quoted-pair"))
           (write-char (char string i) out)
           (incf i))
          ((char= c #\")
           (return (values (get-output-stream-string out) (1+ i))))
          (t
           (write-char c out)
           (incf i)))))))

(defun %read-parameter-value (string start)
  (if (and (< start (length string)) (char= (char string start) #\"))
      (%read-quoted-string string start)
      (%read-token string start)))

(defun %raw-parameters (parameters raw-p)
  "PARAMETERS parsed out of a field; when RAW-P (the field was not UTF-8),
each non-ASCII value becomes RAW-HEADER-TEXT of its octets."
  (if raw-p
      (mapcar (lambda (p)
                (if (and (stringp (cdr p)) (notevery (lambda (c) (< (char-code c) 128)) (cdr p)))
                    (cons (car p) (%mark-raw (cdr p)))
                    p))
              parameters)
      parameters))

(defun parse-media-type (source &key (max-parameters *max-parameters*))
  "Parse a Content-Type / media-type SOURCE, a string or a RAW-HEADER-TEXT
(a parsed field that was not UTF-8: each non-ASCII parameter value parsed
out of it is a RAW-HEADER-TEXT too). RFC 2231 continuations (name*0=...;
name*1=...) are joined into one parameter, as for Content-Disposition.
More than MAX-PARAMETERS parameters (default *MAX-PARAMETERS*, 1000; NIL
no limit) signal MIME-LIMIT-ERROR. Signals MIME-PARSE-ERROR."
  (let* ((raw-p (%raw-value-p source))
         (string (string-trim '(#\Space #\Tab #\Return #\Newline) (header-text source)))
         (i 0)
         (count 0)
         type subtype parameters)
    (when (zerop (length string))
      (error 'mime-parse-error :message "empty media type"))
    (multiple-value-bind (tok next) (%read-token string i)
      (setf type (string-downcase tok) i next))
    (unless (and (< i (length string)) (char= (char string i) #\/))
      (error 'mime-parse-error :message "media type missing '/'"))
    (incf i)
    (multiple-value-bind (tok next) (%read-token string i)
      (setf subtype (string-downcase tok) i next))
    (loop
      (setf i (%skip-ows string i))
      (when (>= i (length string))
        (return))
      (unless (char= (char string i) #\;)
        (error 'mime-parse-error
               :message (format nil "expected ';' at ~D, got ~S" i (char string i))))
      (setf i (%skip-ows string (1+ i)))
      (when (>= i (length string))
        (return))
      (multiple-value-bind (name next) (%read-token string i)
        (setf i next)
        (unless (and (< i (length string)) (char= (char string i) #\=))
          (error 'mime-parse-error :message (format nil "parameter ~A missing '='" name)))
        (incf i)
        (multiple-value-bind (value next) (%read-parameter-value string i)
          (setf i next)
          (%check-limit :max-parameters max-parameters (incf count)
                        "parameters in a media type")
          (push (cons (string-downcase name) value) parameters))))
    (make-instance 'media-type
                   :type type
                   :subtype subtype
                   :parameters (%raw-parameters
                                (%join-continuations (nreverse parameters) raw-p)
                                raw-p))))

(defun %check-header-text (value)
  "Refuse in a header parameter VALUE what PRINT-MIME refuses in any field
value (%HEADER-CONTROL-P: C0 controls other than HTAB, and DEL): a CR or LF
would end the header line and let the rest of VALUE forge further headers,
and readers such as Python's email break lines at VT, FF, FS, GS and RS too.
Signals MIME-HEADER-ERROR (a MIME-ENCODE-ERROR); PRINT-MIME offers USE-VALUE
for the whole field."
  (let ((bad (find-if #'%header-control-p value)))
    (when bad
      (error 'mime-header-error
             :value value
             :message (format nil "~A in header parameter ~S"
                              (%char-description bad) value))))
  value)

(defun %quote-parameter-value (value)
  (%check-header-text value)
  (if (and (plusp (length value)) (every #'%tchar-p value))
      value
      (with-output-to-string (o)
        (write-char #\" o)
        (loop for c across value
              do (when (or (char= c #\\) (char= c #\"))
                   (write-char #\\ o))
                 (write-char c o))
        (write-char #\" o))))

(defun format-media-type (media-type)
  "Serialize MEDIA-TYPE to a Content-Type string. Parameters are written as
FORMAT-CONTENT-DISPOSITION writes them outside form-data: a repeated name
once (the first, as readers take it), a non-ASCII or long value as an RFC
2231 NAME*=UTF-8''... ext-value, continued NAME*0*=...; NAME*1*=... when
long, so the field folds within 998 (Python's EmailMessage does the same).
boundary and charset are always written plain: readers do not join them."
  (check-type media-type media-type)
  (let ((type (media-type-essentials media-type)))
    (with-output-to-string (o)
      (write-string type o)
      (%write-parameters o type (media-type-parameters media-type) '("boundary" "charset")))))

(defun media-type-parameter (media-type name)
  "The value of MEDIA-TYPE's parameter NAME as a string (see HEADER-TEXT), or
NIL. Without a plain NAME, an RFC 2231 NAME* (as FORMAT-MEDIA-TYPE writes a
non-ASCII or long value, joined from its continuations on parse) is decoded,
as Python's get_param reads it; one that does not decode signals
MIME-PARSE-ERROR."
  (let* ((name (string-downcase name))
         (parameters (media-type-parameters media-type))
         (cell (assoc name parameters :test #'string=))
         (star (and (null cell)
                    (not (%ext-parameter-p name))
                    (assoc (concatenate 'string name "*") parameters :test #'string=))))
    (cond
      (cell (header-text (cdr cell)))
      (star (%parse-rfc5987 (header-text (cdr star)))))))

(defun media-type-charset (media-type)
  (media-type-parameter media-type "charset"))

(defun media-type-boundary (media-type)
  (media-type-parameter media-type "boundary"))

(defun media-type-essentials (media-type)
  "Lowercase type/subtype without parameters."
  (format nil "~A/~A" (media-type-type media-type) (media-type-subtype media-type)))

(defun media-type-match-p (candidate pattern)
  "RFC 7231 Accept-style match. PATTERN and CANDIDATE are media-type or strings.
   */* matches all; type/* matches the type. Extra candidate parameters are ignored;
   parameters on PATTERN must match."
  (let ((c (if (media-type-p candidate) candidate (parse-media-type candidate)))
        (p (if (media-type-p pattern) pattern (parse-media-type pattern))))
    (and (or (string= (media-type-type p) "*")
             (string= (media-type-type p) (media-type-type c)))
         (or (string= (media-type-subtype p) "*")
             (string= (media-type-subtype p) (media-type-subtype c)))
         (every (lambda (pair)
                  (equal (media-type-parameter c (car pair)) (header-text (cdr pair))))
                (media-type-parameters p)))))
