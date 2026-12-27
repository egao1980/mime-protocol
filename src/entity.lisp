(in-package #:mime-protocol)

(defclass mime-entity ()
  ((headers :initarg :headers :accessor mime-headers :initform nil
            :documentation "Alist of (lowercase-name . value), in order. A
value is a string, or a RAW-HEADER-TEXT for a parsed field whose octets were
not UTF-8, which goes back out as those octets; the state is the value's
type, so copying or moving the cell keeps it. HEADER-VALUE gives a string
either way.")
   (content-type :initarg :content-type :accessor mime-content-type :initform nil)
   (content-disposition :initarg :content-disposition :accessor mime-content-disposition
                        :initform nil)
   (transfer-encoding :initarg :transfer-encoding :accessor mime-transfer-encoding
                      :initform :7bit)
   (content :initarg :content :accessor mime-content :initform nil)
   (parts :initarg :parts :accessor mime-parts :initform nil)
   (preamble :initarg :preamble :accessor mime-preamble :initform nil)
   (epilogue :initarg :epilogue :accessor mime-epilogue :initform nil)
   (default-content-type :initarg :default-content-type :initform nil
                         :reader %default-content-type
                         :documentation "The type a part without Content-Type has
in its parent: NIL for text/plain; charset=us-ascii (RFC 2045 5.2), or
message/rfc822 inside multipart/digest (RFC 2046 5.1.5). Set by the parser."))
  (:documentation "One MIME entity: headers + decoded body or multipart parts."))

(defun mime-entity-p (object)
  (typep object 'mime-entity))

(defun multipart-p (entity)
  (and (mime-entity-p entity)
       (let ((ct (mime-content-type entity)))
         (and ct (string= (media-type-type ct) "multipart")))))

(defun effective-content-type (entity)
  "ENTITY's media type: its Content-Type, or the RFC default when it has
none: message/rfc822 for a part of a multipart/digest (RFC 2046 5.1.5),
else text/plain; charset=us-ascii (RFC 2045 5.2), as Python's
get_content_type() reads it. MIME-CONTENT-TYPE stays NIL for such an entity,
so PRINT-MIME does not add a field the source did not have."
  (or (mime-content-type entity)
      (if (%default-content-type entity)
          (make-media-type "message" "rfc822")
          (make-media-type "text" "plain" (list (cons "charset" "us-ascii"))))))

(defun header-value (entity name)
  "The value of ENTITY's header field NAME (case-insensitive) as a string,
or NIL. A raw field (a RAW-HEADER-TEXT, parsed and not UTF-8) gives its
ISO-8859-1 reading as a fresh string: editing it never changes the field,
and setting it back (SET-HEADER) makes new text, written as UTF-8."
  (header-text (cdr (assoc (string-downcase name) (mime-headers entity) :test #'string-equal))))

(defun %char-description (char)
  (let ((code (char-code char)))
    (format nil "U+~4,'0X~@[ (~A)~]" code
            (case code
              (0 "NUL") (9 "HTAB") (10 "LF") (11 "VT") (12 "FF") (13 "CR") (32 "space")
              (58 "colon") (127 "DEL")))))

(defun %ftext-p (char)
  "RFC 5322 3.6.8 ftext: printable US-ASCII except colon."
  (let ((code (char-code char)))
    (and (<= 33 code 126) (/= code 58))))

(defun %header-name-problem (name)
  "Why NAME cannot name a header field, or NIL. SET-HEADER and PRINT-MIME
both ask it: a name with a blank, a colon, a control or a non-ASCII
character would end the header block early or merge the field into the one
before it in an RFC 5322 reader."
  (cond
   ((not (typep name '(or string symbol character)))
    (format nil "name ~S is not a string" name))
   ((zerop (length (string name)))
    "the name is empty")
   (t
    (let ((bad (find-if-not #'%ftext-p (string name))))
      (when bad
        (format nil "the name holds ~A; a field name is printable ASCII without a colon (RFC 5322 3.6.8)"
                (%char-description bad)))))))

(defun %header-control-p (char)
  "Is CHAR a C0 control other than HTAB, or DEL? RFC 5322 allows none in a
field body (VCHAR / WSP; obs-utext only), and readers end the line at more
than CR and LF: Python's email splits header text with str.splitlines, which
breaks at VT, FF, FS, GS and RS too, so each one could forge a further field
downstream. Parameters (%CHECK-HEADER-TEXT) refuse the same set."
  (let ((code (char-code char)))
    (or (and (< code 32) (/= code 9)) (= code 127))))

(defun %forbidden-char-problem (value &optional (forbidden-p #'%header-control-p))
  "Why VALUE (a string, or a RAW-HEADER-TEXT, checked as its text) holds a
character FORBIDDEN-P refuses, or NIL."
  (if (not (typep value '(or string raw-header-text)))
      (format nil "value ~S is not a string" value)
      (let* ((value (header-text value))
             (i (position-if forbidden-p value)))
        (when i
          (let ((char (char value i)))
            (format nil "the value holds ~A at ~D; ~A"
                    (%char-description char) i
                    (case (char-code char)
                      ((10 13) "a line break ends the field, so the rest would be read as further fields or the body (header injection)")
                      (0 "NUL is not allowed in a header (RFC 2045 2.7)")
                      (t "a control character is not allowed in a field body (RFC 5322 3.2.5), and readers such as Python's email take VT, FF, FS, GS and RS as line breaks (header injection)"))))))))

(defun %header-value-problem (value)
  "Why SET-HEADER refuses VALUE (a C0 control other than HTAB in it), or NIL."
  (%forbidden-char-problem value))

(defun %printed-value-problem (value)
  "Why PRINT-MIME cannot write VALUE (a C0 control other than HTAB in it:
CR, LF, NUL, VT, FF, FS, GS, RS, ...), or NIL."
  (%forbidden-char-problem value))

(defun %encodable-text-problem (value)
  "Why ENCODE-HEADER-TEXT / ENCODE-ENCODED-WORDS refuse VALUE (CR, LF or
NUL in it), or NIL. Other controls go into an encoded-word's base64, never
onto the wire as they are."
  (%forbidden-char-problem value (lambda (c) (member (char-code c) '(13 10 0)))))

(defun %read-header-text ()
  (format *query-io* "~&Header text: ")
  (force-output *query-io*)
  (list (read-line *query-io*)))

(defun %checked-header-name (name problem)
  "NAME, unless PROBLEM (a function → reason or NIL) finds fault with it:
then signal MIME-HEADER-ERROR. Restart USE-VALUE takes another name, which
is checked the same way."
  (loop
    (let ((reason (funcall problem name)))
      (unless reason
        (return name))
      (restart-case (error 'mime-header-error :name name :message reason)
        (use-value (new-name)
          :report "Use another header name."
          :interactive %read-header-text
          (setf name new-name))))))

(defun %checked-header-value (name value problem)
  "VALUE of header NAME, unless PROBLEM finds fault with it: then signal
MIME-HEADER-ERROR. Restart USE-VALUE takes another value, which is checked
the same way."
  (loop
    (let ((reason (funcall problem value)))
      (unless reason
        (return value))
      (restart-case (error 'mime-header-error :name name :value value :message reason)
        (use-value (new-value)
          :report "Use another header value."
          :interactive %read-header-text
          (setf value new-value))))))

(defun %put-header (entity key value)
  "Store VALUE as ENTITY's header field KEY (lowercase), replacing the
first field of that name, else appending one. No checks. → VALUE."
  (let ((cell (assoc key (mime-headers entity) :test #'string-equal)))
    (if cell
        (setf (cdr cell) value)
        (setf (mime-headers entity) (nconc (mime-headers entity) (list (cons key value)))))
    value))

(defun copy-headers (from to &key (test (constantly t)) remove)
  "Append to TO's header fields those of FROM whose lowercase name satisfies
TEST, in order, and return TO. With REMOVE, they also leave FROM: the
fields move. Each field keeps its value, so a parsed field that was not
UTF-8 still goes out as the octets it came in (mail-protocol's
ADD-ATTACHMENT moves a parsed message's From, Subject, ... to a new
multipart this way)."
  (check-type from mime-entity)
  (check-type to mime-entity)
  (let ((taken (remove-if-not test (mime-headers from) :key #'car)))
    (setf (mime-headers to)
          (append (mime-headers to)
                  (mapcar (lambda (cell) (cons (car cell) (cdr cell))) taken)))
    (when remove
      (setf (mime-headers from)
            (remove-if (lambda (cell) (member cell taken :test #'eq)) (mime-headers from))))
    to))

(defun set-header (entity name value)
  "Set the header field NAME of ENTITY to VALUE, replacing the first field
of that name (other fields of the name are kept as they are), and return
VALUE. NAME is case-insensitive and stored lowercase. NAME must be RFC 5322
ftext (printable ASCII without a colon) and VALUE a string without a C0
control other than HTAB: a line break in a value (CR, LF, and for some
readers VT, FF, FS, GS, RS) would end the field and let the rest of it
forge further fields or start the body (header injection). Either problem
signals MIME-HEADER-ERROR with a USE-VALUE restart. A long value needs no
line breaks of its own: PRINT-MIME folds it."
  (let* ((name (%checked-header-name name #'%header-name-problem))
         (value (%checked-header-value name value #'%header-value-problem)))
    (%put-header entity (string-downcase name) value)))

(defun %crlf-p (octets i &optional (end (length octets)))
  (and (< (1+ i) end)
       (= (aref octets i) 13)
       (= (aref octets (1+ i)) 10)))

(defun %lf-p (octets i &optional (end (length octets)))
  (and (< i end) (= (aref octets i) 10)))

(defun %find-header-break (octets &optional (start 0) (end (length octets)))
  "In OCTETS from START to END: → (values header-end body-start) or NIL. An
entity that starts with a blank line has no headers (a multipart body part
may omit them)."
  (cond
    ((%crlf-p octets start end) (values start (+ start 2)))
    ((%lf-p octets start end) (values start (1+ start)))
    (t
     (loop for i from start below end
           do (cond
                ((and (%crlf-p octets i end)
                      (< (+ i 3) end)
                      (%crlf-p octets (+ i 2) end))
                 (return (values i (+ i 4))))
                ((and (%lf-p octets i end)
                      (< (1+ i) end)
                      (%lf-p octets (1+ i) end))
                 (return (values i (+ i 2)))))))))

(defun parse-headers (source)
  "Parse RFC 5322-ish headers. SOURCE is a string. → alist of (lowercase-name . value).
A folded field is unfolded once, whatever its number of lines (0.5.0, #29)."
  (let ((fields '())
        (pieces '())
        (start 0)
        (n (length source)))
    ;; PIECES: the field being read, its lines in reverse.
    (flet ((finish ()
             (when pieces
               (push (with-output-to-string (o)
                       (dolist (piece (nreverse pieces))
                         (write-string piece o)))
                     fields)
               (setf pieces '()))))
      (loop while (< start n)
            do (let* ((end (or (position #\Newline source :start start) n))
                      (stop (if (and (> end start) (char= (char source (1- end)) #\Return))
                                (1- end)
                                end)))
                 (cond
                   ((= stop start)
                    (return))
                   ((and pieces (member (char source start) '(#\Space #\Tab)))
                    (push " " pieces)
                    (push (string-left-trim '(#\Space #\Tab) (subseq source start stop)) pieces))
                   (t
                    (finish)
                    (push (subseq source start stop) pieces)))
                 (setf start (1+ end))))
      (finish))
    (mapcar (lambda (line)
              (let ((colon (position #\: line)))
                (unless colon
                  (error 'mime-parse-error :message (format nil "header missing ':': ~S" line)))
                (cons (string-downcase (string-trim '(#\Space #\Tab) (subseq line 0 colon)))
                      (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))
            (nreverse fields))))

(defun %octets-to-ascii (octets)
  (encoding-protocol:decode octets :encoding :iso-8859-1))

(defun %ascii-to-octets (string)
  (encoding-protocol:encode string :encoding :iso-8859-1))

(defun %header-field-text (value)
  "VALUE holds one header field's octets, read as ISO-8859-1. A field whose
octets are valid UTF-8 is UTF-8 text: browsers send multipart/form-data
part headers that way (RFC 7578 §5.1.3), and so does RFC 6532 mail. Any
other field keeps the ISO-8859-1 reading, one character per octet.
→ (values text raw-p); RAW-P is true for that ISO-8859-1 reading of
non-ASCII octets."
  (if (every (lambda (c) (< (char-code c) 128)) value)
      (values value nil)
      (handler-case (values (encoding-protocol:decode-utf-8-strict (%ascii-to-octets value)) nil)
        (encoding-protocol:encoding-decode-error () (values value t)))))

(defun %parse-header-octets (octets)
  "PARSE-HEADERS over raw header OCTETS, each field value read by
%HEADER-FIELD-TEXT. A value whose non-ASCII octets were not UTF-8 is
recorded raw (%MARK-RAW), each field on its own. → headers."
  (mapcar (lambda (header)
            (multiple-value-bind (text raw-p) (%header-field-text (cdr header))
              (cons (car header) (if raw-p (%mark-raw text) text))))
          (parse-headers (%octets-to-ascii octets))))

(defun %pattern-scanner (pattern text &optional (end (length text)))
  "A function of FROM: the first index >= FROM where PATTERN (a non-empty
vector) starts in TEXT below END, or NIL. Elements compare with EQL.
Knuth-Morris-Pratt (#32): FROM never goes back from one call to the next,
and all calls together read TEXT once, so the whole search costs
TEXT + PATTERN, whatever PATTERN's length. Overlapping matches are found."
  (let* ((m (length pattern))
         (border (make-array m :element-type 'fixnum :initial-element 0))
         (i 0)
         (q 0))
    (declare (type fixnum m i q))
    ;; BORDER[J]: length of the longest proper prefix of PATTERN[0..J]
    ;; that is also its suffix.
    (loop with k fixnum = 0
          for j from 1 below m
          do (loop while (and (> k 0) (not (eql (aref pattern j) (aref pattern k))))
                   do (setf k (aref border (1- k))))
             (when (eql (aref pattern j) (aref pattern k))
               (incf k))
             (setf (aref border j) k))
    ;; I: the next element of TEXT to read; Q: elements of PATTERN matched
    ;; just before I.
    (lambda (from)
      (when (> from i)
        (setf i from
              q 0))
      (loop while (< i end)
            do (let ((e (aref text i)))
                 (loop while (and (> q 0) (not (eql e (aref pattern q))))
                       do (setf q (aref border (1- q))))
                 (when (eql e (aref pattern q))
                   (incf q))
                 (incf i)
                 (when (= q m)
                   (setf q (aref border (1- m)))
                   (when (>= (- i m) from)
                     (return (- i m)))))))))

(defun %octets-at-p (pattern haystack i end)
  "Does PATTERN start at I in HAYSTACK, before END?"
  (and (<= (+ i (length pattern)) end)
       (loop for j from 0 below (length pattern)
             always (= (aref pattern j) (aref haystack (+ i j))))))

(defun %boundary-octets (boundary &optional body (start 0) (end (and body (length body))))
  "The octets of \"--BOUNDARY\" in BODY. RFC 2046 boundaries are ASCII; a
non-ASCII one is UTF-8 when PRINT-MIME wrote it, or one octet per character
when the Content-Type field was not UTF-8. With BODY (from START to END),
the form that starts a line of BODY as a delimiter is used, else the UTF-8
one."
  (let ((utf-8 (concatenate '(vector (unsigned-byte 8)) #(45 45)
                            (encoding-protocol:encode boundary :encoding :utf-8)))
        (latin-1 (and (every (lambda (c) (< (char-code c) 256)) boundary)
                      (%ascii-to-octets (format nil "--~A" boundary)))))
    (cond
      ((or (null latin-1) (equalp latin-1 utf-8) (null body)) utf-8)
      ((%first-delimiter body utf-8 start end) utf-8)
      ((%first-delimiter body latin-1 start end) latin-1)
      (t utf-8))))

(defun %eol-after-boundary (body i &optional (end (length body)))
  "Skip transport-padding and the line ending after a dash-boundary. → index."
  (loop while (and (< i end)
                   (or (= (aref body i) 32) (= (aref body i) 9)))
        do (incf i))
  (cond
    ((%crlf-p body i end) (+ i 2))
    ((%lf-p body i end) (1+ i))
    (t i)))

(defun %close-boundary-p (body i dash &optional (end (length body)))
  (let ((after (+ i (length dash))))
    (and (<= (+ after 2) end)
         (= (aref body after) 45)
         (= (aref body (1+ after)) 45))))

(defun %delimiter-end-p (body i &optional (end (length body)))
  "Does a dash-boundary that ends before I really end there? It must be
followed by \"--\" (a close delimiter), transport padding, a line break or
the end of BODY (END), so that \"--b\" is not found inside \"--b2\" or
\"--b-x\" (Python's email takes neither as a delimiter)."
  (or (>= i end)
      (member (aref body i) '(32 9 13 10))
      (and (= (aref body i) 45)
           (< (1+ i) end)
           (= (aref body (1+ i)) 45))))

(defun %first-delimiter (body dash &optional (start 0) (end (length body)))
  "Where the first dash-boundary DASH starts a line of BODY (from START to
END), or NIL."
  (let ((next (%pattern-scanner dash body end)))
    (loop for at = (funcall next start) then (funcall next (1+ at))
          while at
          when (and (or (= at start) (= 10 (aref body (1- at))))
                    (%delimiter-end-p body (+ at (length dash)) end))
            return at)))

(defun %split-multipart (body boundary &optional (start 0) (end (length body)))
  "BODY from START to END split at BOUNDARY's delimiters, each part counted
against *MAX-PARTS*. → (values preamble part-ranges epilogue); a range is
(start . end) in BODY, so no level copies the parts below it (0.5.0, #29).
RFC 2046 5.1.1: the CRLF before \"--boundary\" belongs to the delimiter,
not to the part, so a part whose content ends in CRLF keeps it. A bare LF
is accepted the same way, and a \"--boundary\" with no line break before it
when no delimiter at a line start follows."
  (let* ((dash (%boundary-octets boundary body start end))
         (dash-length (length dash))
         (lf-dash (concatenate '(vector (unsigned-byte 8)) #(10) dash))
         (no-lf-delimiter-from nil)
         ;; One scanner per pattern for the whole body: each part's search goes
         ;; on from where the last stopped (#32).
         (scan-lf-dash (%pattern-scanner lf-dash body end))
         (scan-dash (%pattern-scanner dash body end))
         (first (%first-delimiter body dash start end)))
    (unless first
      (error 'mime-parse-error :message "multipart body missing boundary"))
    (labels ((next-delimiter (from)
               ;; → (values part-end dash-start) or NIL. Once no delimiter
               ;; at a line start follows FROM, none follows a later FROM:
               ;; remember that, so each part does not scan the rest again.
               (unless (and no-lf-delimiter-from (>= from no-lf-delimiter-from))
                 (loop for at = (funcall scan-lf-dash from) then (funcall scan-lf-dash (1+ at))
                       while at
                       when (%delimiter-end-p body (+ at 1 dash-length) end)
                         do (return-from next-delimiter
                              (values (if (and (> at from) (= 13 (aref body (1- at))))
                                          (1- at)
                                          at)
                                      (1+ at))))
                 (setf no-lf-delimiter-from from))
               (loop for at = (funcall scan-dash from) then (funcall scan-dash (1+ at))
                     while at
                     when (%delimiter-end-p body (+ at dash-length) end)
                       do (return (values at at)))))
      (let ((preamble (when (> first start)
                        ;; The CRLF before the first delimiter is the delimiter's.
                        (let ((preamble-end (if (and (>= (- first start) 2)
                                                     (%crlf-p body (- first 2) end))
                                                (- first 2)
                                                (1- first))))
                          (when (> preamble-end start)
                            (subseq body start preamble-end)))))
            (parts '())
            (i first))
        (loop
          ;; I is at a "--boundary" dash-boundary.
          (unless (%octets-at-p dash body i end)
            (error 'mime-parse-error :message "multipart boundary desync"))
          (when (%close-boundary-p body i dash end)
            (let ((after (%eol-after-boundary body (+ i dash-length 2) end)))
              (return (values preamble (nreverse parts)
                              (when (< after end) (subseq body after end))))))
          (let ((content-start (%eol-after-boundary body (+ i dash-length) end)))
            (multiple-value-bind (part-end next-dash) (next-delimiter content-start)
              (unless part-end
                (error 'mime-parse-error :message "truncated multipart part"))
              (%check-limit :max-parts *max-parts* (incf *parts-seen*) "body parts")
              (push (cons content-start part-end) parts)
              (setf i next-dash))))))))

(defun %apply-headers (entity)
  "Read ENTITY's Content-Type, Content-Disposition and
Content-Transfer-Encoding fields into its objects. A raw field (a
RAW-HEADER-TEXT) gives raw parameter values."
  (flet ((field (name)
           (cdr (assoc name (mime-headers entity) :test #'string-equal))))
    (let ((ct (field "content-type"))
          (cd (field "content-disposition"))
          (te (header-value entity "content-transfer-encoding")))
      (when ct
        (setf (mime-content-type entity) (parse-media-type ct)))
      (when cd
        (setf (mime-content-disposition entity) (parse-content-disposition cd)))
      (when te
        (setf (mime-transfer-encoding entity) (normalize-transfer-encoding te)))
      entity)))

(defun %entity-source-octets (source max-octets given-p)
  "SOURCE (octets, a string of octet characters, or a binary stream) as an
octet vector. A string character above U+00FF signals MIME-PARSE-ERROR. A
stream with more than MAX-OCTETS signals MIME-LIMIT-ERROR and is not read to
its end; octets and strings do so only when the caller gave the limit (GIVEN-P)."
  (when (and given-p (not (streamp source)))
    (%check-limit :max-octets max-octets (length source) "octets"))
  (etypecase source
    ((vector (unsigned-byte 8)) source)
    (string
     (let ((wide (position-if (lambda (c) (> (char-code c) 255)) source)))
       (when wide
         (error 'mime-parse-error
                :message (format nil "a string source is octets, one character each; U+~4,'0X at ~D is not one"
                                 (char-code (char source wide)) wide))))
     (%ascii-to-octets source))
    (stream (handler-case (values (buffer-protocol:read-stream-octets source :max max-octets))
              (buffer-protocol:buffer-limit-exceeded (c)
                (%check-limit :max-octets max-octets
                              (buffer-protocol:buffer-limit-exceeded-actual c)
                              "octets read"))))))

(defun %parse-entity (octets start end decode digest-part-p depth)
  "The entity in OCTETS from START to END (header block, blank line, body),
DEPTH multipart levels down. DIGEST-PART-P: it is a part of a
multipart/digest, so it defaults to message/rfc822."
  (multiple-value-bind (header-end body-start)
      (%find-header-break octets start end)
    (let ((header-end (or header-end end)))
      (%check-limit :max-header-octets *max-header-octets* (- header-end start)
                    "octets in a header block")
      (let ((entity (make-instance 'mime-entity
                                   :headers (%parse-header-octets
                                             (subseq octets start header-end))
                                   :default-content-type digest-part-p)))
        (%apply-headers entity)
        (%parse-body entity octets (or body-start end) end decode depth)))))

(defun %parse-body (entity octets start end decode depth)
  "Fill ENTITY (its Content-Type and transfer encoding set) from OCTETS from
START to END, the octets after its header block: parts when it is multipart
(one level below DEPTH), else content."
  (if (multipart-p entity)
      (let* ((type (mime-content-type entity))
             (boundary (media-type-boundary type))
             (digest-p (string= "digest" (media-type-subtype type))))
        (unless boundary
          (error 'mime-parse-error :message "multipart missing boundary"))
        (%check-limit :max-depth *max-depth* (1+ depth) "multipart levels")
        (multiple-value-bind (preamble parts epilogue)
            (%split-multipart octets boundary start end)
          (setf (mime-preamble entity) preamble
                (mime-epilogue entity) epilogue
                (mime-parts entity)
                (mapcar (lambda (range)
                          (%parse-entity octets (car range) (cdr range) decode digest-p (1+ depth)))
                        parts))))
      (let ((body (subseq octets start end)))
        (setf (mime-content entity)
              (if decode
                  (decode-content body (mime-transfer-encoding entity))
                  body))))
  entity)

(defun parse-mime (source &key (decode t)
                            (max-octets *max-octets* max-octets-p)
                            (max-depth *max-depth*)
                            (max-parts *max-parts*)
                            (max-header-octets *max-header-octets*)
                            (max-parameters *max-parameters*))
  "Parse SOURCE (octets, PRINT-MIME's string, or a binary stream) as a MIME
entity. A header field whose octets are valid UTF-8 is read as UTF-8, any
other as ISO-8859-1 (and PRINT-MIME writes it back as those octets). A
string is octets, one character per octet: one holding a character above
U+00FF signals MIME-PARSE-ERROR. A part with no Content-Type keeps
MIME-CONTENT-TYPE NIL; EFFECTIVE-CONTENT-TYPE gives its RFC default.
Limits (0.5.0, #29; NIL is none): MAX-OCTETS in the whole message (0.7.0,
#42: 64 MiB for a stream; octets and strings are in memory already and are
held to it only when you give it), MAX-DEPTH multipart levels (default 64),
MAX-PARTS body parts in all (10000), MAX-HEADER-OCTETS in one header block
(256 KiB), MAX-PARAMETERS in one Content-Type or Content-Disposition
(1000). Going over one signals MIME-LIMIT-ERROR, a MIME-PARSE-ERROR."
  (let ((*max-depth* max-depth)
        (*max-parts* max-parts)
        (*max-header-octets* max-header-octets)
        (*max-parameters* max-parameters)
        (*parts-seen* 0)
        (octets (%entity-source-octets source max-octets max-octets-p)))
    (%parse-entity octets 0 (length octets) decode nil 0)))

(defun parse-mime-body (media-type body &key (decode t) transfer-encoding
                                          (max-octets *max-octets* max-octets-p)
                                          (max-depth *max-depth*)
                                          (max-parts *max-parts*)
                                          (max-header-octets *max-header-octets*)
                                          (max-parameters *max-parameters*))
  "Parse BODY as the content of an entity of MEDIA-TYPE, for a caller that
already has the Content-Type (an HTTP server with a multipart/form-data
request): no header block to build. MEDIA-TYPE is a MEDIA-TYPE or a string
to PARSE-MEDIA-TYPE; BODY is octets, a string of octet characters, or a
binary stream, as for PARSE-MIME. TRANSFER-ENCODING (a string or keyword,
default 7bit) is the body's Content-Transfer-Encoding. → a MIME-ENTITY with
that Content-Type and no header fields: multipart gives its parts, anything
else its content. The limits are PARSE-MIME's. Signals MIME-PARSE-ERROR (a
multipart type without a boundary, a body without its delimiters, a bad
media type) and MIME-LIMIT-ERROR."
  (let* ((*max-depth* max-depth)
         (*max-parts* max-parts)
         (*max-header-octets* max-header-octets)
         (*max-parameters* max-parameters)
         (*parts-seen* 0)
         (type (if (media-type-p media-type)
                   media-type
                   (parse-media-type media-type)))
         (entity (make-instance 'mime-entity :content-type type))
         (octets (%entity-source-octets body max-octets max-octets-p)))
    (when transfer-encoding
      (setf (mime-transfer-encoding entity)
            (normalize-transfer-encoding transfer-encoding)))
    (%parse-body entity octets 0 (length octets) decode 0)))

(defparameter +header-name-acronyms+
  '("MIME" "ID" "MD5" "DKIM" "ARC" "SPF" "IP")
  "Header name words printed in capitals: MIME-Version, Message-ID,
Content-MD5, DKIM-Signature, ARC-Seal, Received-SPF, X-Originating-IP.")

(defun canonical-header-name (name)
  "NAME as mail and HTTP software print it: each hyphen-separated word
capitalized, acronyms in capitals. \"mime-version\" → \"MIME-Version\",
\"content-transfer-encoding\" → \"Content-Transfer-Encoding\"."
  (with-output-to-string (out)
    (let ((start 0))
      (loop
        (let* ((end (or (position #\- name :start start) (length name)))
               (word (subseq name start end))
               (acronym (find word +header-name-acronyms+ :test #'string-equal)))
          (write-string (or acronym (string-capitalize word)) out)
          (when (>= end (length name))
            (return))
          (write-char #\- out)
          (setf start (1+ end)))))))

(defun %write-crlf (stream)
  (write-char #\Return stream)
  (write-char #\Newline stream))

(defun %formatted-field (name object)
  "Header field NAME's value from OBJECT, a MEDIA-TYPE or
CONTENT-DISPOSITION. One whose parameters hold a raw value is formatted as
octets and given as RAW-HEADER-TEXT, so PRINT-MIME writes those octets back
as they came. A parameter the formatter refuses (a control character, ...)
signals MIME-HEADER-ERROR for NAME, as any other field does; restart
USE-VALUE takes another object or a string to parse into one."
  (loop
    (let* ((media-type-p (media-type-p object))
           (format (if media-type-p #'format-media-type #'format-content-disposition))
           (parameters (if media-type-p
                           (media-type-parameters object)
                           (content-disposition-parameters object)))
           (problem nil)
           (text nil))
      (handler-case
          (setf text (if (some (lambda (p) (%raw-value-p (cdr p))) parameters)
                         (%mark-raw (let ((*octet-parameters* t)) (funcall format object)))
                         (funcall format object)))
        (mime-encode-error (c) (setf problem c)))
      (unless problem
        (return text))
      (restart-case (error 'mime-header-error
                           :name name :value object
                           :message (mime-error-message problem))
        (use-value (new-value)
          :report "Use another value for the field."
          :interactive %read-header-text
          (setf object (if (stringp new-value)
                           (if media-type-p
                               (parse-media-type new-value)
                               (parse-content-disposition new-value))
                           new-value)))))))

(defun %printed-headers (entity)
  "ENTITY's header fields as PRINT-MIME writes them: Content-Type,
Content-Disposition and Content-Transfer-Encoding rebuilt from its objects,
each in place of the first field of its name or appended. ENTITY's own
header list is left as it is (0.3.7, #25: printing used to write the
rebuilt fields back into it). → alist."
  (let ((headers (copy-alist (mime-headers entity))))
    (flet ((put (key value)
             (let ((cell (assoc key headers :test #'string-equal)))
               (if cell
                   (setf (cdr cell) value)
                   (setf headers (append headers (list (cons key value))))))))
      (let ((ct (mime-content-type entity))
            (cd (mime-content-disposition entity))
            (te (mime-transfer-encoding entity)))
        (when ct
          (put "content-type" (%formatted-field "content-type" ct)))
        (when cd
          (put "content-disposition" (%formatted-field "content-disposition" cd)))
        (when (and te (not (eq te :7bit)))
          (put "content-transfer-encoding" (string-downcase (symbol-name te))))))
    headers))

(defun %octet-string (string)
  "STRING the way PRINT-MIME writes header text: one character per UTF-8
octet. ASCII text comes back as it is."
  (if (every (lambda (c) (< (char-code c) 128)) string)
      string
      (%octets-to-ascii (encoding-protocol:encode string :encoding :utf-8))))

(defun %octet-text (source)
  "Preamble or epilogue SOURCE, octets (as parsed) or a string, one
character per octet."
  (if (stringp source)
      (%octet-string source)
      (%octets-to-ascii source)))

(defun %fold-point-p (line i)
  "Can LINE be folded before index I? Only before a single space between
two non-blank characters: unfolding (RFC 5322 2.2.3) then gives LINE back,
also through PARSE-HEADERS, and no folded line is blank."
  (and (< 0 i (1- (length line)))
       (char= (char line i) #\Space)
       (not (%ows-p (char line (1- i))))
       (not (%ows-p (char line (1+ i))))))

(defun %fold-header-line (line start limit)
  "LINE, one header field without its CRLF, as a list of lines of at most
LIMIT characters, cut before spaces at or after START (RFC 5322 2.2.3).
Each line after the first starts with the space it was cut before. A run
with no place to cut stays longer than LIMIT. LIMIT NIL: LINE as it is."
  (if (or (null limit) (<= (length line) limit))
      (list line)
      (let ((lines '())
            (from 0)
            (fit nil))
        (flet ((cut (at)
                 (push (subseq line from at) lines)
                 (setf from at
                       fit nil)))
          (loop for i from start below (length line)
                when (%fold-point-p line i)
                  do (loop while (> (- i from) limit)
                           do (if fit
                                  (cut fit)
                                  (progn (cut i) (return))))
                     (when (> i from)
                       (setf fit i)))
          (loop while (and fit (> (- (length line) from) limit))
                do (cut fit)))
        (push (subseq line from) lines)
        (nreverse lines))))

(defun %header-field-lines (name value max-line-length &optional raw)
  "The header field NAME: VALUE as PRINT-MIME writes it, as a list of lines
without CRLF: NAME must be ftext and VALUE hold no CR or LF (see
%HEADER-NAME-PROBLEM, %PRINTED-VALUE-PROBLEM), the text is UTF-8 octets,
folded to MAX-LINE-LENGTH inside the value (never before its first word,
which would leave the name alone on a line and shorten nothing). RAW: VALUE
is a parsed field that was not UTF-8, one character per octet, and goes
back out as those octets. With a MAX-LINE-LENGTH, a line that stays longer
than RFC 5322's 998 (2.1.1, a MUST) for want of a space signals
MIME-HEADER-ERROR: a relay would break or refuse it. Each problem has a
USE-VALUE restart."
  (let* ((name (%checked-header-name name #'%header-name-problem))
         (printed-name (canonical-header-name name)))
    (loop
      (setf value (%checked-header-value name value #'%printed-value-problem))
      (let* ((octets (if (and raw (every (lambda (c) (< (char-code c) 256)) value))
                         value
                         (%octet-string value)))
             (lines (%fold-header-line (concatenate 'string printed-name ": " octets)
                                       (+ 2 (length printed-name))
                                       max-line-length))
             (long (and max-line-length
                        (find-if (lambda (line) (> (length line) 998)) lines))))
        (unless long
          (return lines))
        (restart-case
            (error 'mime-header-error
                   :name name :value value
                   :message (format nil "a line of ~D octets has no space to fold it within RFC 5322's 998 (2.1.1); a relay would break or refuse it"
                                    (length long)))
          (use-value (new-value)
            :report "Use another header value."
            :interactive %read-header-text
            (setf value new-value
                  raw nil)))))))

(defun %delimiter-line-p (text boundary)
  "Does TEXT hold a line that starts with --BOUNDARY as a delimiter, so that
a parser would end a part there? A line starts after LF or CR, or at 0."
  (let* ((dash (concatenate 'string "--" boundary))
         (next (%pattern-scanner dash text)))
    (loop for at = (funcall next 0) then (funcall next (1+ at))
          while at
            thereis (and (or (zerop at)
                             (member (char text (1- at)) '(#\Newline #\Return)))
                         (let ((after (+ at (length dash))))
                           (or (>= after (length text))
                               (member (char text after)
                                       '(#\- #\Space #\Tab #\Return #\Newline))))))))

(defun %with-boundary (media-type boundary)
  "A copy of MEDIA-TYPE whose boundary parameter is BOUNDARY."
  (make-media-type (media-type-type media-type)
                   (media-type-subtype media-type)
                   (if (media-type-boundary media-type)
                       (mapcar (lambda (p)
                                 (if (string= "boundary" (car p))
                                     (cons "boundary" boundary)
                                     p))
                               (media-type-parameters media-type))
                       (append (media-type-parameters media-type)
                               (list (cons "boundary" boundary))))))

(defun %boundary-wire (media-type)
  "MEDIA-TYPE's boundary as its delimiter lines carry it, one character per
octet: a raw boundary (parsed, not UTF-8) as its octets, as the Content-Type
field carries it, any other as UTF-8."
  (let ((boundary (cdr (assoc "boundary" (media-type-parameters media-type) :test #'string=))))
    (if (%raw-value-p boundary)
        (%raw-text boundary)
        (%octet-string boundary))))

(defun %printed-parts (entity max-line-length)
  "The parts of multipart ENTITY, printed. Neither its preamble nor a part
may hold a delimiter line of its boundary: the part would end there and the
rest be read as further parts with their own headers. Else signal
MIME-BOUNDARY-ERROR; restart USE-VALUE takes another boundary. → strings."
  (loop
    (let ((boundary (and (mime-content-type entity)
                         (media-type-boundary (mime-content-type entity)))))
      (unless boundary
        (error 'mime-encode-error :message "multipart encode needs a boundary"))
      (let* ((printed (mapcar (lambda (part)
                                (print-mime part :max-line-length max-line-length))
                              (mime-parts entity)))
             (dash (%boundary-wire (mime-content-type entity)))
             (clash (cond
                      ((and (mime-preamble entity)
                            (%delimiter-line-p (%octet-text (mime-preamble entity)) dash))
                       "the preamble")
                      (t
                       (let ((i (position-if (lambda (text) (%delimiter-line-p text dash))
                                             printed)))
                         (and i (format nil "part ~D" i)))))))
        (unless clash
          (return printed))
        (restart-case
            (error 'mime-boundary-error
                   :boundary boundary
                   :message (format nil "~A holds the delimiter line --~A, which would end it early"
                                    clash boundary))
          (use-value (new-boundary)
            :report "Use another boundary."
            :interactive %read-header-text
            (setf (mime-content-type entity)
                  (%with-boundary (mime-content-type entity) new-boundary))))))))

(defun print-mime (entity &key stream (max-line-length 998))
  "Serialize ENTITY. Returns a string unless STREAM is supplied.

The text is octets, one character per octet (ISO-8859-1): body octets as
they are and header text as UTF-8 (RFC 6532), so the string is written to
the wire through ISO-8859-1 (or use PRINT-MIME-OCTETS) and PARSE-MIME reads
it back whatever the header text. A parsed field whose octets were not
UTF-8 (a RAW-HEADER-TEXT) is written back as those octets, so a relay keeps
it. ENTITY's header list is not changed: Content-Type, Content-Disposition
and Content-Transfer-Encoding are rebuilt from its objects for the output
only.

Header names are printed with CANONICAL-HEADER-NAME (the model keeps them
lowercase). A header line longer than MAX-LINE-LENGTH octets is folded
before a space (RFC 5322 2.2.3); the default 998 is RFC 5322 2.1.1's limit,
mail passes 78, and NIL never folds (HTTP has no line limit). A form-data
Content-Disposition (RFC 7578, HTTP) is never folded or refused for length:
it has no continuations, and servers do not unfold it. A field that would
forge others or break the header block, a value holding CR or LF, a name
that is not ftext, a parameter the formatter refuses, or a line that stays
over 998 for want of a space, signals MIME-HEADER-ERROR (restart
USE-VALUE). A multipart whose preamble or part holds its own delimiter line
signals MIME-BOUNDARY-ERROR (restart USE-VALUE takes another boundary).
Everything, the body's encoding included, is checked before anything is
written to STREAM."
  (check-type entity mime-entity)
  (check-type max-line-length (or null (integer 1)))
  (let* ((parts (when (multipart-p entity)
                  (%printed-parts entity max-line-length)))
         (form-data (let ((cd (mime-content-disposition entity)))
                      (and cd (string= "form-data" (content-disposition-type cd)))))
         (lines (loop for (name . value) in (%printed-headers entity)
                      append (%header-field-lines
                              name (header-text value)
                              (if (and form-data (string-equal name "content-disposition"))
                                  nil
                                  max-line-length)
                              (%raw-value-p value))))
         (body (unless (multipart-p entity)
                 (let ((wired (encode-content (or (mime-content entity) #())
                                              (mime-transfer-encoding entity))))
                   (if (stringp wired) wired (%octets-to-ascii wired))))))
    (flet ((emit (out)
             (dolist (line lines)
               (write-string line out)
               (%write-crlf out))
             (%write-crlf out)
             (if (multipart-p entity)
                 (let ((boundary (%boundary-wire (mime-content-type entity))))
                   (when (mime-preamble entity)
                     (write-string (%octet-text (mime-preamble entity)) out)
                     (%write-crlf out))
                   (dolist (part parts)
                     (write-string "--" out)
                     (write-string boundary out)
                     (%write-crlf out)
                     (write-string part out)
                     (%write-crlf out))
                   (write-string "--" out)
                   (write-string boundary out)
                   (write-string "--" out)
                   (%write-crlf out)
                   (when (mime-epilogue entity)
                     (write-string (%octet-text (mime-epilogue entity)) out)))
                 (write-string body out))))
      (if stream
          (progn (emit stream) (values))
          (with-output-to-string (o)
            (emit o))))))

(defun print-mime-octets (entity &key (max-line-length 998))
  "PRINT-MIME's text of ENTITY as the octets that go on the wire."
  (%ascii-to-octets (print-mime entity :max-line-length max-line-length)))

(defun make-text-entity (text &key (subtype "plain") (charset "utf-8")
                                disposition-type name filename)
  "A text/SUBTYPE entity of TEXT, encoded in CHARSET (UTF-8 when NIL), 8bit,
or base64 when the octets are not 8bit text: a UTF-16 or UTF-32 charset
(its octets hold NUL and stray CR / LF octets), or any NUL (RFC 2045 2.8).
A CHARSET encoding-protocol does not know, or TEXT it cannot encode,
signals MIME-ENCODE-ERROR: the label would not match the octets."
  (let* ((encoding (if charset
                       (or (%charset-encoding charset)
                           (error 'mime-encode-error
                                  :message (format nil "unknown charset ~S" charset)))
                       :utf-8))
         (octets (handler-case (encoding-protocol:encode text :encoding encoding)
                   (encoding-protocol:encoding-error (c)
                     (error 'mime-encode-error
                            :message (format nil "cannot encode the text in charset ~S: ~A"
                                             charset c)))))
         (wide (let ((name (symbol-name encoding)))
                 (or (search "UTF-16" name) (search "UTF-32" name)
                     (search "UCS-2" name) (search "UCS-4" name)
                     (find 0 octets))))
         (entity (make-instance 'mime-entity
                                :content-type (make-media-type "text" subtype
                                                               (when charset
                                                                 (list (cons "charset" charset))))
                                :content octets
                                :transfer-encoding (if wide :base64 :8bit))))
    (when (or disposition-type name filename)
      (setf (mime-content-disposition entity)
            (make-content-disposition (or disposition-type "inline")
                                      (append (when name (list (cons "name" name)))
                                              (when filename (list (cons "filename" filename)))))))
    entity))

(defun make-binary-entity (octets &key (type "application") (subtype "octet-stream")
                                    disposition-type name filename)
  (let ((entity (make-instance 'mime-entity
                               :content-type (make-media-type type subtype)
                               :content (%as-octets octets)
                               :transfer-encoding :base64)))
    (when (or disposition-type name filename)
      (setf (mime-content-disposition entity)
            (make-content-disposition (or disposition-type "attachment")
                                      (append (when name (list (cons "name" name)))
                                              (when filename (list (cons "filename" filename)))))))
    entity))

(defun %random-boundary ()
  "\"----cl-stack-\" and 32 hex digits, 128 random bits. With a secrets-protocol
backend loaded (crypto-backend-ironclad: the OS CSPRNG) they come from it;
without one, from a fresh (MAKE-RANDOM-STATE T) per boundary, which SBCL
seeds from /dev/urandom or CryptGenRandom (#6)."
  (concatenate 'string "----cl-stack-"
               (if secrets-protocol:*secrets-backend*
                   (secrets-protocol:token-hex 16)
                   (format nil "~(~32,'0x~)" (random (ash 1 128) (make-random-state t))))))

(defun make-multipart-entity (parts &key (subtype "mixed") boundary)
  "A multipart/SUBTYPE entity of PARTS. BOUNDARY defaults to %RANDOM-BOUNDARY,
so no part content can know it in advance (PRINT-MIME also refuses a part
that holds its delimiter line)."
  (let ((boundary (or boundary (%random-boundary))))
    (make-instance 'mime-entity
                   :content-type (make-media-type "multipart" subtype
                                                  (list (cons "boundary" boundary)))
                   :parts parts
                   :transfer-encoding :7bit)))

(defun %field-entity (name value)
  (cond
    ((mime-entity-p value) value)
    ((and (consp value) (or (getf value :content) (getf value :filename)))
     (let* ((content (getf value :content))
            (filename (getf value :filename))
            (ct (getf value :content-type))
            (parsed (when ct (parse-media-type ct))))
       (if (or filename (and content (not (stringp content))))
           (make-binary-entity (or content #())
                               :type (if parsed (media-type-type parsed) "application")
                               :subtype (if parsed (media-type-subtype parsed) "octet-stream")
                               :disposition-type "form-data"
                               :name (string name)
                               :filename filename)
           (make-text-entity (if (stringp content) content "")
                             :disposition-type "form-data"
                             :name (string name)
                             :filename filename))))
    ((or (stringp value) (null value))
     (make-text-entity (or value "")
                       :disposition-type "form-data"
                       :name (string name)))
    ((vectorp value)
     (make-binary-entity value
                         :disposition-type "form-data"
                         :name (string name)))
    (t
     (error 'mime-encode-error
            :message (format nil "cannot make form field ~S from ~S" name (type-of value))))))

(defun make-form-data (fields &key boundary)
  "FIELDS is an alist of (name . value) or a hash-table. VALUE is string, octets, plist, or entity."
  (let ((parts (cond
                 ((hash-table-p fields)
                  (let ((acc '()))
                    (maphash (lambda (k v) (push (%field-entity k v) acc)) fields)
                    (nreverse acc)))
                 ((listp fields)
                  (mapcar (lambda (pair)
                            (%field-entity (car pair) (cdr pair)))
                          fields))
                 (t
                  (error 'mime-encode-error :message "make-form-data expects an alist or hash-table")))))
    (make-multipart-entity parts :subtype "form-data" :boundary boundary)))
