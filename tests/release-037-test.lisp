(in-package #:mime-protocol/tests)

;;; 0.3.7 (mime-protocol#25): raw state as a type, mixed continuations,
;;; repeated parameters, long Content-Type parameters, long form-data
;;; filenames, parameter controls as MIME-HEADER-ERROR, and the style items.
;;; Helpers %R2-OCTETS, %R2-HEADER-LINES (adversarial-r2-test.lisp),
;;; %R3-TEXT and %R3-HEADER-BLOCK (adversarial-r3-test.lisp).
;;;
;;; Python 3.13.18 email comparisons, 2026-12-01, frozen in the comments.

(defun %r37-field (wire prefix)
  "The header line of WIRE (octets) that starts with PREFIX, as text."
  (find-if (lambda (line) (eql 0 (search prefix line)))
           (%r2-header-lines (%r3-text wire))))

;;; 1. Raw state is a type (RAW-HEADER-TEXT), not a string's identity.

(defparameter +r37-privet+ (%r2-octets #xCF #xF0 #xE8 #xE2 #xE5 #xF2)
  "\"Привет\" in windows-1251: not UTF-8.")

(defun %r37-raw-message ()
  (parse-mime (%r2-octets "Subject: " +r37-privet+ 13 10
                          "X-A: caf" #xC3 #xA9 13 10
                          "X-A: caf" #xE9 13 10
                          "Content-Disposition: attachment; filename=\"" +r37-privet+ ".txt\"" 13 10
                          13 10 "body")))

(deftest raw-fields-are-raw-header-text
  (let* ((e (%r37-raw-message))
         (x-a (remove "x-a" (mime-headers e) :key #'car :test-not #'string=)))
    (ok (raw-header-text-p (cdr (assoc "subject" (mime-headers e) :test #'string=))))
    (ok (equalp +r37-privet+
                (coerce (raw-header-text-octets (cdr (assoc "subject" (mime-headers e) :test #'string=)))
                        '(vector (unsigned-byte 8)))))
    ;; Both X-A read as "café", but only the ISO-8859-1 one is raw: the two
    ;; values no longer look alike while printing differently.
    (ok (stringp (cdr (first x-a))) "the UTF-8 field is a string")
    (ok (raw-header-text-p (cdr (second x-a))) "the ISO-8859-1 field is raw")
    (ok (raw-header-text-p (cdr (assoc "filename" (content-disposition-parameters
                                                   (mime-content-disposition e))
                                       :test #'string=)))
        "a parameter parsed out of a raw field is raw")
    (ok (stringp (header-value e "subject")) "HEADER-VALUE gives a string")))

(deftest a-destructive-edit-of-header-value-leaves-the-field
  ;; 0.3.6: HEADER-VALUE returned the marked string itself; adding a
  ;; character above U+00FF to it sent the whole field out as UTF-8.
  ;; Called through its symbol so no compiler derives a string type for it.
  (let* ((e (%r37-raw-message))
         (text (funcall 'header-value e "subject")))
    (ok (typep text '(array character (*))) "a string of CHARACTER")
    (setf (aref text 0) (code-char #x4E2D))
    (ok (search (%r2-octets "Subject: " +r37-privet+ 13 10) (print-mime-octets e))
        "the Subject still goes out as its octets")))

(deftest raw-headers-survive-copying-and-a-readable-print
  ;; 0.3.6: COPY-SEQ / re-reading a printed value lost the weak-table mark.
  (let* ((e (%r37-raw-message))
         (copied (make-instance 'mime-entity
                                :headers (copy-tree (mime-headers e))))
         (read (make-instance 'mime-entity
                              :headers (with-standard-io-syntax
                                         (read-from-string
                                          (prin1-to-string (mime-headers e)))))))
    (dolist (entity (list copied read))
      (ok (search (%r2-octets "Subject: " +r37-privet+ 13 10) (print-mime-octets entity))
          "the Subject goes out as its octets"))))

(deftest a-raw-header-prints-readably-without-read-eval
  ;; #36: a Lisp may refuse to print an (unsigned-byte 8) vector readably
  ;; (Miser does), so the octets are printed as a general vector.
  (let* ((raw (cdr (assoc "subject" (mime-headers (%r37-raw-message)) :test #'string=)))
         (text (with-standard-io-syntax
                   (let ((*read-eval* nil)) (prin1-to-string raw))))
         (read (with-standard-io-syntax
                   (let ((*read-eval* nil)) (read-from-string text)))))
    (ok (search "#(207 " text) "the octets are a plain #(...)")
    (ok (raw-header-text-p read))
    (ok (equalp raw read))
    (ok (string= (header-text raw) (header-text read)))))

(deftest a-new-string-is-new-text
  ;; SET-HEADER of the field's own text (a fresh string) is new text: UTF-8.
  (let ((e (%r37-raw-message)))
    (set-header e "subject" (header-value e "subject"))
    (ok (search (%r2-octets "Subject: " #xC3 #x8F) (print-mime-octets e)))))

;;; 2. A mixed continuation set from a raw field keeps the raw octet.

(deftest a-mixed-continuation-keeps-the-raw-octet
  ;; filename*0*=UTF-8''%41; filename*1="<E9>.txt": 0.3.6 %-encoded the E9 as
  ;; UTF-8 (%C3%A9) and read "Aé.txt". Python reads the octets 41 E9 2E ...
  ;; as UTF-8 with replacement: 'A�.txt' (compat32 and policy.default).
  ;; We keep the octets: the joined ext-value is UTF-8''%41%E9.txt, which is
  ;; not UTF-8, so DISPOSITION-FILENAME refuses it as it refuses any such
  ;; ext-value, rather than read another name.
  (let* ((e (parse-mime (%r2-octets "Content-Disposition: attachment; filename*0*=UTF-8''%41; filename*1=\""
                                    #xE9 ".txt\"" 13 10 13 10 "x")))
         (d (mime-content-disposition e))
         (wire (print-mime-octets e)))
    (ok (equal "UTF-8''%41%E9.txt" (disposition-parameter d "filename*")))
    (ok (signals (disposition-filename d) 'mime-parse-error))
    (ok (search "%41%E9.txt" (%r37-field wire "Content-Disposition:")) "relayed as %E9")
    (ok (not (search "%C3%A9" (%r3-text wire))) "not as the UTF-8 of its ISO-8859-1 reading")))

;;; 3. A repeated parameter is written once.

(deftest-parametrize a-repeated-parameter-is-written-once
    ((one two)
     ("é1.txt" "é2.txt")
     ("a1.txt" "a2.txt"))
  ;; 0.3.6 wrote two filename* for the non-ASCII pair. Python 3.13
  ;; policy.default parses "attachment; filename=\"é1.txt\";
  ;; filename=\"é2.txt\"" as {'filename': 'é1.txt'} ("duplicate parameter
  ;; name; duplicate(s) ignored") and writes one filename*; get_filename()
  ;; is a1.txt for the ASCII pair.
  (let* ((text (format-content-disposition
                (make-content-disposition "attachment"
                                          `(("filename" . ,one) ("filename" . ,two)))))
         (back (parse-content-disposition text)))
    (ok (= 1 (length (content-disposition-parameters back))) text)
    (ok (equal one (disposition-filename back)) text)))

;;; 4. Long Content-Type parameters are continued.

(deftest-parametrize long-content-type-parameters-print-and-read-back
    ((label name)
     ("1000 ASCII" (make-string 1000 :initial-element #\a))
     ("400 CJK" (make-string 400 :initial-element (code-char #x4E2D))))
  ;; 0.3.6 refused both at 998 (FORMAT-MEDIA-TYPE had no continuations).
  ;; Python 3.13 EmailMessage.set_param("name", ...) writes
  ;; name*0*=us-ascii''aaa...; / name*0*=utf-8''%E4%B8%AD...; with every line
  ;; within 78, and get_param("name") reads it back.
  (let ((e (make-instance 'mime-entity
                          :content-type (make-media-type "application" "octet-stream"
                                                         `(("name" . ,name)))
                          :content (coerce #(1 2 3) '(vector (unsigned-byte 8)))
                          :transfer-encoding :base64)))
    (dolist (limit '(998 78))
      (let ((wire (handler-case (print-mime e :max-line-length limit)
                    (mime-header-error (c) c))))
        (ok (stringp wire) (format nil "~A prints at ~D" label limit))
        (when (stringp wire)
          (ok (every (lambda (l) (<= (length l) limit)) (%r2-header-lines wire))
              (format nil "~A: every header line within ~D" label limit))
          (ok (equal name (media-type-parameter (mime-content-type (parse-mime wire)) "name"))
              "the name reads back"))))))

(deftest boundary-and-charset-are-never-continued
  (let* ((boundary (make-string 70 :initial-element #\b))
         (text (format-media-type (make-media-type "multipart" "mixed"
                                                   `(("boundary" . ,boundary))))))
    (ok (equal (format nil "multipart/mixed; boundary=~A" boundary) text))))

;;; 5. A long form-data filename prints at the default line length.

(deftest a-long-form-data-filename-prints-at-the-default
  ;; 0.3.6 refused a filename over ~990 characters at :max-line-length 998:
  ;; form-data has no continuations (RFC 7578 4.2). The field is HTTP, not
  ;; mail: it is written whole, never folded (servers do not unfold).
  (let* ((filename (concatenate 'string (make-string 600 :initial-element #\a)
                                " " (make-string 600 :initial-element #\b) ".txt"))
         (form (make-form-data `(("f" . (:content ,(coerce #(1 2) '(vector (unsigned-byte 8)))
                                         :filename ,filename)))
                               :boundary "b"))
         (wire (handler-case (print-mime form) (mime-header-error (c) c))))
    (ok (stringp wire) "prints")
    (when (stringp wire)
      (let ((part (first (mime-parts (parse-mime wire)))))
        (ok (equal filename (disposition-filename (mime-content-disposition part)))
            "the filename reads back, unfolded")))))

;;; 6. Controls in parameters: MIME-HEADER-ERROR with USE-VALUE; DEL alike.

(deftest-parametrize a-parsed-parameter-control-is-a-header-error-with-use-value
    ((field replacement expected)
     ("Content-Type: text/plain; name=\"a~Cb\"" "text/plain" "Content-Type: text/plain")
     ("Content-Disposition: attachment; filename=\"a~Cb\"" "attachment" "Content-Disposition: attachment"))
  ;; 0.3.6 signalled MIME-ENCODE-ERROR with no restart for a VT here, while
  ;; any other field gets MIME-HEADER-ERROR with USE-VALUE.
  (let ((e (parse-mime (%r2-octets (format nil field (code-char 11)) 13 10 13 10 "x"))))
    (ok (signals (print-mime e) 'mime-header-error))
    (let ((wire (handler-bind ((mime-header-error
                                 (lambda (c)
                                   (declare (ignore c))
                                   (invoke-restart 'use-value replacement))))
                  (print-mime e))))
      (ok (search expected wire) wire))))

(deftest del-is-refused-in-fields-and-parameters-alike
  ;; 0.3.6 refused DEL in a parameter but wrote it in an unstructured field.
  ;; RFC 5322 3.2.5 has no DEL in a field body (obs-utext only).
  (let ((del (string (code-char 127))))
    (ok (signals (set-header (make-text-entity "x") "Subject" (format nil "a~Ab" del))
                 'mime-header-error))
    (ok (signals (format-content-disposition
                  (make-content-disposition "attachment" `(("filename" . ,(format nil "a~Ab" del)))))
                 'mime-header-error))
    (ok (search "=?utf-8?b?" (encode-header-text (format nil "a~Ab" del)))
        "ENCODE-HEADER-TEXT still takes it, as an encoded-word")))

;;; 7. Style.

(deftest-parametrize constructors-check-types-and-names
    ((thunk)
     ((lambda () (make-media-type "te xt" "plain")))
     ((lambda () (make-media-type "text" "pl/ain")))
     ((lambda () (make-media-type "text" "plain" '(("na me" . "x")))))
     ((lambda () (make-media-type "text" "plain" '(("name" . 1)))))
     ((lambda () (make-content-disposition "attach;ment")))
     ((lambda () (make-content-disposition "attachment" '(("file=name" . "x"))))))
  (ok (signals (funcall thunk) 'mime-encode-error)))

(deftest print-mime-leaves-the-header-list
  (let ((e (make-text-entity "x" :filename "a.txt")))
    (print-mime e)
    (ok (null (mime-headers e)) "no fields written into a new entity"))
  (let ((e (parse-mime (%r2-octets "Content-Type: text/plain" 13 10 13 10 "x"))))
    (setf (mime-content-type e) (make-media-type "text" "html"))
    (ok (search "Content-Type: text/html" (print-mime e)))
    (ok (equal "text/plain" (header-value e "content-type")) "the parsed field is kept")))

(deftest utf-16-text-is-base64
  ;; Python: MIMEText("A", _charset="utf-16") is base64. 8bit allows no NUL.
  (let* ((e (make-text-entity "A" :charset "utf-16"))
         (back (parse-mime (print-mime e))))
    (ok (eq :base64 (mime-transfer-encoding e)))
    (ok (equalp (mime-content e) (mime-content back)))))

(deftest encoding-nil-gives-the-empty-string
  (ok (equal "" (encode-encoded-words nil)))
  (ok (equal "" (encode-header-text nil))))

(deftest a-single-dash-after-the-boundary-is-no-delimiter
  ;; Python 3.13 compat32: one part, 'one\r\n--b-x\r\nnot a part'.
  (let ((e (parse-mime (%r2-octets "Content-Type: multipart/mixed; boundary=b" 13 10 13 10
                                   "--b" 13 10 "Content-Type: text/plain" 13 10 13 10
                                   "one" 13 10 "--b-x" 13 10 "not a part" 13 10
                                   "--b--" 13 10))))
    (ok (= 1 (length (mime-parts e))))
    (ok (equalp (%r2-octets "one" 13 10 "--b-x" 13 10 "not a part")
                (mime-content (first (mime-parts e)))))))
