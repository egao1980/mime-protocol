(in-package #:mime-protocol/tests)

;;; 0.4.0: effective-content-type (#13), ext-values decoded at parse time
;;; (#11), parse-mime-body (#8).
;;;
;;; Python 3.13 email comparisons, 2026-12-08, frozen in the comments.

(defun %r40-lines (&rest lines)
  (format nil "~{~A~^~C~C~}"
          (loop for (l . more) on lines
                collect l
                when more collect #\Return and collect #\Newline)))

;;; #13. A part with no Content-Type: text/plain; charset=us-ascii (RFC 2045
;;; 5.2), message/rfc822 inside multipart/digest (RFC 2046 5.1.5). Python:
;;; get_content_type() => 'text/plain' / 'message/rfc822'.

(deftest effective-content-type-defaults
  (let* ((wire (%r40-lines "Content-Type: multipart/mixed; boundary=b" ""
                      "--b" "" "one"
                      "--b" "Content-Type: image/png" "" "x"
                      "--b--" ""))
         (e (parse-mime wire))
         (parts (mime-parts e))
         (plain (effective-content-type (first parts))))
    (ok (null (mime-content-type (first parts))) "the slot stays NIL")
    (ok (string= "text/plain" (media-type-essentials plain)))
    (ok (string= "us-ascii" (media-type-charset plain)))
    (ok (string= "image/png" (media-type-essentials (effective-content-type (second parts)))))
    (ok (eq (mime-content-type e) (effective-content-type e)))
    ;; print o parse stays a fixed point: no Content-Type is added.
    (ok (string= wire (print-mime e)))
    (ok (string= "text/plain"
                 (media-type-essentials (effective-content-type (make-instance 'mime-entity))))))
  (let* ((wire (%r40-lines "Content-Type: multipart/digest; boundary=b" ""
                      "--b" "" "Subject: x" "" "body"
                      "--b" "Content-Type: text/plain" "" "t"
                      "--b--" ""))
         (parts (mime-parts (parse-mime wire))))
    (ok (string= "message/rfc822" (media-type-essentials (effective-content-type (first parts)))))
    (ok (string= "text/plain" (media-type-essentials (effective-content-type (second parts)))))))

;;; #11. In form-data a filename* is decoded when the body is parsed, so a
;;; bad one is a parse error (an HTTP 4xx), with restarts. In mail it is kept
;;; as it came (a relay still parses it, see release-037-test) and
;;; DISPOSITION-FILENAME offers the same restarts.

(defparameter +r40-bad-star+
  (%r40-lines "Content-Type: multipart/form-data; boundary=b" ""
              "--b"
              "Content-Disposition: form-data; name=\"f\"; filename=\"a.txt\"; filename*=x-unknown''a.txt"
              "" "x"
              "--b--" ""))

(deftest form-data-ext-value-checked-at-parse
  (ok (signals (parse-mime +r40-bad-star+) 'mime-parse-error))
  (ok (signals (parse-content-disposition
                "form-data; name=\"f\"; filename=\"a.txt\"; filename*=utf-8''%FF%FE.txt")
               'mime-parse-error))
  ;; CONTINUE drops the bad parameter: the plain filename is left.
  (let* ((e (handler-bind ((mime-parse-error #'continue))
              (parse-mime +r40-bad-star+)))
         (cd (mime-content-disposition (first (mime-parts e)))))
    (ok (string= "a.txt" (disposition-filename cd)))
    (ok (null (disposition-parameter cd "filename*"))))
  ;; USE-VALUE keeps another value; it must still read as the filename.
  (let ((cd (handler-bind ((mime-parse-error (lambda (c)
                                               (declare (ignore c))
                                               (use-value "a.txt"))))
              (parse-content-disposition
               "form-data; name=\"f\"; filename=\"a.txt\"; filename*=x-unknown''a.txt"))))
    (ok (string= "a.txt" (disposition-filename cd)))))

(deftest disposition-filename-restarts
  ;; Python 3.13 get_filename() gives 'a.txt' for this field.
  (let ((cd (parse-content-disposition "attachment; filename=\"a.txt\"; filename*=x-unknown''b.txt")))
    (ok (signals (disposition-filename cd) 'mime-parse-error))
    (ok (string= "a.txt" (handler-bind ((mime-parse-error #'continue))
                           (disposition-filename cd))))
    (ok (string= "c.txt" (handler-bind ((mime-parse-error (lambda (c)
                                                            (declare (ignore c))
                                                            (use-value "c.txt"))))
                           (disposition-filename cd)))))
  (ok (null (handler-bind ((mime-parse-error #'continue))
              (disposition-filename (parse-content-disposition "attachment; filename*=x-unknown''b.txt")))))
  (ok (string= "éé.txt" (disposition-filename
                         (parse-content-disposition
                          "attachment; filename*0*=utf-8''%C3%A9; filename*1*=%C3%A9.txt")))))

;;; #8. parse-mime-body: a media type and a body, no header block.

(deftest parse-mime-body-form-data
  (let* ((body (%r40-lines "--xyz"
                      "Content-Disposition: form-data; name=\"a\""
                      "" "1"
                      "--xyz"
                      "Content-Disposition: form-data; name=\"f\"; filename=\"r.txt\""
                      "Content-Type: text/plain"
                      "" "hello"
                      "--xyz--" ""))
         (octets (map '(vector (unsigned-byte 8)) #'char-code body)))
    (dolist (mt (list "multipart/form-data; boundary=xyz"
                      (parse-media-type "multipart/form-data; boundary=xyz")))
      (dolist (source (list octets body))
        (let* ((e (parse-mime-body mt source))
               (parts (mime-parts e)))
          (ok (multipart-p e))
          (ok (string= "multipart/form-data" (media-type-essentials (mime-content-type e))))
          (ok (= 2 (length parts)))
          (ok (string= "a" (disposition-name (mime-content-disposition (first parts)))))
          (ok (string= "r.txt" (disposition-filename (mime-content-disposition (second parts)))))
          (ok (equalp (map 'vector #'char-code "hello") (mime-content (second parts))))
          ;; The same tree parse-mime gives with a header block in front.
          (let ((whole (parse-mime (concatenate 'string
                                                "Content-Type: multipart/form-data; boundary=xyz"
                                                (string #\Return) (string #\Newline)
                                                (string #\Return) (string #\Newline)
                                                body))))
            (ok (equalp (mapcar #'mime-content (mime-parts whole))
                        (mapcar #'mime-content parts)))))))))

(deftest parse-mime-body-edges
  (let ((e (parse-mime-body "text/plain; charset=utf-8" "hi")))
    (ok (not (multipart-p e)))
    (ok (equalp (map 'vector #'char-code "hi") (mime-content e))))
  (let ((e (parse-mime-body "application/octet-stream" "aGk=" :transfer-encoding "base64")))
    (ok (equalp (map 'vector #'char-code "hi") (mime-content e))))
  (ok (signals (parse-mime-body "multipart/form-data" "--b--") 'mime-parse-error)
      "multipart without a boundary")
  (ok (signals (parse-mime-body "multipart/form-data; boundary=b" "no delimiter")
               'mime-parse-error))
  (ok (signals (parse-mime-body "not a type" "") 'mime-parse-error)))
