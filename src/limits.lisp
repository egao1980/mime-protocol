(in-package #:mime-protocol)

;;;; Parse limits (0.5.0, #29). PARSE-MIME and PARSE-MIME-BODY bind these
;;;; from their keyword arguments; NIL is no limit.

(defvar *max-octets* (* 64 1024 1024)
  "PARSE-MIME's default :MAX-OCTETS: octets read from a stream source.")

(defvar *max-depth* 64
  "PARSE-MIME's default :MAX-DEPTH: multipart levels, one inside the other.")

(defvar *max-parts* 10000
  "PARSE-MIME's default :MAX-PARTS: body parts in the whole entity, at any level.")

(defvar *max-header-octets* (* 256 1024)
  "PARSE-MIME's default :MAX-HEADER-OCTETS: octets in one header block.")

(defvar *max-parameters* 1000
  "Default :MAX-PARAMETERS of PARSE-MIME, PARSE-MEDIA-TYPE and
PARSE-CONTENT-DISPOSITION: parameters in one field.")

(defvar *parts-seen* 0
  "Body parts found so far by the running PARSE-MIME.")

(defun %check-limit (limit maximum value what)
  "Signal MIME-LIMIT-ERROR for LIMIT when VALUE is over MAXIMUM (NIL: no limit)."
  (when (and maximum (> value maximum))
    (error 'mime-limit-error
           :limit limit
           :maximum maximum
           :message (format nil "~A: ~D" what value))))
