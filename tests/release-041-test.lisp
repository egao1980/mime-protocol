(in-package #:mime-protocol/tests)

;;; 0.4.1: boundaries from secrets-protocol (#6); OWS around "=" in
;;; Content-Disposition (RFC 6266 section 5 examples).

(defclass %fixed-secrets (secrets-protocol:secrets-backend) ()
  (:documentation "Every random octet is #xAB."))

(defmethod secrets-protocol:backend-random-bytes ((b %fixed-secrets) n)
  (make-array n :element-type '(unsigned-byte 8) :initial-element #xab))

(defun %default-boundary ()
  (media-type-boundary (mime-content-type (make-multipart-entity '()))))

(deftest boundary-from-secrets-backend
  (let ((secrets-protocol:*secrets-backend* (make-instance '%fixed-secrets)))
    (ok (string= (format nil "----cl-stack-~{~A~}" (loop repeat 16 collect "ab"))
                 (%default-boundary)))))

(deftest boundary-without-secrets-backend
  (let ((secrets-protocol:*secrets-backend* nil)
        (seed (make-random-state nil)))
    (flet ((draw ()
             (let ((*random-state* (make-random-state seed)))
               (%default-boundary))))
      (ok (string/= (draw) (draw)) "not from CL:*RANDOM-STATE*"))
    (ok (= 45 (length (%default-boundary))) "----cl-stack- and 32 hex digits")))

(deftest disposition-ows-around-equals
  (ok (string= "an example.html"
               (disposition-filename
                (parse-content-disposition "INLINE; FILENAME= \"an example.html\""))))
  (ok (string= (format nil "~C rates" (code-char #x20ac))
               (disposition-filename
                (parse-content-disposition
                 "attachment; filename*= UTF-8''%e2%82%ac%20rates"))))
  (ok (string= "a.txt"
               (disposition-filename
                (parse-content-disposition "attachment; filename = a.txt")))))
