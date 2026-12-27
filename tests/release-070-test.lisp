(in-package #:mime-protocol/tests)

;;; 0.7.0: a limit on the whole message (#42).

(defun %octets-of (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun %limit-of (thunk)
  "The limit and maximum of the MIME-LIMIT-ERROR THUNK signals, or its value."
  (handler-case (funcall thunk)
    (mime-limit-error (e) (list (mime-limit-error-limit e) (mime-limit-error-maximum e)))))

(deftest message-octets
  (let* ((text (format nil "Subject: a~%~%~A" (make-string 9000 :initial-element #\x)))
         (octets (%octets-of text))
         (size (length octets)))
    (flet ((from-stream (&rest limits)
             (buffer-protocol:with-input-from-octets (in octets)
               (apply #'parse-mime in limits)))
           (over (max) (list :max-octets max)))
      (testing "a stream"
        (ok (equalp (mime-content (parse-mime octets)) (mime-content (from-stream))))
        (ok (mime-entity-p (from-stream :max-octets size)) "just the limit")
        (ok (equal (over (1- size)) (%limit-of (lambda () (from-stream :max-octets (1- size))))))
        (ok (mime-entity-p (from-stream :max-octets nil)) "no limit"))
      (testing "octets and a string, when the limit is given"
        (dolist (source (list octets text))
          (ok (mime-entity-p (parse-mime source :max-octets size)))
          (ok (equal (over 100) (%limit-of (lambda () (parse-mime source :max-octets 100)))))))
      (testing "a body"
        (ok (equal (over 100)
                   (%limit-of (lambda ()
                                (buffer-protocol:with-input-from-octets (in octets)
                                  (parse-mime-body "text/plain" in :max-octets 100))))))))))

(defclass endless-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((served :initform 0 :accessor served))
  (:documentation "The octet of an x for ever."))

(defmethod trivial-gray-streams:stream-read-byte ((stream endless-stream))
  (incf (served stream))
  120)

(defmethod trivial-gray-streams:stream-read-sequence ((stream endless-stream) seq start end &key)
  (fill seq 120 :start start :end end)
  (incf (served stream) (- end start))
  end)

(deftest a-stream-that-does-not-end
  (let ((stream (make-instance 'endless-stream)))
    (ok (equal (list :max-octets (* 64 1024 1024)) (%limit-of (lambda () (parse-mime stream))))
        "the default for a stream")
    (ok (<= (served stream) (* 65 1024 1024)) "and it stops there")))
