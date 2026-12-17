(in-package #:mime-protocol/tests)

;;; 0.5.0: parse limits and linear parsing (#29); :multipart decodes to an
;;; alist in part order, so repeated form fields are kept (#30).

(defun %seconds (thunk)
  "Best of three runs of THUNK, in seconds."
  (loop repeat 3
        minimize (let ((start (get-internal-real-time)))
                   (funcall thunk)
                   (/ (- (get-internal-real-time) start)
                      internal-time-units-per-second))))

(defun %linear-p (make run n)
  "RUN on (MAKE N) and on (MAKE (* 4 N)): the second takes under 8 times
the first (at least 10 ms). A quadratic path takes 16 times."
  (let* ((small (funcall make n))
         (large (funcall make (* 4 n)))
         (a (max (%seconds (lambda () (funcall run small))) 1/100))
         (b (%seconds (lambda () (funcall run large)))))
    (< b (* 8 a))))

(defun %nested (depth &optional (leaf "x"))
  "DEPTH multipart/mixed levels, one inside the other, around LEAF."
  (with-output-to-string (o)
    (dotimes (i depth)
      (format o "Content-Type: multipart/mixed; boundary=b~D~%~%--b~D~%" i i))
    (format o "~%~A~%" leaf)
    (loop for i from (1- depth) downto 0
          do (format o "--b~D--~%" i))))

(defun %bare-delimiters (n)
  "A multipart body of N parts, each delimiter with no line break before it."
  (with-output-to-string (o)
    (write-string "--b" o)
    (dotimes (i n)
      (format o "~%~%x--b "))
    (format o "~%~%x--b--")))

(defun %folded (n)
  (with-output-to-string (o)
    (format o "Subject: a~%")
    (dotimes (i n)
      (format o " x~%"))
    (format o "~%body")))

(defun %fields (n)
  (with-output-to-string (o)
    (dotimes (i n)
      (format o "a:~%"))
    (format o "~%body")))

(defun %continuations (n)
  (with-output-to-string (o)
    (write-string "text/plain" o)
    (dotimes (i n)
      (format o "; a*~D=x" i))))

(defun %encoded-words (n)
  (with-output-to-string (o)
    (dotimes (i n)
      (write-string "=?utf-8?q?ab?= " o))))

(defun %first-leaf (entity)
  (if (mime-parts entity)
      (%first-leaf (first (mime-parts entity)))
      entity))

(defmacro %signals-limit ((limit maximum) form)
  `(let ((c (handler-case (progn ,form nil)
              (mime-limit-error (c) c))))
     (ok (typep c 'mime-parse-error) "a MIME-LIMIT-ERROR, which is a MIME-PARSE-ERROR")
     (ok (and c (eq ,limit (mime-limit-error-limit c))) (format nil "limit ~S" ,limit))
     (ok (and c (eql ,maximum (mime-limit-error-maximum c))) (format nil "maximum ~S" ,maximum))))

(deftest parse-scales-linearly
  (ok (%linear-p #'%bare-delimiters
                 (lambda (body) (parse-mime-body "multipart/mixed; boundary=b" body))
                 1000)
      "delimiters with no line break before them")
  (ok (%linear-p #'%folded #'parse-mime 10000) "one field folded over many lines")
  (ok (%linear-p #'%fields #'parse-mime 10000) "many header fields")
  (ok (%linear-p #'%continuations
                 (lambda (s) (parse-media-type s :max-parameters nil))
                 1000)
      "RFC 2231 continuations")
  (ok (%linear-p #'%encoded-words #'decode-header-text 5000) "adjacent encoded-words")
  (ok (%linear-p (lambda (n) (%nested 32 (make-string n :initial-element #\x)))
                 #'parse-mime
                 100000)
      "nested parts are not copied at each level"))

(deftest parse-results-unchanged
  (let ((e (parse-mime-body "multipart/mixed; boundary=b" (%bare-delimiters 3))))
    (ok (= 4 (length (mime-parts e))))
    (ok (every (lambda (p) (string= "x" (%utf8 (mime-content p))))
               (mime-parts e))))
  (ok (string= "a x x x" (header-value (parse-mime (%folded 3)) "subject")))
  (ok (= 3 (length (mime-headers (parse-mime (%fields 3))))))
  (ok (string= "xxx" (media-type-parameter (parse-media-type (%continuations 3)) "a")))
  (ok (string= "abab " (decode-header-text (%encoded-words 2))))
  (let ((leaf (%first-leaf (parse-mime (%nested 3 "leaf")))))
    (ok (string= "leaf" (%utf8 (mime-content leaf))))))

(deftest parse-limits
  (ok (parse-mime (%nested 64)) "64 levels by default")
  (%signals-limit (:max-depth 64) (parse-mime (%nested 65)))
  (ok (parse-mime (%nested 65) :max-depth 65))
  (%signals-limit (:max-depth 2)
                  (let ((s (%nested 3)))
                    (parse-mime-body "multipart/mixed; boundary=b0"
                                     (subseq s (+ 2 (search (format nil "~%~%") s)))
                                     :max-depth 2)))
  (%signals-limit (:max-parts 10)
                  (parse-mime-body "multipart/mixed; boundary=b" (%bare-delimiters 10) :max-parts 10))
  (ok (parse-mime-body "multipart/mixed; boundary=b" (%bare-delimiters 9) :max-parts 10))
  (%signals-limit (:max-parts 5) (parse-mime (%nested 6) :max-parts 5))
  (%signals-limit (:max-header-octets 100) (parse-mime (%fields 50) :max-header-octets 100))
  (ok (parse-mime (%fields 30) :max-header-octets 100))
  (%signals-limit (:max-parameters 10)
                  (parse-media-type (%continuations 11) :max-parameters 10))
  (ok (parse-media-type (%continuations 10) :max-parameters 10))
  (%signals-limit (:max-parameters 10)
                  (parse-content-disposition
                   "attachment; a=1; b=2; c=3; d=4; e=5; f=6; g=7; h=8; i=9; j=10; k=11"
                   :max-parameters 10))
  (%signals-limit (:max-parameters 10)
                  (parse-mime (format nil "Content-Type: ~A~%~%x" (%continuations 11)) :max-parameters 10))
  (%signals-limit (:max-parameters 1000) (parse-media-type (%continuations 1001))))

(deftest multipart-decode-keeps-repeated-fields
  (let* ((wired (serdes-protocol:encode '(("tag" . "one") ("tag" . "two") ("x" . "3"))
                                        :format :multipart))
         (fields (serdes-protocol:decode wired :format :multipart))
         (again (serdes-protocol:decode (serdes-protocol:encode fields :format :multipart)
                                        :format :multipart)))
    (ok (equal '("tag" "tag" "x") (mapcar #'car fields)) "an alist in part order")
    (ok (equal '("one" "two" "3") (mapcar (lambda (f) (%utf8 (cdr f))) fields)))
    (ok (equal '("tag" "tag" "x") (mapcar #'car again)) "decode, encode, decode keeps them")))

(deftest multipart-decode-unnamed-parts
  (let* ((m (make-multipart-entity (list (make-text-entity "a")
                                         (make-form-data '(("part-0" . "b")))
                                         (make-text-entity "c"))
                                   :boundary "outer"))
         (fields (serdes-protocol:decode (print-mime-octets m) :format :multipart))
         (inner (cdr (second fields))))
    (ok (equal '("part-0" "part-1" "part-2") (mapcar #'car fields))
        "an unnamed part is part-N by its position")
    (ok (equal '("part-0") (mapcar #'car inner)) "a nested multipart is an alist too")
    (ok (string= "b" (%utf8 (cdr (first inner)))))))
