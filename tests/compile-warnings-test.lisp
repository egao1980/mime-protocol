(in-package #:mime-protocol/tests)

;;; #33: 0.5.0 shipped a stray PROGN (an undefined variable, a full compile
;;; WARNING in every dependent). Compile each source file of the system again
;;; and fail on any WARNING; style warnings are allowed.

(defun %source-warnings (system)
  "Compile every source file of SYSTEM into a temporary fasl. → list of
(file . warning text) for each full WARNING."
  (let ((found '()))
    (dolist (c (asdf:component-children (asdf:find-system system)) (nreverse found))
      (when (typep c 'asdf:cl-source-file)
        (uiop:with-temporary-file (:pathname out :type (pathname-type (compile-file-pathname "x.lisp")))
          (handler-bind ((warning
                           (lambda (w)
                             (unless (typep w 'style-warning)
                               (push (cons (asdf:component-name c) (princ-to-string w)) found))
                             (muffle-warning w))))
            (let ((*compile-verbose* nil)
                  (*compile-print* nil))
              (compile-file (asdf:component-pathname c) :output-file out))))))))

(deftest source-compiles-without-warnings
  (ok (null (%source-warnings "mime-protocol"))
      "no compile WARNING in mime-protocol's own source"))
