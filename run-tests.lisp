(require :uiop)
(require :asdf)
(load "~/quicklisp/setup.lisp")

(let ((cur-dir-path (uiop:pathname-directory-pathname *load-truename*)))
  (push cur-dir-path asdf:*central-registry*)

  (ql:quickload :pea-soup)

  (load (uiop:subpathname cur-dir-path "test/test-util.lisp"))

  (load (uiop:subpathname cur-dir-path "test/tests/keyed-min-heap-tests.lisp"))
  (load (uiop:subpathname cur-dir-path "test/tests/pathfind-tests.lisp"))
  (load (uiop:subpathname cur-dir-path "test/tests/data-file-parse-tests.lisp"))
  (load (uiop:subpathname cur-dir-path "test/tests/chunk-tests.lisp"))
  )

(in-package #:pea-soup)
(cond
  ((not (boundp '*failed-test-names*))
    (format t "~&Couldn't retrieve *failed-test-names*~%"))
  ((null (symbol-value '*failed-test-names*))
    (format t "~&[32mall passed[0m~%"))
  (t
    (format t "~&[31mSOME FAILED[0m: ~A~%" (symbol-value '*failed-test-names*))))
