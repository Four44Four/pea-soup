(in-package #:pea-soup)

(test-equal "parse-data-file 1" '(:example-one "hello" :example-two "world")
  (parse-data-file "test/configs/test1-config.data.lisp"))

(test-equal "parse-data-file 2" '(:example-one 182 :example-two 19.2d0
                                    :example-three -102 :example-four -29.0002d0)
  (parse-data-file "test/configs/test2-config.data.lisp"))

(test-equal "parse-data-file 3" '(0 79 "hi" "world" 39.01d0)
  (parse-data-file "test/configs/test3-config.data.lisp"))

(test-equal "parse-data-file 4" "what"
  (parse-data-file "test/configs/test4-config.data.lisp"))

(test-equal "parse-data-file 5" '(:example-one (78 "worlds" "collide" -36)
                                    :example-two nil :example-three -0.82d0)
  (parse-data-file "test/configs/test5-config.data.lisp"))

(test-equal "parse-data-file 6" '(:example-one (78 "worlds" "collide" -36)
                                    :example-two nil :example-three -0.82d0)
  (parse-data-file "test/configs/test6-config.data.lisp"))

(test-equal "parse-data-file 7" "Invalid number or thing in general: -0.82d0"
  (handler-case (parse-data-file "test/configs/test7-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 8" '(:example-one (78 "worlds" "collide" -36)
                                    :example-two nil :example-three -0.82d0)
  (parse-data-file "test/configs/test8-config.data.lisp"))

(test-equal "parse-data-file 9" "Trailing garbage found after valid thing"
  (handler-case (parse-data-file "test/configs/test9-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 10" "EOF reached while parsing a list"
  (handler-case (parse-data-file "test/configs/test10-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 11" "Invalid closing `)`"
  (handler-case (parse-data-file "test/configs/test11-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 12" "Trailing garbage found after valid thing"
  (handler-case (parse-data-file "test/configs/test12-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 13" "EOF reached when expecting something there..."
  (handler-case (parse-data-file "test/configs/test13-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 14" "Too large config file at test/configs/test14-config.data.lisp, max byte amount: 76"
  (let ((+MAX_BYTES+ 76))
    (handler-case (parse-data-file "test/configs/test14-config.data.lisp")
      (error (error-in)
        (princ-to-string error-in)))))

(test-equal "parse-data-file 15" "Too many layers: exceeded 3 layers of nesting"
  (let ((+MAX_LAYERS+ 3))
    (handler-case (parse-data-file "test/configs/test15-config.data.lisp")
      (error (error-in)
        (princ-to-string error-in)))))

(test-equal "parse-data-file 16" "Key is too long, limit: 50"
  (let ((+MAX_KEY_LENGTH+ 50))
    (handler-case (parse-data-file "test/configs/test16-config.data.lisp")
      (error (error-in)
        (princ-to-string error-in)))))

(test-equal "parse-data-file 17" "Empty token is not allowed (`:`)"
  (handler-case (parse-data-file "test/configs/test17-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 18" "EOF reached while parsing a string"
  (handler-case (parse-data-file "test/configs/test18-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 19" `(:example-one "hiiiiiiii
"
                                     :example-two "hiii	ummm\\m"
                                     :example-three "\"okay\"")
  (parse-data-file "test/configs/test19-config.data.lisp"))

(test-equal "parse-data-file 20" "EOF reached when expecting a character escape"
  (handler-case (parse-data-file "test/configs/test20-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 21" "Invalid number or thing in general: what"
  (handler-case (parse-data-file "test/configs/test21-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 22" "Invalid number or thing in general: .24"
  (handler-case (parse-data-file "test/configs/test22-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 23" "Invalid number or thing in general: 13."
  (handler-case (parse-data-file "test/configs/test23-config.data.lisp")
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "parse-data-file 24" `(:example-one "hi" :example-two "world" :example-three (78 9.0d0 "things" ,(format nil "huh \\???~C W\"HAT~C" #\Tab #\Newline)))
  (parse-data-file "test/configs/test24-config.data.lisp"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(let ((i 0))
  (incremental-parse-nd-data-file "test/configs/test25-config.data.lisp"
    #'(lambda (thing-in)
      (case i
        (0
          (test-equal "incremental-top-level-parse-data-file 1" '(:example-one "hi" :example-two "worlds")
                                                                thing-in))
        (1
          (test-equal "incremental-top-level-parse-data-file 2" '(:example-three (:sub-example-one 67
                                                                                  :sub-example-two (90 "thing")
                                                                                  :sub-example-three -9.0d0))
                                                                thing-in))
        (2
          (test-equal "incremental-top-level-parse-data-file 3" '("something" "else" "is" "cool")
                                                                thing-in)))
      (incf i)))
  (test-equal "incremental-top-level-parse-data-file 4" 3 i))

(let ((i 0))
  (incremental-parse-nd-data-file "test/configs/test26-config.data.lisp"
    #'(lambda (thing-in)
      (case i
        (0
          (test-equal "incremental-top-level-parse-data-file 5" '(:example-one "hi" :example-two "worlds")
                                                                thing-in))
        (1
          (test-equal "incremental-top-level-parse-data-file 6" '(:example-three (:sub-example-one 67
                                                                                  :sub-example-two (90 "thing")
                                                                                  :sub-example-three -9.0d0))
                                                                thing-in))
        (2
          (test-equal "incremental-top-level-parse-data-file 7" '("something" "else" "is" "cool")
                                                                thing-in)))
      (incf i)))
  (test-equal "incremental-top-level-parse-data-file 8" 3 i))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-equal "serialize-thing-into-stream 1" "-78"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out -78 0)))

(test-equal "serialize-thing-into-stream 2" "-78.9"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out -78.9 0)))

(test-equal "serialize-thing-into-stream 3" "-78.9"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out -78.9d0 0)))

(test-equal "serialize-thing-into-stream 4" "-78.9"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out -78.9f0 0)))

(test-equal "serialize-thing-into-stream 5" ":what"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out :what 0)))

(test-equal "serialize-thing-into-stream 6" ":what"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out :wHAt 0)))

(test-equal "serialize-thing-into-stream 7" "\"huh ??? WHAT\""
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out "huh ??? WHAT" 0)))

(test-equal "serialize-thing-into-stream 8" "\"huh \\\\???\\t W\\\"HAT\\n\"" ;; "huh \\???\t W\"HAT\n"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out (format nil "huh \\???~C W\"HAT~C" #\Tab #\Newline) 0)))

(test-equal "serialize-thing-into-stream 9" "t"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out t 0)))

(test-equal "serialize-thing-into-stream 10" "nil"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out nil 0)))

(test-equal "serialize-thing-into-stream 11" "(78 9.0 67 29 69.23 -19.76)"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out '(78 9.0 67 29 69.23d0 -19.76f0) 0)))

(test-equal "serialize-thing-into-stream 12" "(:what (:is \"ummm ???\") :that 0.07)"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out '(:what (:is "ummm ???") :that 0.07f0) 0)))

(test-equal "serialize-thing-into-stream 13" "(:what (:is \"ummm ???你嗎\") :that 0.07)"
  (with-output-to-string (str-out)
    (serialize-thing-into-stream str-out '(:what (:is "ummm ???你嗎") :that 0.07f0) 0)))

(test-equal "serialize-thing-into-stream 14" "Non-serializable character received"
  (handler-case
      (with-output-to-string (str-out)
        (serialize-thing-into-stream str-out '(:what (:is "ummm ???") :that 0.07f0) 0))
    (error (error-in)
      (princ-to-string error-in))))

(test-equal "serialize-thing-into-stream 15" "Non-serializable thing received: WHAT"
  (handler-case
      (with-output-to-string (str-out)
        (serialize-thing-into-stream str-out '(:what (:is "ummm ???") :that 0.07f0 WHAT) 0))
    (error (error-in)
      (princ-to-string error-in))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun --overwrite-file-with-contents (path-in &optional initial-contents)
  (with-open-file (strm-in path-in :direction :output
                                   :if-exists :supersede
                                   :if-does-not-exist :create)
    (when initial-contents
      (write-string initial-contents strm-in))
    (terpri strm-in))
)

(test-equal "append-or-create-nd-data-file 1" :what
  (progn
    (--overwrite-file-with-contents "test/configs/test27-config.data.lisp")
    (append-or-create-nd-data-file "test/configs/test27-config.data.lisp" :what)
    (parse-data-file "test/configs/test27-config.data.lisp")))

(test-equal "append-or-create-nd-data-file 2" (format nil ":what~C:umm~C" #\Newline #\Newline)
  (progn
    (--overwrite-file-with-contents "test/configs/test28-config.data.lisp"
                                    ":what")
    (append-or-create-nd-data-file "test/configs/test28-config.data.lisp" :umm)
    (uiop:read-file-string "test/configs/test28-config.data.lisp")))

(test-equal "append-or-create-nd-data-file 3" (format nil ":what~C:umm~C(9.0 27 \"whatever\\nman\")~C" #\Newline #\Newline #\Newline)
  (progn
    (--overwrite-file-with-contents "test/configs/test29-config.data.lisp"
                                    (format nil ":what~C:umm" #\Newline))
    (append-or-create-nd-data-file "test/configs/test29-config.data.lisp" `(9.0d0 27 ,(format nil "whatever~Cman" #\Newline)))
    (uiop:read-file-string "test/configs/test29-config.data.lisp")))

(test-equal "append-or-create-nd-data-file 4" (format nil ":what~C:umm~C(9.0 27 \"whatever\\nman\")~C(:wario \"stinks\" :lol \"league of legends\\t\")~C" #\Newline #\Newline #\Newline #\Newline)
  (progn
    (--overwrite-file-with-contents "test/configs/test30-config.data.lisp"
                                    (format nil ":what~C:umm" #\Newline))
    (append-or-create-nd-data-file "test/configs/test30-config.data.lisp" `(9.0d0 27 ,(format nil "whatever~Cman" #\Newline))
                                                                          `(:wario "stinks" :lol ,(format nil "league of legends~C" #\Tab)))
    (uiop:read-file-string "test/configs/test30-config.data.lisp")))

(let ((i 0))
  (incremental-parse-nd-data-file "test/configs/test30-config.data.lisp"
    #'(lambda (thing-in)
      (case i
        (0
          (test-equal "incremental-top-level-parse-data-file 9" :what thing-in))
        (1
          (test-equal "incremental-top-level-parse-data-file 10" :umm thing-in))
        (2
          (test-equal "incremental-top-level-parse-data-file 11" `(9.0d0 27 ,(format nil "whatever~Cman" #\Newline))
                                                                 thing-in))
        (3
          (test-equal "incremental-top-level-parse-data-file 12" `(:wario "stinks" :lol ,(format nil "league of legends~C" #\Tab))
                                                                 thing-in)))
      (incf i)))
  (test-equal "incremental-top-level-parse-data-file 13" 4 i))

;; (let ((i 0))
;;   (incremental-top-level-parse-data-file "test/configs/test27-config.data.lisp"
;;     #'(lambda (key-in value-in)
;;       (case i
;;         (0
;;           (test-eq "incremental-top-level-parse-data-file 19" :example-one key-in)
;;           (test-equal "incremental-top-level-parse-data-file 20" "hello" value-in))
;;         (1
;;           (test-eq "incremental-top-level-parse-data-file 21" :example-two key-in)
;;           (test-equal "incremental-top-level-parse-data-file 22" '(218 -29.3d0 992 "blown") value-in))
;;         (2
;;           (test-eq "incremental-top-level-parse-data-file 23" :example-three key-in)
;;           (test-equal "incremental-top-level-parse-data-file 24" '(:something (:else "wow"))
;;                                                                  value-in))
;;         (3
;;           (test-eq "incremental-top-level-parse-data-file 25" :example-four key-in)
;;           (test-equal "incremental-top-level-parse-data-file 26" nil value-in)))
;;       (incf i))))

;; (let ((i 0))
;;   (test-equal "incremental-top-level-parse-data-file 33" "EOF reached while parsing for a value..."
;;     (handler-case
;;       (incremental-top-level-parse-data-file "test/configs/test28-config.data.lisp"
;;         #'(lambda (key-in value-in)
;;           (case i
;;             (0
;;               (test-eq "incremental-top-level-parse-data-file 27" :example-one key-in)
;;               (test-equal "incremental-top-level-parse-data-file 28" "hello" value-in))
;;             (1
;;               (test-eq "incremental-top-level-parse-data-file 29" :example-two key-in)
;;               (test-equal "incremental-top-level-parse-data-file 30" '(218 -29.3d0 992 "blown") value-in))
;;             (2
;;               (test-eq "incremental-top-level-parse-data-file 31" :example-three key-in)
;;               (test-equal "incremental-top-level-parse-data-file 32" '(:something (:else "wow"))
;;                                                                      value-in)))
;;           (incf i)))
;;       (error (error-in)
;;         (princ-to-string error-in)))))

;; (let ((i 0))
;;   (test-equal "incremental-top-level-parse-data-file 40" "EOF reached before end of list..."
;;     (handler-case
;;       (incremental-top-level-parse-data-file "test/configs/test29-config.data.lisp"
;;         #'(lambda (key-in value-in)
;;           (case i
;;             (0
;;               (test-eq "incremental-top-level-parse-data-file 34" :example-one key-in)
;;               (test-equal "incremental-top-level-parse-data-file 35" "hello" value-in))
;;             (1
;;               (test-eq "incremental-top-level-parse-data-file 36" :example-two key-in)
;;               (test-equal "incremental-top-level-parse-data-file 37" '(218 -29.3d0 992 "blown") value-in))
;;             (2
;;               (test-eq "incremental-top-level-parse-data-file 38" :example-three key-in)
;;               (test-equal "incremental-top-level-parse-data-file 39" '(:something (:else "wow"))
;;                                                                      value-in)))
;;           (incf i)))
;;       (error (error-in)
;;         (princ-to-string error-in)))))

;; (test-equal "incremental-top-level-parse-data-file 41" nil
;;   (incremental-top-level-parse-data-file "test/configs/test30-config.data.lisp"
;;     #'(lambda (key-in value-in))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-equal "create-data-file 1" :what
  (let ((target-file-rel-path "test/configs/test31-config.data.lisp"))
    (when (probe-file target-file-rel-path)
      (delete-file target-file-rel-path))
    (create-data-file target-file-rel-path nil :what)
    (parse-data-file target-file-rel-path)))

(test-equal "create-data-file 2" t
  (let ((target-file-rel-path "test/configs/test31-config.data.lisp"))
    (when (probe-file target-file-rel-path)
      (delete-file target-file-rel-path))
    (create-data-file target-file-rel-path nil :what)))

(test-equal "create-data-file 3" "hello"
  (let ((target-file-rel-path "test/configs/test32-config.data.lisp"))
    (--overwrite-file-with-contents target-file-rel-path "hello")
    (create-data-file target-file-rel-path nil :what)
    (parse-data-file target-file-rel-path)))

(test-equal "create-data-file 4" nil
  (let ((target-file-rel-path "test/configs/test32-config.data.lisp"))
    (--overwrite-file-with-contents target-file-rel-path "hello")
    (create-data-file target-file-rel-path nil :what)))

(test-equal "create-data-file 5" t
  (let ((target-file-rel-path "test/configs/test33-config.data.lisp"))
    (--overwrite-file-with-contents target-file-rel-path "hiii")
    (create-data-file target-file-rel-path t :what)))

(test-equal "create-data-file 6" :what
  (let ((target-file-rel-path "test/configs/test33-config.data.lisp"))
    (--overwrite-file-with-contents target-file-rel-path "hiii")
    (create-data-file target-file-rel-path t :what)
    (parse-data-file target-file-rel-path)))

(test-equal "create-data-file 7" '(:what "is" :going "on")
  (let ((target-file-rel-path "test/configs/test34-config.data.lisp"))
    (--overwrite-file-with-contents target-file-rel-path '(t "hi" 67))
    (create-data-file target-file-rel-path t '(:what "is" :going "on"))
    (parse-data-file target-file-rel-path)))
