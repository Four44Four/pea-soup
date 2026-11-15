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

(test-equal "parse-data-file 24" '(:example-one "hi" :example-two "world" :example-three (78 9.0d0 "things"))
  (parse-data-file "test/configs/test24-config.data.lisp"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(let ((i 0))
  (incremental-top-level-parse-data-file "test/configs/test25-config.data.lisp"
    #'(lambda (key-in value-in)
      (case i
        (0
          (test-eq "incremental-top-level-parse-data-file 1" :example-one key-in)
          (test-equal "incremental-top-level-parse-data-file 2" "hi" value-in))
        (1
          (test-eq "incremental-top-level-parse-data-file 3" :example-two key-in)
          (test-equal "incremental-top-level-parse-data-file 4" "worlds" value-in))
        (2
          (test-eq "incremental-top-level-parse-data-file 5" :example-three key-in)
          (test-equal "incremental-top-level-parse-data-file 6" '(:sub-example-one 67 :sub-example-two (90 "thing") :sub-example-three -9.0d0)
                                                                value-in))
        (3
          (test-eq "incremental-top-level-parse-data-file 7" :example-four key-in)
          (test-equal "incremental-top-level-parse-data-file 8" '("something" "else" "is" "cool") value-in)))
      (incf i))))

(let ((i 0))
  (incremental-top-level-parse-data-file "test/configs/test26-config.data.lisp"
    #'(lambda (key-in value-in)
      (case i
        (0
          (test-eq "incremental-top-level-parse-data-file 9" :example-one key-in)
          (test-equal "incremental-top-level-parse-data-file 10" "hi" value-in))
        (1
          (test-eq "incremental-top-level-parse-data-file 11" :example-two key-in)
          (test-equal "incremental-top-level-parse-data-file 12" "worlds" value-in))
        (2
          (test-eq "incremental-top-level-parse-data-file 13" :example-three key-in)
          (test-equal "incremental-top-level-parse-data-file 14" '(:sub-example-one 67 :sub-example-two (90 "thing") :sub-example-three -9.0d0)
                                                                 value-in))
        (3
          (test-eq "incremental-top-level-parse-data-file 15" :example-four key-in)
          (test-equal "incremental-top-level-parse-data-file 16" '("something" "else" "is" "cool") value-in))
        (4
          (test-eq "incremental-top-level-parse-data-file 17" :example-five key-in)
          (test-equal "incremental-top-level-parse-data-file 18" -9099 value-in)))
      (incf i))))

(let ((i 0))
  (incremental-top-level-parse-data-file "test/configs/test27-config.data.lisp"
    #'(lambda (key-in value-in)
      (case i
        (0
          (test-eq "incremental-top-level-parse-data-file 19" :example-one key-in)
          (test-equal "incremental-top-level-parse-data-file 20" "hello" value-in))
        (1
          (test-eq "incremental-top-level-parse-data-file 21" :example-two key-in)
          (test-equal "incremental-top-level-parse-data-file 22" '(218 -29.3d0 992 "blown") value-in))
        (2
          (test-eq "incremental-top-level-parse-data-file 23" :example-three key-in)
          (test-equal "incremental-top-level-parse-data-file 24" '(:something (:else "wow"))
                                                                 value-in))
        (3
          (test-eq "incremental-top-level-parse-data-file 25" :example-four key-in)
          (test-equal "incremental-top-level-parse-data-file 26" nil value-in)))
      (incf i))))

(let ((i 0))
  (test-equal "incremental-top-level-parse-data-file 33" "EOF reached while parsing for a value..."
    (handler-case
      (incremental-top-level-parse-data-file "test/configs/test28-config.data.lisp"
        #'(lambda (key-in value-in)
          (case i
            (0
              (test-eq "incremental-top-level-parse-data-file 27" :example-one key-in)
              (test-equal "incremental-top-level-parse-data-file 28" "hello" value-in))
            (1
              (test-eq "incremental-top-level-parse-data-file 29" :example-two key-in)
              (test-equal "incremental-top-level-parse-data-file 30" '(218 -29.3d0 992 "blown") value-in))
            (2
              (test-eq "incremental-top-level-parse-data-file 31" :example-three key-in)
              (test-equal "incremental-top-level-parse-data-file 32" '(:something (:else "wow"))
                                                                     value-in)))
          (incf i)))
      (error (error-in)
        (princ-to-string error-in)))))

(let ((i 0))
  (test-equal "incremental-top-level-parse-data-file 40" "EOF reached before end of list..."
    (handler-case
      (incremental-top-level-parse-data-file "test/configs/test29-config.data.lisp"
        #'(lambda (key-in value-in)
          (case i
            (0
              (test-eq "incremental-top-level-parse-data-file 34" :example-one key-in)
              (test-equal "incremental-top-level-parse-data-file 35" "hello" value-in))
            (1
              (test-eq "incremental-top-level-parse-data-file 36" :example-two key-in)
              (test-equal "incremental-top-level-parse-data-file 37" '(218 -29.3d0 992 "blown") value-in))
            (2
              (test-eq "incremental-top-level-parse-data-file 38" :example-three key-in)
              (test-equal "incremental-top-level-parse-data-file 39" '(:something (:else "wow"))
                                                                     value-in)))
          (incf i)))
      (error (error-in)
        (princ-to-string error-in)))))

(test-equal "incremental-top-level-parse-data-file 41" nil
  (incremental-top-level-parse-data-file "test/configs/test30-config.data.lisp"
    #'(lambda (key-in value-in))))

