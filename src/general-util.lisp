(in-package #:pea-soup)

(deftype direction ()
  `(member :up :down :left :right))

(declaim (inline clamp lerp-double))

(defun clamp (v-in min-in max-in)
  (max min-in (min v-in max-in))
)

(defun lerp-double (start-in end-in t-in)
  (declare (type double-float start-in end-in t-in))
  (+ start-in (* t-in (- end-in start-in)))
)

;; returns the largest value that can be stored in `type-spec-in`
;; `type-spec-in` is a type specifier of an unsigned-byte, including `deftype`s of unsigned-byte
(defun compute-unsigned-byte-max (type-spec-in)
  (assert (and (typep 0 type-spec-in)
               (not (typep -1 type-spec-in))))
  (loop for bits from 1
        for candidate = (1- (ash 1 bits))
        while (typep candidate type-spec-in)
        finally (return (1- (ash 1 (1- bits)))))
)
