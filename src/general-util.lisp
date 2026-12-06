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
