(in-package #:pea-soup)

(deftype direction ()
  `(member :up :down :left :right))

(declaim (inline clamp))
(defun clamp (v-in min-in max-in)
  (max min-in (min v-in max-in))
)
