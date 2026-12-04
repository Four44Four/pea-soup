;; DEFAULT CONFIG
(:self-team 1 ;; defaults to 0
 :teams ( ;; 0
          (:color (:r 255 :g 100 :b 100)
           :spawn-center (:x 40 :y 20)
           :spawn-radius 10
           :count 10)
          ;; 1
          (:color (:r 100 :g 100 :b 255)
           :spawn-center (:x 20 :y 20)
           :spawn-radius 10
           :count 10)
        ))
;; TODO: make config options on team built-in ai settings (have mode which can be `"model"` or `"built-in"`)
;; TODO: make death sound
