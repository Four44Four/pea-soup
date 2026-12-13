(defsystem "pea-soup"
  :description "Experimental NCurses system-1 model game"
  :depends-on (:cl-charms :sdl2 :sdl2-mixer)
  :serial t
  :components ((:file "package")
               (:module "src"
                :serial t
                :components ((:file "general-util")
                             (:file "bmp-util")
                             (:file "data-file-parser")
                             (:file "map-and-entities")
                             (:file "entity-context-util")
                             (:file "keyed-min-heap")
                             (:file "timer-util")
                             (:file "ui-util")
                             (:file "run-game")
                             (:file "game-state")
                             (:file "ui-screens")
                             (:file "main")))))
