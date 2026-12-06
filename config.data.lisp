;; DEFAULT CONFIG
;;  - `:has-player` (optional, defaults to `nil`)
;;     - Boolean on whether there should be a controllable player or not
;;  - `:player-team` (optional, defaults to `0`)
;;     - Integer tndex of `:teams` entry for your entity to be part of
;;  - `:player-spawn-center` (optional, defaults to `(:x 0 :y 0)`)
;;     - Center coordinate as object with keys `:x`, `:y` with >=0 integer values
;;  - `:tick-seconds-delay` (optional, defaults to `1.0`)
;;     - Seconds as float to wait between each game tick (NPC entity movements and actions)
;;  - `:npc-behavior-random-seed` (optional, defaults to `nil`)
;;     - Seed integer for NPC random behavior decision making
;;     - If `nil`:
;;        - A new random seed is generated from the load-time timestamp on every loading
;;  - `:map-terrain-type` (optional, defaults to `nil`)
;;        - String mode that can be "perlin", "tunnels", "maze"
;;        - If `nil`:
;;           - No terrain will be generated
;;  - `:map-terrain-scale` (optional, defaults to `1.0`)
;;        - Float to shrink map terrain (higher -> smaller)
;;  - `:map-terrain-seed` (optional, defaults to `0`)
;;     - Seed integer for map terrain generation
;;  - `:teams`
;;     - List of objects of the following properties
;;        - `:color`
;;           - Color as object with keys `:r`, `:g`, `:b` with 0-255 integer values
;;        - `:spawn-locations` (optional, defaults to `nil`)
;;           - List of location pairs (each location pair is an object with keys `:x`, `:y` with >=0 integer values)
;;           - If there are any duplicate location pairs:
;;              - The duplicates will search for a suitable open area to spawn in instead
;;        - `:random-spawn-location-seed` (optional, defaults to `0`)
;;           - ONLY TAKES EFFECT IF `:spawn-locations` IS `nil`
;;           - Seed integer for random radius spawning locations
;;        - `:random-spawn-center` (optional, defaults to `(:x 0 :y 0)`)
;;           - ONLY TAKES EFFECT IF `:spawn-locations` IS `nil`
;;           - Center coordinate as object with keys `:x`, `:y` with >=0 integer values
;;        - `:random-spawn-radius` (optional, defaults to `10`)
;;           - ONLY TAKES EFFECT IF `:spawn-locations` IS `nil`
;;           - Team spawn radius spread as integer
;;        - `:random-count` (optional, defaults to `5`)
;;           - ONLY TAKES EFFECT IF `:spawn-locations` IS `nil`
;;           - Team NPC entity count as as integer
;;        - `:ai-mode`
;;           - String mode that can be `"model"` or `"built-in"`
;;        - `:built-in-settings` (optional, defaults to `nil`)
;;           - List of built-in configuration settings as object
;;              - `:heal-min-diff` (optional, defaults to `22`)
;;                 - Minimum team health difference between 2 entities as integer for healing to be done
;;              - `:low-health-thres` (optional, defaults to `33`)
;;                 - Health threshold as integer for entity of this team to begin doing low health behaviors
;;              - `:aggression-balance` (optional, defaults to `nil`)
;;                 - Float from -1.0 to 1.0 that is the chance that an entity of this team will blindly commit to attacking or defending for a tick
;;                 - If >0.0:
;;                    - Chance out of 1.0 that an entity of this team to (try to) attack even when allies are present
;;                 - If <0.0:
;;                    - Chance out of -1.0 that an entity of this team to (try to) defend even when enemies are present
;;                 - If `nil`:
;;                    - Will try to move to the first of the following that exist near the entity:
;;                       - If entity has low health:
;;                          1. Allies that are above low health threshold
;;                          2. Away from enemies
;;                       - If entity does not have low health:
;;                          1. Allies that need healing
;;                          2. Any enemies
;;           - `:self-preserve-chance` (optional, defaults to `nil`)
;;              - Float from 0.0 to 1.0 that is the chance that an entity of this team will retreat away from enemies if in low health
;;              - If `nil`:
;;                 - Will always retreat if an enemy is near while this entity is in low health
;;           - `:wander-override-chance` (optional, defaults to `nil`)
;;              - Float from 0.0 to 1.0 that is the chance that an entity of this team will randomly wander instead of moving towards an ally or enemy
;;                 - Does not affect an entity's decision if an ally or enemy is directly adjacent already
;;              - If `nil`:
;;                 - Will never wander instead of moving towards and ally or enemy
(:config-version 7
 :has-player nil
 :player-team 0
 :player-spawn-center (:x 20 :y 30)
 :tick-seconds-delay 0.25
 :npc-behavior-random-seed 1
 :map-terrain-type nil
 :map-terrain-seed 67
 :map-terrain-scale 4.0
 :teams ( ;; 0
          (:color (:r 255 :g 100 :b 100)

           :spawn-locations ((:x 40 :y 20)
                             (:x 40 :y 21)
                             (:x 40 :y 22)
                             (:x 40 :y 23)
                             (:x 40 :y 24)
                             (:x 41 :y 20)
                             (:x 41 :y 21)
                             (:x 41 :y 22)
                             (:x 41 :y 23)
                             (:x 41 :y 24))
           ;; :random-spawn-location-seed 420
           ;; :random-spawn-center (:x 40 :y 20)
           ;; :random-spawn-radius 10
           ;; :random-count 10

           :ai-mode "built-in"

           :built-in-settings (
             ;; :heal-min-diff 5
             :low-health-thres 10
             :aggression-balance 0.5
             :wander-override-chance 0.25))
          ;; 1
          (:color (:r 100 :g 100 :b 255)

           :random-spawn-location-seed 419
           :random-spawn-center (:x 20 :y 20)
           :random-spawn-radius 10
           :random-count 10

           :ai-mode "built-in"

           :built-in-settings (
             ;; :self-preserve-chance 0.5
             :wander-override-chance 0.1))
        ))
