(in-package #:pea-soup)

(defun get-display-char-code-entity (entity-in)
  (let ((cur-health (entity-health entity-in)))
    (cond
      ((= cur-health +ENTITY_MAX_HEALTH+)
        +ENTITY_NO_DMG_CHAR_CODE+)
      ((>= cur-health 67)
        +ENTITY_LIGHT_DMG_CHAR_CODE+)
      ((>= cur-health 33)
        +ENTITY_MEDIUM_DMG_CHAR_CODE+)
      (t
        +ENTITY_HEAVY_DMG_CHAR_CODE+)))
)

(defun get-active-color-pair-entity (game-state-in entity-in)
  (let ((entity-team (aref (game-state-teams game-state-in) (entity-team-id entity-in))))
    (ecase (entity-state entity-in)
      (:neutral
        (team-color-default entity-team))
      (:hurting
        (team-color-hurting entity-team))
      (:healing
        (team-color-healing entity-team))))
)

;; should be called whenever `entity-in` moves on `game-state-in`'s map-pad
(defun visual-move-entity (game-state-in entity-in)
  ;; erase `entity-in` at prev map cells
  (let ((prev-map-x (entity-prev-map-x entity-in))
        (prev-map-y (entity-prev-map-y entity-in))
        ;; so on Alacritty (and other GPU optimized terminals), swapping 2 different characters between lines causes screen tearing
        ;; so we can mitigate that by leaving a "trail" of characters to only change 1 character per line jump
        ;;   perhaps in the future this could be more properly addressed via an off-screen anchor grid or smt
        (entity-in-char-code (get-display-char-code-entity entity-in))
        (map-pad-in (game-state-map-pad game-state-in)))
    (unless (or (< prev-map-x 0) (>= prev-map-x +MAP_WIDTH+)
                (< prev-map-y 0) (>= prev-map-y +MAP_HEIGHT+))
      (if (entity-prev-display-wall-p entity-in)
        (progn
          (charms/ll:wattrset map-pad-in +WALL_COLOR_PAIR+)
          (charms/ll:mvwaddch map-pad-in prev-map-y prev-map-x entity-in-char-code))
        (progn
          (charms/ll:wattrset map-pad-in +FLOOR_COLOR_PAIR+)
          (charms/ll:mvwaddch map-pad-in prev-map-y prev-map-x entity-in-char-code)))
      (mark-pad-dirty game-state-in prev-map-x prev-map-y)))

  (let ((cur-map-x (entity-map-x entity-in))
        (cur-map-y (entity-map-y entity-in)))
    ;; update other wall display information for `entity-in`
    (setf (entity-prev-display-wall-p entity-in)
          (= 1 (sbit (game-state-map-wall-data game-state-in)
                     cur-map-y cur-map-x)))

    ;; draw `entity-in` at new char cell
    (visual-update-entity game-state-in  entity-in))
)

(defun visual-update-entity (game-state-in entity-in)
  (let ((cur-map-x (entity-map-x entity-in))
        (cur-map-y (entity-map-y entity-in))
        (cur-color-pair (get-active-color-pair-entity game-state-in entity-in))
        (map-pad-in (game-state-map-pad game-state-in)))
    (if (zerop (entity-health entity-in))
      ;; dead: clear the spot
      (progn
        (charms/ll:wattrset map-pad-in +FLOOR_COLOR_PAIR+)
        (charms/ll:mvwaddch map-pad-in cur-map-y cur-map-x +FLOOR_DEFAULT_CHAR_CODE+))
      ;; not dead: maybe update the display char
      (progn
        (when cur-color-pair
          (charms/ll:wattrset map-pad-in cur-color-pair))
        (charms/ll:mvwaddch map-pad-in cur-map-y cur-map-x (get-display-char-code-entity entity-in))))
    (mark-pad-dirty game-state-in cur-map-x cur-map-y))
)

(defun mark-pad-dirty (game-state-in pad-x pad-y)
  (let ((dirty-screen-x (- pad-x (game-state-cur-x game-state-in)))
        (dirty-screen-y (- pad-y (game-state-cur-y game-state-in))))
    (charms/ll:pnoutrefresh (game-state-map-pad game-state-in)
                            pad-y pad-x
                            dirty-screen-y dirty-screen-x
                            dirty-screen-y dirty-screen-x)
    (setf (game-state-redraw-p game-state-in)
          t))
)

;; creates a new entity and renders it on `game-state-in`'s map-pad at `map-x-in` `map-y-in` with `team-id-in`
;; returns the created entity instance
;;   modifies `game-state-in` as a side effect
(defun spawn-entity (game-state-in
                     map-x-in map-y-in
                     team-id-in)
  ;; TODO: if this hits the integer limit for `entity-id`, throw an error
  (incf (game-state-cur-entity-id game-state-in))
  (let* ((cur-entity-id (game-state-cur-entity-id game-state-in))
         (ret-entity (make-entity :id cur-entity-id
                                  :map-x map-x-in :map-y map-y-in
                                  :team-id team-id-in)))
    (setf (svref (game-state-entities game-state-in)
                  cur-entity-id)
          ret-entity)
    (chunk-insert (game-state-map-chunks game-state-in) ret-entity
                  map-x-in map-y-in)
    (visual-move-entity game-state-in ret-entity)
    ret-entity)
)

(defun spawn-player (game-state-in
                     map-x-in map-y-in
                     team-id-in)
  (setf (game-state-player-entity game-state-in)
        (spawn-entity game-state-in
                      map-x-in
                      map-y-in
                      team-id-in))
)

;; attempts to move `entity-in` to `new-map-x` `new-map-y`
;; returns non-`nil` if successfully moved `entity-in`
;;         or `nil` if `entity-in` remains at the same place due to cancelled movement
(defun move-entity (game-state-in entity-in
                    new-map-x new-map-y)
  (let ((map-chunks-in (game-state-map-chunks game-state-in)))
    (unless (or (< new-map-x 0) (>= new-map-x +MAP_WIDTH+)
                (< new-map-y 0) (>= new-map-y +MAP_HEIGHT+)
                (= 1 (sbit (game-state-map-wall-data game-state-in)
                           new-map-y new-map-x))
                (/= 0 (chunk-get map-chunks-in new-map-x new-map-y)))
      (chunk-move (game-state-entities game-state-in) map-chunks-in
                  entity-in
                  new-map-x new-map-y)

      (setf (entity-prev-map-x entity-in) (entity-map-x entity-in)
            (entity-prev-map-y entity-in) (entity-map-y entity-in)
            (entity-map-x entity-in) new-map-x
            (entity-map-y entity-in) new-map-y)

      (visual-move-entity game-state-in entity-in)

      t))
)

(defun maybe-remove-dead-entity (game-state-in entity-in)
  (let ((cur-health (entity-health entity-in))
        (entities-in (game-state-entities game-state-in)))
    (when (zerop cur-health)
      (try-play-sound-death)
      (chunk-remove entities-in
                    (game-state-map-chunks game-state-in)
                    entity-in)
      (setf (svref entities-in
                   (entity-id entity-in))
            nil)
      (when (eq entity-in (game-state-player-entity game-state-in))
        (setf (game-state-player-entity game-state-in)
              nil))))
)

(defun update-state-entity (game-state-in entity-in entity-state-in)
  (declare (type entity-state entity-state-in))
  ;; if `entity-in` receives another entity-state update:
  ;;   overwrite the current reset-state timer task (we don't want it to reset it >1 times)
  (start-async-timer (concatenate 'string (princ-to-string (entity-id entity-in))
                                          "-reset-state")
                     :delay-time +ENTITIES_STATE_UPDATE_DURA_TIME+
                     :callback-fn #'(lambda ()
                                    (setf (entity-state entity-in)
                                          :neutral)
                                    (visual-update-entity game-state-in entity-in)))
  (setf (entity-state entity-in)
        entity-state-in)
  (visual-update-entity game-state-in entity-in)
)

;; TODO: maybe add  "shield" that can be activated to reduce dmg in the direction of previous movement 

;; deals `+ENTITY_NORMAL_ATK_DMG+` to whatever entity is in `direction-in` relative to `entity-in`
;; returns the attacked entity, or `nil`
;;   also updates `game-state-in` according to if the attack damaged or killed an entity
(defun attack-entity (game-state-in  entity-in direction-in)
  (declare (type direction direction-in))
  (let ((target-entity-id 0)
        (src-map-x (entity-map-x entity-in))
        (src-map-y (entity-map-y entity-in)))
    (setq target-entity-id (get-entity-id-in-direction (game-state-map-chunks game-state-in) direction-in src-map-x src-map-y))
    (unless (zerop target-entity-id)
      (let ((target-entity (svref (game-state-entities game-state-in)
                                  target-entity-id)))
        (decf (entity-health target-entity)
              +ENTITY_NORMAL_ATK_DMG+)
        (when (< (entity-health target-entity) 0)
          (setf (entity-health target-entity)
                0))
        (try-play-sound +ATTACK_MP3+)
        (update-state-entity game-state-in target-entity :hurting)
        (maybe-remove-dead-entity game-state-in target-entity)
        target-entity)))
)

;; heals `+ENTITY_NORMAL_HEAL_AMT+` to whatever entity is in `direction-in` relative to `entity-in`
;; damages `entity-in` if successfully healed
;; returns the healed entity, or `nil`
;;   also updates `game-state-in` according to if the heal succeeded
(defun heal-entity (game-state-in  entity-in direction-in)
  (declare (type direction direction-in))
  (let ((target-entity-id 0)
        (src-map-x (entity-map-x entity-in))
        (src-map-y (entity-map-y entity-in)))
    (setq target-entity-id (get-entity-id-in-direction (game-state-map-chunks game-state-in) direction-in src-map-x src-map-y))
    (unless (zerop target-entity-id)
      (let* ((target-entity (svref (game-state-entities game-state-in)
                                   target-entity-id))
             (og-target-health (entity-health target-entity)))
        (incf (entity-health target-entity)
              +ENTITY_NORMAL_HEAL_AMT+)
        (when (> (entity-health target-entity) +ENTITY_MAX_HEALTH+)
          (setf (entity-health target-entity)
                +ENTITY_MAX_HEALTH+))
        ;; damage `entity-in` for the amt healed
        (let ((healed-amt (- (entity-health target-entity) og-target-health)))
          (unless (zerop healed-amt)
            (decf (entity-health entity-in)
                  healed-amt)
            (visual-update-entity game-state-in entity-in)
            (maybe-remove-dead-entity game-state-in entity-in)))
        (try-play-sound +HEAL_MP3+)
        (update-state-entity game-state-in target-entity :healing)
        target-entity)))
)

;; --------------------------------------------------------------------------------------------------------------------

(defun regen-all-entities (game-state-in)
  (let ((entities-in (game-state-entities game-state-in)))
    (loop for cur-entity across entities-in
          for cur-entity-id upfrom 0
          when cur-entity do
      (when (< (entity-health cur-entity) +ENTITY_MAX_HEALTH+)
        (incf (entity-health cur-entity)
              +ENTITY_REGEN_AMT_PER_TICK+)
        (when (> (entity-health cur-entity) +ENTITY_MAX_HEALTH+)
          (setf (entity-health cur-entity)
                +ENTITY_MAX_HEALTH+)))
      (visual-update-entity game-state-in cur-entity)))
)


;; attacks an enemy entity from `adjacent-data-in` if one was present
;; returns `nil` if no entity was found for this step
;;      or a direction that was found
;; `adjacent-data-in` is a list of `(cons <entity-id> <direction-from-entity-in)`
(defun attack-adjacent-enemies (game-state-in entity-in adjacent-data-in)
  (let ((entities-in (game-state-entities game-state-in))
        (team-id-in (entity-team-id entity-in)))
    (dolist (cur-data adjacent-data-in)
      ;; attack + break loop on the first non-allied adjacent entity
      (when (/= team-id-in
                (entity-team-id (svref entities-in (car cur-data))))
        (attack-entity game-state-in entity-in
                       (cdr cur-data))
        (return (cdr cur-data)))))
)

;; heals an ally entity from `adjacent-data-in` if one was present and if one has >=`heal-min-diff` less health than `entity-in`'s health
;; returns `nil` if no entity was found for this step
;;      or a direction that was found
;; `adjacent-data-in` is a list of `(cons <entity-id> <direction-from-entity-in)`
(defun heal-adjacent-allies (game-state-in entity-in team-in adjacent-data-in)
  (let ((entities-in (game-state-entities game-state-in))
        (team-id-in (entity-team-id entity-in))
        (entity-in-health (entity-health entity-in)))
    (dolist (cur-data adjacent-data-in)
      ;; attack + break loop on the first damaged allied adjacent entity with >=20 less health than `entity-in`
      (let* ((cur-entity (svref entities-in (car cur-data)))
             (cur-entity-health (entity-health cur-entity)))
        (when (and (= team-id-in
                      (entity-team-id cur-entity))
                   (< cur-entity-health +ENTITY_MAX_HEALTH+)
                   (>= (- entity-in-health cur-entity-health)
                       (team-heal-min-diff team-in)))
          (heal-entity game-state-in entity-in
                       (cdr cur-data))
          (return (cdr cur-data))))))
)

(defun --move-in-direction (game-state-in entity-in direction-in)
  (declare (type direction direction-in))
  (let ((entity-x (entity-map-x entity-in))
        (entity-y (entity-map-y entity-in)))
    (ecase direction-in
      (:up    (move-entity game-state-in entity-in
                           entity-x (1- entity-y)))
      (:down  (move-entity game-state-in entity-in
                           entity-x (1+ entity-y)))
      (:left  (move-entity game-state-in entity-in
                           (1- entity-x) entity-y))
      (:right (move-entity game-state-in entity-in
                           (1+ entity-x) entity-y))))
)

;; returns if anything in `target-poses-arr-in` is navigable
;; `target-poses-arr-in` should be an array of even length of alternating `<x>` and `<y>` positions within a square of `+NEAR_LOOK_RANGE+` to move towards
(defun move-to-near-entities (game-state-in entity-in target-poses-arr-in)
  (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
      (let ((+LOOK_RANGE+ +NEAR_LOOK_RANGE+)
            (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
        (run-bfs-pathfind (game-state-map-wall-data game-state-in)
                          (game-state-map-chunks game-state-in)
                          nil
                          (entity-map-x entity-in)
                          (entity-map-y entity-in)
                          target-poses-arr-in))
    (when (and pathfind-reachable-p pathfind-next-direction)
      (--move-in-direction game-state-in entity-in pathfind-next-direction))
    pathfind-reachable-p)
)

;; returns if anything in `threat-poses-arr-in` is navigable
;; `threat-poses-arr-in` should be an array of even length of alternating `<x>` and `<y>` positions within a square of `+NEAR_LOOK_RANGE+` to move towards
(defun move-away-near-entities (game-state-in entity-in threat-poses-arr-in)
  (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
      (let ((+LOOK_RANGE+ +NEAR_LOOK_RANGE+)
            (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
        (run-bfs-flee (game-state-map-wall-data game-state-in)
                      (game-state-map-chunks game-state-in)
                      nil
                      (entity-map-x entity-in)
                      (entity-map-y entity-in)
                      threat-poses-arr-in))
    (when (and pathfind-reachable-p pathfind-next-direction)
      (--move-in-direction game-state-in entity-in pathfind-next-direction))
    pathfind-reachable-p)
)

;; returns if anything in `target-poses-arr-in` is navigable
;; `target-poses-arr-in` should be an array of even length of alternating `<x>` and `<y>` positions within a square of `+NEAR_LOOK_RANGE+` to move towards
(defun move-to-far-entities (game-state-in entity-in target-poses-arr-in)
  (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
      (let ((+LOOK_RANGE+ +FAR_LOOK_RANGE+)
            (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
        (run-bfs-pathfind (game-state-map-wall-data game-state-in)
                          (game-state-map-chunks game-state-in)
                          nil
                          (entity-map-x entity-in)
                          (entity-map-y entity-in)
                          target-poses-arr-in))
    (when (and pathfind-reachable-p pathfind-next-direction)
      (--move-in-direction game-state-in entity-in pathfind-next-direction))
    pathfind-reachable-p)
)

;; always returns `t`
(defun move-randomly (game-state-in entity-in)
  (case (random 4 (game-state-npc-behavior-random-seed game-state-in))
    (0
      (move-entity game-state-in entity-in
                   (1+ (entity-map-x entity-in)) (entity-map-y entity-in)))
    (1
      (move-entity game-state-in entity-in
                   (1- (entity-map-x entity-in)) (entity-map-y entity-in)))
    (2
      (move-entity game-state-in entity-in
                   (entity-map-x entity-in) (1+ (entity-map-y entity-in))))
    (3
      (move-entity game-state-in entity-in
                   (entity-map-x entity-in) (1- (entity-map-y entity-in)))))
)

;; --------------------------------------------------------------------------------------------------------------------

(defun on-first-game-frame (viewport-width-in viewport-height-in)
  (let ((player-spawn-map-x (car (game-state-player-spawn-center *active-game-state*)))
        (player-spawn-map-y (cdr (game-state-player-spawn-center *active-game-state*)))
        (map-wall-data-in (game-state-map-wall-data *active-game-state*))
        (map-chunks-in (game-state-map-chunks *active-game-state*)))

    (when (game-state-player-spawn-p *active-game-state*)
      (multiple-value-bind (cur-spawn-map-x cur-spawn-map-y)
          (get-next-available-pos (game-state-map-wall-data *active-game-state*) (game-state-map-chunks *active-game-state*)
                                  player-spawn-map-x player-spawn-map-y
                                  +MAP_WIDTH+)
        (when cur-spawn-map-x
          (spawn-player *active-game-state*
                        cur-spawn-map-x
                        cur-spawn-map-y
                        *player-team-id*))))

    ;; spawn NPCs
    (loop for cur-team across (game-state-teams *active-game-state*)
          for i from 0 do
      (let ((cur-spawn-locations (team-spawn-locations cur-team)))
        (if cur-spawn-locations
          ;; specified discrete spawn locations from config
          (loop for j from 0 below (length cur-spawn-locations) by 2 do
            (multiple-value-bind (cur-spawn-map-x cur-spawn-map-y)
                (get-next-available-pos map-wall-data-in map-chunks-in
                                        (aref cur-spawn-locations j)
                                        (aref cur-spawn-locations (1+ j))
                                        +MAP_WIDTH+)
              (when cur-spawn-map-x
                (spawn-entity *active-game-state*
                              cur-spawn-map-x
                              cur-spawn-map-y
                              i))))
          ;; no discrete spawn locations from config: random spawn in a radius at a center
          (let* ((cur-random-spawn-radius (team-random-spawn-radius cur-team))
                 (cur-random-spawn-center (team-random-spawn-center cur-team))
                 (cur-random-spawn-center-x (car cur-random-spawn-center))
                 (cur-random-spawn-center-y (cdr cur-random-spawn-center))
                 (cur-random-spawn-location-seed (team-random-spawn-location-seed cur-team)))
            (dotimes (j (team-random-count cur-team))
              (let ((entity-spawn-map-x (+ cur-random-spawn-center-x (- (random (1+ (* 2 cur-random-spawn-radius)) cur-random-spawn-location-seed)
                                                                        cur-random-spawn-radius)))
                    (entity-spawn-map-y (+ cur-random-spawn-center-y (- (random (1+ (* 2 cur-random-spawn-radius)) cur-random-spawn-location-seed)
                                                                        cur-random-spawn-radius))))
                (multiple-value-bind (cur-spawn-map-x cur-spawn-map-y)
                    (get-next-available-pos map-wall-data-in map-chunks-in
                                            entity-spawn-map-x entity-spawn-map-y
                                            +MAP_WIDTH+)
                  (when cur-spawn-map-x
                    (spawn-entity *active-game-state*
                                  cur-spawn-map-x
                                  cur-spawn-map-y
                                  i)))))))))
    )
)

(defun tick-all-entities ()
  (regen-all-entities *active-game-state*)

  ;; stupid move algo
  (let* ((player-entity (game-state-player-entity *active-game-state*))
         (player-id (and player-entity (entity-id player-entity)))
         (map-chunks-in (game-state-map-chunks *active-game-state*))
         (entities-in (game-state-entities *active-game-state*))
         (npc-behavior-random-seed (game-state-npc-behavior-random-seed *active-game-state*)))
    (loop for cur-entity across entities-in
          for cur-entity-id upfrom 0
          when cur-entity do
      (when (or (null player-id)
                (/= player-id cur-entity-id))
        (let* ((cur-entity-health (entity-health cur-entity))
               (cur-team (aref (game-state-teams *active-game-state*) (entity-team-id cur-entity)))
               (cur-entity-health-good-p (>= cur-entity-health (team-low-health-thres cur-team)))
               (cur-team-aggression-balance (team-aggression-balance cur-team))
               (cur-team-self-preserve-chance (team-self-preserve-chance cur-team))
               (cur-team-wander-override-chance (team-wander-override-chance cur-team))
               ;; should this entity prefer attacking/moving to enemy over healing/moving to ally when both choices are available ?
               (aggro-p (and cur-team-aggression-balance
                             (plusp cur-team-aggression-balance)
                             (< (random 1.0 npc-behavior-random-seed)
                                cur-team-aggression-balance)))
               ;; should this entity prefer healing/moving to ally over attacking/moving to enemy when both choices are available ?
               (defensive-p (and cur-team-aggression-balance
                                 (minusp cur-team-aggression-balance)
                                 (> (- (random 1.0 npc-behavior-random-seed))
                                    cur-team-aggression-balance)))
               (self-preserve-p (or (null cur-team-self-preserve-chance)
                                    (< (random 1.0 npc-behavior-random-seed)
                                       cur-team-self-preserve-chance)))
               (wander-override-p (and cur-team-wander-override-chance
                                       (< (random 1.0 npc-behavior-random-seed)
                                          cur-team-wander-override-chance))))
          (or ;; try acting on adjacent entities first
              ;;   1. if health >= `low-health-thres` AND `defensive-p` is `nil`:
              ;;        - attack any adjacent enemy
              ;;   2. if health >= `low-health-thres` AND `aggro-p` is `nil`:
              ;;        - heal any adjacent damaged ally
              (let ((adjacent-data (get-adjacent-entities map-chunks-in (entity-map-x cur-entity) (entity-map-y cur-entity))))
                (when cur-entity-health-good-p
                  (or (unless defensive-p
                        (attack-adjacent-enemies *active-game-state* cur-entity adjacent-data))
                      (unless aggro-p
                        (heal-adjacent-allies *active-game-state* cur-entity cur-team adjacent-data)))))

              ;; move randomly and ignore other entities if the `wander-override-p` is non-`nil`
              (when wander-override-p
                (move-randomly *active-game-state* cur-entity)
                t)

              ;; try moving towards nearby entities (try next one if any priority target is inaccessible)
              (multiple-value-bind (need-heal-allies can-heal-allies enemies)
                  (get-near-entities entities-in map-chunks-in cur-entity)
                (if cur-entity-health-good-p
                  (or ;;  1. if health >= `low-health-thres`
                      ;;       AND any allies with >=`heal-min-diff` health *less* than `cur-entity` is near
                      ;;       AND `aggro-p` is `nil`:
                      ;;       - Move towards those allies
                      (when (and (plusp (length need-heal-allies))
                                 (not aggro-p))
                        (move-to-near-entities *active-game-state* cur-entity
                                               (pos-entity-id-arr-to-poses-arr need-heal-allies)))
                      ;;  2. if health >= `low-health-thres`
                      ;;       AND any enemies are near
                      ;;       AND `defensive-p` is `nil`:
                      ;;       - Move towards those enemies
                      (when (and (plusp (length enemies))
                                 (not defensive-p))
                        (move-to-near-entities *active-game-state* cur-entity
                                               (pos-entity-id-arr-to-poses-arr enemies))))
                  (or ;;   1. if `health < `low-health-thres`
                      ;;        AND any allies with >=`heal-min-diff` health *more* than `cur-entity` is near:
                      ;;        AND `aggro-p` is `nil`:
                      ;;        - Move towards those allies
                      (when (and (plusp (length can-heal-allies))
                                 (not aggro-p))
                        (move-to-near-entities *active-game-state* cur-entity
                                               (pos-entity-id-arr-to-poses-arr can-heal-allies)))
                      ;;   2. if health < `low-health-thres`
                      ;;        AND there are enemies near
                      ;;        AND `self-preserve-p` is non-`nil`:
                      ;;        - Move *away* from those enemies
                      (when (and (plusp (length enemies))
                                 self-preserve-p)
                        (move-away-near-entities *active-game-state* cur-entity
                                                 (pos-entity-id-arr-to-poses-arr enemies))))))

              ;; try moving towards a general direction
              ;;   1. if a direction has allies
              ;;        AND `aggro-p` is `nil`:
              ;;        - Move towards those allies
              ;;   2. if direction has enemies
              ;;        AND ((`aggro-p` is non-`nil` AND `defensive-p` is `nil`)
              ;;              OR health >= `low-health-thres`):
              ;;        - Move towards those enemies
              (macrolet ((get-targets-in-direction (direction-in)
                           `(multiple-value-bind (need-heal-allies can-heal-allies enemies)
                                (get-direction-entities entities-in map-chunks-in cur-entity ,direction-in)
                              (cond
                                ((and (plusp (+ (length need-heal-allies) (length can-heal-allies)))
                                      (not aggro-p))
                                  (concatenate 'vector need-heal-allies can-heal-allies))
                                ((or (and aggro-p (not defensive-p))
                                     cur-entity-health-good-p)
                                  enemies)
                                (t
                                  #())))))
                (let* ((dir-idx (random 4 npc-behavior-random-seed))
                       (targets-in-direction (loop for i from 0 below 4
                                                   for cur-dir = (svref #(:up :down :left :right)
                                                                        ;; power of 2 modulo hack (whatever `dir-idx` is, start incrementing from there and wrap around to 0 when 4 is reached)
                                                                        (logand (+ i dir-idx) 3))
                                                   for found-targets = (get-targets-in-direction cur-dir)
                                                   when (plusp (length found-targets))
                                                     return found-targets)))
                  (when targets-in-direction
                    (move-to-far-entities *active-game-state* cur-entity
                                          (pos-entity-id-arr-to-poses-arr targets-in-direction)))))

              ;;   3. fallback to moving in a random direction when no entities
              (move-randomly *active-game-state* cur-entity))))))
)

(defun handle-game-input-chars (first-input-char-code-in get-next-char-code-fn
                                viewport-width-in viewport-height-in)
  (let ((max-cam-map-x (1- (- +MAP_WIDTH+ viewport-width-in)))
        (max-cam-map-y (1- (- +MAP_HEIGHT+ viewport-height-in))))
    (case first-input-char-code-in
      ;; ESC: pause menu
      (27
        (when (= -1 (funcall get-next-char-code-fn))
          (pause-game-state)))
      ;; w: move camera/player up
      (119
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (if player-entity
            (move-entity *active-game-state* player-entity
                         (entity-map-x player-entity) (entity-map-y player-entity))
            (setf (game-state-cur-x *active-game-state*) (game-state-cur-x *active-game-state*)
                  (game-state-cur-y *active-game-state*) (clamp (1- (game-state-cur-y *active-game-state*))
                                                                0
                                                                max-cam-map-y))))
        (setf (game-state-redraw-whole-screen-p *active-game-state*)
              t))
      ;; a: move camera/player left
      (97
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (if player-entity
            (move-entity *active-game-state* player-entity
                         (entity-map-x player-entity) (entity-map-y player-entity))
            (setf (game-state-cur-x *active-game-state*) (clamp (1- (game-state-cur-x *active-game-state*))
                                                                0
                                                                max-cam-map-x)
                  (game-state-cur-y *active-game-state*) (game-state-cur-y *active-game-state*))))
        (setf (game-state-redraw-whole-screen-p *active-game-state*)
              t))
      ;; s: move camera/player down
      (115
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (if player-entity
            (move-entity *active-game-state* player-entity
                         (entity-map-x player-entity) (entity-map-y player-entity))
            (setf (game-state-cur-x *active-game-state*) (game-state-cur-x *active-game-state*)
                  (game-state-cur-y *active-game-state*) (clamp (1+ (game-state-cur-y *active-game-state*))
                                                                0
                                                                max-cam-map-y))))
        (setf (game-state-redraw-whole-screen-p *active-game-state*)
              t))
      ;; d: move camera/player right
      (100
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (if player-entity
            (move-entity *active-game-state* player-entity
                         (entity-map-x player-entity) (entity-map-y player-entity))
            (setf (game-state-cur-x *active-game-state*) (clamp (1+ (game-state-cur-x *active-game-state*))
                                                                0
                                                                max-cam-map-x)
                  (game-state-cur-y *active-game-state*) (game-state-cur-y *active-game-state*))))
        (setf (game-state-redraw-whole-screen-p *active-game-state*)
              t))
      ;; i: attack up
      (105
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (attack-entity *active-game-state* player-entity
                           :up))))
      ;; j: attack left
      (106
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (attack-entity *active-game-state* player-entity
                           :left))))
      ;; k: attack down
      (107
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (attack-entity *active-game-state* player-entity
                           :down))))
      ;; l: attack right
      (108
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (attack-entity *active-game-state* player-entity
                           :right))))
      ;; I: heal up
      (73
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (heal-entity *active-game-state* player-entity
                         :up))))
      ;; J: heal left
      (74
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (heal-entity *active-game-state* player-entity
                         :left))))
      ;; K: heal down
      (75
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (heal-entity *active-game-state* player-entity
                         :down))))
      ;; L: heal right
      (76
        (let ((player-entity (game-state-player-entity *active-game-state*)))
          (when player-entity
            (heal-entity *active-game-state* player-entity
                         :right))))))
)
