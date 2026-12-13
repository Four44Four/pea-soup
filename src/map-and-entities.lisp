(in-package #:pea-soup)

;; TODO: probably move these `defvar`s into `game-state` struct somehow

(defvar +MAP_WIDTH+ 512)
(defvar +MAP_HEIGHT+ 512)
(defvar +CHUNK_SHIFT+ 4) ;; 16 (4 bits)
(defvar +CHUNK_INV_SHIFT+ (- +CHUNK_SHIFT+))
(defvar +CHUNK_SIZE+ (ash 1 +CHUNK_SHIFT+))
(defvar +CHUNK_MASK+ (1- +CHUNK_SIZE+))
(defvar +CHUNK_AREA+ (* +CHUNK_SIZE+ +CHUNK_SIZE+))
(defvar +CHUNKS_PER_ROW+ (ceiling +MAP_WIDTH+ +CHUNK_SIZE+))
(defvar +CHUNKS_PER_COL+ (ceiling +MAP_HEIGHT+ +CHUNK_SIZE+))
(defvar +FLOOR_DEFAULT_CHAR_CODE+ (char-code #\Space))
(defvar +WALL_DEFAULT_CHAR_CODE+ (char-code #\Space))
(defvar +ENTITY_MAX_HEALTH+ 100)

(deftype entity-id ()
  '(unsigned-byte 16))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar +ENTITY_ID_MAX+ (compute-unsigned-byte-max 'entity-id)))

(deftype entity-state ()
  `(member :neutral :hurting :healing))

;; 2^8 = 256, each chunk at `+CHUNK_SHIFT+` = 4 has an area of 256
;; will need to change to a different `unsigned-byte` size if `+CHUNK_SHIFT+` increases
(deftype chunk-active-tiles-idx ()
  '(unsigned-byte 8))


(defstruct entity
  (id 0 :type entity-id)
  map-x
  map-y
  team-id
  (chunk-active-tiles-idx 0 :type chunk-active-tiles-idx)
  (state :neutral :type entity-state)
  (health +ENTITY_MAX_HEALTH+) ;; 0 to `+ENTITY_MAX_HEALTH+`
  (prev-map-x -1)
  (prev-map-y -1)
  (prev-display-wall-p nil)
)

(defun entity-to-plist (entity-in)
  (list :id (entity-id entity-in)
        :map-x (entity-map-x entity-in)
        :map-y (entity-map-y entity-in)
        :team-id (entity-team-id entity-in)
        :chunk-active-tiles-idx (entity-chunk-active-tiles-idx entity-in)
        :state (entity-state entity-in)
        :health (entity-health entity-in)
        :prev-map-x (entity-prev-map-x entity-in)
        :prev-map-y (entity-prev-map-y entity-in)
        :prev-display-wall-p (entity-prev-display-wall-p entity-in))
)

(declaim (inline plist-to-entity))
(defun plist-to-entity (plist-entity-in)
  (apply #'make-entity plist-entity-in)
)

(defstruct map-chunk
  (entity-data (make-array '(0 0) :element-type 'entity-id)
               :type (simple-array entity-id (* *)))
  (active-tiles (make-array 0 :element-type 'chunk-active-tiles-idx)
                :type (simple-array chunk-active-tiles-idx (*)))
  (entity-count 0 :type (unsigned-byte 16))
)

(defparameter +PERLIN_GRADIENTS+ #((1.0d0 . 1.0d0) (-1.0d0 . 1.0d0) (1.0d0 . -1.0d0) (-1.0d0 . -1.0d0)
                                   (1.0d0 . 0.0d0) (-1.0d0 . 0.0d0) (0.0d0 .  1.0d0) ( 0.0d0 . -1.0d0)))

;; returns a 512 element array as a perlin permutation table
(defun --make-perlin-permutation-arr (seed-in)
  (let ((p (make-array 256 :element-type '(unsigned-byte 8)))
        (ret-arr (make-array 512 :element-type '(unsigned-byte 8)))
        (rng-state (sb-ext:seed-random-state seed-in)))
    (loop for i from 0 below 256 do
      (setf (aref p i) i))
    ;; do fisher yates shuffle
    (loop for i from 255 downto 1 do
      (let ((j (random (1+ i) rng-state)))
        (rotatef (aref p i)
                 (aref p j))))
    (loop for i from 0 below (length ret-arr) do
      (setf (aref ret-arr i)
            (aref p (logand i 255))))
    ret-arr)
)

(declaim (inline --perlin-fade --perlin-gradient))

(defun --perlin-fade (t-in)
  (declare (type double-float t-in))
  (* t-in t-in t-in
     (+ (* t-in (- (* t-in 6.0d0)
                   15.0d0))
                10.0d0))
)

(defun --perlin-gradient (hash-in x-in y-in)
  (declare (type (unsigned-byte 8) hash-in)
           (type double-float x-in y-in))
  (let ((g (aref +PERLIN_GRADIENTS+ (logand hash-in 7))))
    (+ (* (car g) x-in)
       (* (cdr g) y-in)))
)

(defun --perlin-2d (x-in y-in permutation-arr-in)
  (declare (type double-float x-in y-in)
           (type (simple-array (unsigned-byte 8) (512)) permutation-arr-in))
  (let* ((xi (logand (floor x-in) 255))
         (yi (logand (floor y-in) 255))
         (xf (- x-in (floor x-in)))
         (yf (- y-in (floor y-in)))
         (u (--perlin-fade xf))
         (v (--perlin-fade yf))
         (aa (aref permutation-arr-in (+ (aref permutation-arr-in xi) yi)))
         (ab (aref permutation-arr-in (+ (aref permutation-arr-in xi) (1+ yi))))
         (ba (aref permutation-arr-in (+ (aref permutation-arr-in (1+ xi)) yi)))
         (bb (aref permutation-arr-in (+ (aref permutation-arr-in (1+ xi)) (1+ yi))))
         (x1 (lerp-double (--perlin-gradient aa xf            yf)
                          (--perlin-gradient ba (- xf 1.0d0)  yf)
                          u))
         (x2 (lerp-double (--perlin-gradient ab xf            (- yf 1.0d0))
                          (--perlin-gradient bb (- xf 1.0d0)  (- yf 1.0d0))
                          u)))
    (lerp-double x1 x2 v))
)

(defun --fbm-2d (x-in y-in permutation-arr-in octaves-in)
  (declare (type double-float x-in y-in)
           (type (simple-array (unsigned-byte 8) (512)) permutation-arr-in)
           (type fixnum octaves-in))
  (let ((total 0.0d0)
        (frequency 1.0d0)
        (amplitude 1.0d0)
        (max-val 0.0d0))
    (loop repeat octaves-in do
      (incf total (* (--perlin-2d (* x-in frequency)
                                  (* y-in frequency)
                                  permutation-arr-in)
                     amplitude))
      (incf max-val amplitude)
      (setf amplitude (* amplitude 0.5d0)
            frequency (* frequency 2.0d0)))
    (/ total max-val))
)

;; returns a 2d bit array
;; `type-in` can be `nil` (return an empty map with no walls)
;;       or `"perlin"`, `"tunnels"`, `"maze"`, `"twisted"`
;; `seed-in` is a fixnum that controls what the map wall pattern looks like
;; `scale-in` is a double-float that controls how much to shrink the noise pattern
(defun generate-map-wall-data (width-in height-in type-in seed-in scale-in)
  (let ((ret-arr (make-array (list height-in width-in)
                             :element-type 'bit
                             :initial-element 0)))
   (unless type-in
     (return-from generate-map-wall-data ret-arr))

   (loop with permutation-arr = (--make-perlin-permutation-arr seed-in)
         with perlin-p = (string-equal type-in "perlin")
         with tunnels-p = (string-equal type-in "tunnels")
         with maze-p = (string-equal type-in "maze")
         with twisted-p = (string-equal type-in "twisted")
         for x from 0 below width-in do
      (loop for y from 0 below height-in
            for fx = (* scale-in (float x 1.0d0))
            for fy = (* scale-in (float y 1.0d0)) do
        (when (cond
                (perlin-p
                  (> (--fbm-2d (* fx 0.035d0) (* fy 0.035d0) permutation-arr 3)
                     0.08d0))
                (tunnels-p
                  (< (- 1.0d0 (abs (--fbm-2d (* fx 0.025d0) (* fy 0.025d0) permutation-arr 2)))
                     0.86d0))
                (maze-p
                  (= (/ (floor (* (+ (--perlin-2d (* fx 0.08d0) (* fy 0.08d0) permutation-arr) 1.0d0)
                                  2.0d0))
                        2.0d0)
                     1.0d0))
                (t
                  (error "Unknown map terrain type: ~A" type-in)))
          (setf (sbit ret-arr y x)
                1))))
    ret-arr)
)

(declaim (inline in-map-bounds-p
                 --get-chunk-coord --get-chunk-local-coord --get-chunk-flat-entity-data-idx
                 chunk-get tile-open-p))

(defun in-map-bounds-p (map-x-in map-y-in)
  (declare (type fixnum map-x-in map-y-in)
           (optimize (speed 3) (safety 0)))
  (and (<= 0 map-x-in (1- +MAP_WIDTH+))
       (<= 0 map-y-in (1- +MAP_HEIGHT+)))
)

(defun --get-chunk-coord (global-map-coord-in)
  (ash global-map-coord-in +CHUNK_INV_SHIFT+)
)

(defun --get-chunk-local-coord (global-map-coord-in)
  (logand global-map-coord-in +CHUNK_MASK+)
)

(defun --get-chunk-flat-entity-data-idx (global-map-x global-map-y)
  (logior (ash (logand global-map-y +CHUNK_MASK+)
               +CHUNK_SHIFT+)
          (logand global-map-x +CHUNK_MASK+))
)

(defun create-chunks (chunks-per-col-in chunks-per-row-in chunk-area-in)
  (let ((ret-chunks (make-array (list chunks-per-col-in chunks-per-row-in)
                                :element-type '(or null map-chunk)
                                :initial-element nil)))
    (loop for cur-chunk-y from 0 below chunks-per-col-in do
      (loop for cur-chunk-x from 0 below chunks-per-row-in do
        (setf (aref ret-chunks cur-chunk-y cur-chunk-x)
              (make-map-chunk :entity-data (make-array (list +CHUNK_SIZE+ +CHUNK_SIZE+) :element-type 'entity-id)
                              :active-tiles (make-array chunk-area-in :element-type 'chunk-active-tiles-idx)))))
    ret-chunks)
)

;; returns the `entity-id` at `global-map-x-in` `global-map-y-in`
(defun chunk-get (map-chunks-in global-map-x-in global-map-y-in)
  (aref (map-chunk-entity-data (aref map-chunks-in (--get-chunk-coord global-map-y-in)
                                                   (--get-chunk-coord global-map-x-in)))
        (--get-chunk-local-coord global-map-y-in)
        (--get-chunk-local-coord global-map-x-in))
)

(defun tile-open-p (map-wall-data-in map-chunks-in x-in y-in)
  (and (zerop (sbit map-wall-data-in y-in x-in))
       (zerop (chunk-get map-chunks-in x-in y-in)))
)

;; returns `t`
;; TODO: maybe one day handle if too many entities are inserted into a chunk, but that shouldn't be a problem for now...
(defun chunk-insert (map-chunks-in entity-in global-map-x-in global-map-y-in)
  (unless (plusp (entity-id entity-in))
    (error "Cannot insert an entity with id 0 into a chunk"))
  (let* ((chunk-in (aref map-chunks-in (--get-chunk-coord global-map-y-in)
                                       (--get-chunk-coord global-map-x-in)))
         (chunk-flat-entity-data-idx (--get-chunk-flat-entity-data-idx global-map-x-in global-map-y-in))
         (chunk-target-active-tiles-idx (map-chunk-entity-count chunk-in)))
    ;; set the entity-data slot of this chunk at `chunk-flat-entity-data-idx` to be this entity's id
    (setf (row-major-aref (map-chunk-entity-data chunk-in) chunk-flat-entity-data-idx)
          (entity-id entity-in))
    ;; increment the number of entities in `chunk-in`
    (incf (map-chunk-entity-count chunk-in))
    ;; push the flat entity-data index of this entity's id onto this chunk's `active-tiles`
    (setf (aref (map-chunk-active-tiles chunk-in) chunk-target-active-tiles-idx)
          chunk-flat-entity-data-idx)
    ;; assign this entity's active-tiles-idx to its corresponding chunk `active-tiles` index
    (setf (entity-chunk-active-tiles-idx entity-in)
          chunk-target-active-tiles-idx))

  t
)

;; returns `t`
(defun chunk-remove (entities-in map-chunks-in entity-in)
  (let* ((global-map-x-in (entity-map-x entity-in))
         (global-map-y-in (entity-map-y entity-in))
         (chunk-in (aref map-chunks-in (--get-chunk-coord global-map-y-in)
                                       (--get-chunk-coord global-map-x-in)))
         (chunk-flat-entity-data-idx (--get-chunk-flat-entity-data-idx global-map-x-in global-map-y-in))
         (final-chunk-active-tiles-idx (1- (map-chunk-entity-count chunk-in)))
         (target-chunk-active-tiles-idx (entity-chunk-active-tiles-idx entity-in)))
    ;; clear the entity-id at `chunk-flat-entity-data-idx` in this chunk
    (setf (row-major-aref (map-chunk-entity-data chunk-in) chunk-flat-entity-data-idx)
          0)
    ;; pop-and-swap out this entity's chunk flat entity-data index from this chunk's `active-tiles`
    ;;   only if the target and final chunk `active-tiles` indices are different (otherwise that means the target index was already the last one, no swapping needed)
    (decf (map-chunk-entity-count chunk-in))
    (when (/= final-chunk-active-tiles-idx target-chunk-active-tiles-idx)
      (let ((other-flat-entity-data-idx (aref (map-chunk-active-tiles chunk-in) final-chunk-active-tiles-idx)))
        (setf (aref (map-chunk-active-tiles chunk-in) target-chunk-active-tiles-idx)
              other-flat-entity-data-idx)
        ;; synchronize the `active-tiles` index of the entity that is in `other-flat-entity-data-idx` to the new index
        (setf (entity-chunk-active-tiles-idx (svref entities-in
                                                   (row-major-aref (map-chunk-entity-data chunk-in) other-flat-entity-data-idx)))
              target-chunk-active-tiles-idx))))

  t
)

;; returns `t`
;; we assume that `entity-in`'s (prev)position will be updated externally AFTER
(defun chunk-move (entities-in map-chunks-in
                   entity-in global-dst-map-x-in global-dst-map-y-in)
  (let* ((global-src-map-x-in (entity-map-x entity-in))
         (global-src-map-y-in (entity-map-y entity-in))
         (chunk-src-map-x (--get-chunk-coord global-src-map-x-in))
         (chunk-src-map-y (--get-chunk-coord global-src-map-y-in))
         (chunk-dst-map-x (--get-chunk-coord global-dst-map-x-in))
         (chunk-dst-map-y (--get-chunk-coord global-dst-map-y-in)))
    (if (and (= chunk-src-map-x chunk-dst-map-x)
             (= chunk-src-map-y chunk-dst-map-y))
      ;; same chunk movement:
      ;;   change the chunk's entity data tiles
      ;;   update the chunk's `active-tiles` flat entity data index value at this entity's `active-tiles` index
      (let ((chunk-in (aref map-chunks-in chunk-src-map-y chunk-src-map-x))
            (src-chunk-flat-entity-data-idx (--get-chunk-flat-entity-data-idx global-src-map-x-in global-src-map-y-in))
            (dst-chunk-flat-entity-data-idx (--get-chunk-flat-entity-data-idx global-dst-map-x-in global-dst-map-y-in)))
        (setf (row-major-aref (map-chunk-entity-data chunk-in) src-chunk-flat-entity-data-idx)
              0)
        (setf (row-major-aref (map-chunk-entity-data chunk-in) dst-chunk-flat-entity-data-idx)
              (entity-id entity-in))
        (setf (aref (map-chunk-active-tiles chunk-in) (entity-chunk-active-tiles-idx entity-in))
              dst-chunk-flat-entity-data-idx))
      ;; different chunk movement:
      ;;   remove from old chunk and place in new chunk (update both chunks' internals)
      (progn
        (chunk-remove entities-in map-chunks-in entity-in)
        (chunk-insert map-chunks-in entity-in global-dst-map-x-in global-dst-map-y-in))))
  t
)

(defmacro chunk-do-entities ((cur-entity-sym
                                (entities-in map-chunks-in
                                 chunk-x chunk-y))
                             &rest body-in)
  (let ((unint-map-chunks-in (gensym))
        (unint-chunk-x (gensym))
        (unint-chunk-y (gensym))
        (unint-chunk-in (gensym))
        (unint-i (gensym)))
    `(let* ((,unint-map-chunks-in ,map-chunks-in)
            (,unint-chunk-x ,chunk-x)
            (,unint-chunk-y ,chunk-y)
            (,unint-chunk-in (aref ,unint-map-chunks-in ,unint-chunk-y ,unint-chunk-x)))
       (loop for ,unint-i from 0 below (map-chunk-entity-count ,unint-chunk-in)
             for ,cur-entity-sym = (svref ,entities-in
                                          (row-major-aref (map-chunk-entity-data ,unint-chunk-in)
                                                          (aref (map-chunk-active-tiles ,unint-chunk-in) ,unint-i)))
             do ,@body-in)))
)

(defmacro rect-do-entities ((cur-entity-sym
                              (entities-in map-chunks-in
                               start-global-map-x start-global-map-y
                               end-global-map-x-exc end-global-map-y-exc))
                            &rest body-in)
  (let ((unint-start-global-map-x (gensym))
        (unint-start-global-map-y (gensym))
        (unint-end-global-map-x-exc (gensym))
        (unint-end-global-map-y-exc (gensym))
        (unint-start-chunk-x (gensym))
        (unint-start-chunk-y (gensym))
        (unint-end-chunk-x-inc (gensym))
        (unint-end-chunk-y-inc (gensym))
        (unint-cur-chunk-x (gensym))
        (unint-cur-chunk-y (gensym))
        (unint-cur-chunk (gensym))
        (unint-interior-chunk-x-p (gensym))
        (unint-interior-chunk-y-p (gensym))
        (unint-map-chunks-in (gensym))
        (unint-i (gensym)))
    `(let* ((,unint-start-global-map-x (clamp ,start-global-map-x 0 +MAP_WIDTH+))
            (,unint-start-global-map-y (clamp ,start-global-map-y 0 +MAP_HEIGHT+))
            (,unint-end-global-map-x-exc (clamp ,end-global-map-x-exc 0 +MAP_WIDTH+))
            (,unint-end-global-map-y-exc (clamp ,end-global-map-y-exc 0 +MAP_HEIGHT+))
            (,unint-start-chunk-x (--get-chunk-coord ,unint-start-global-map-x))
            (,unint-start-chunk-y (--get-chunk-coord ,unint-start-global-map-y))
            (,unint-end-chunk-x-inc (--get-chunk-coord (1- ,unint-end-global-map-x-exc)))
            (,unint-end-chunk-y-inc (--get-chunk-coord (1- ,unint-end-global-map-y-exc)))
            (,unint-map-chunks-in ,map-chunks-in))
       (loop for ,unint-cur-chunk-y from ,unint-start-chunk-y to ,unint-end-chunk-y-inc
             for ,unint-interior-chunk-y-p = (and (> ,unint-cur-chunk-y ,unint-start-chunk-y)
                                                  (< ,unint-cur-chunk-y ,unint-end-chunk-y-inc))
             do
         (loop for ,unint-cur-chunk-x from ,unint-start-chunk-x to ,unint-end-chunk-x-inc
               for ,unint-interior-chunk-x-p = (and (> ,unint-cur-chunk-x ,unint-start-chunk-x)
                                                    (< ,unint-cur-chunk-x ,unint-end-chunk-x-inc))
               do
           (let ((,unint-cur-chunk (aref ,unint-map-chunks-in ,unint-cur-chunk-y ,unint-cur-chunk-x)))
             (if (and ,unint-interior-chunk-x-p
                      ,unint-interior-chunk-y-p)
               ;; if this current chunk is completely inside of the rect bounds:
               ;;   iterate over all entities in this chunk
               (loop for ,unint-i from 0 below (map-chunk-entity-count ,unint-cur-chunk)
                     for ,cur-entity-sym = (svref ,entities-in
                                                  (row-major-aref (map-chunk-entity-data ,unint-cur-chunk)
                                                                  (aref (map-chunk-active-tiles ,unint-cur-chunk) ,unint-i)))
                     do ,@body-in)
               ;; else:
               ;;   iterate over all entities in this chunk which are specifically in the rect bounds
               (loop for ,unint-i from 0 below (map-chunk-entity-count ,unint-cur-chunk)
                     for ,cur-entity-sym = (svref ,entities-in
                                                  (row-major-aref (map-chunk-entity-data ,unint-cur-chunk)
                                                                  (aref (map-chunk-active-tiles ,unint-cur-chunk) ,unint-i)))
                     when (and (>= (entity-map-x ,cur-entity-sym) ,unint-start-global-map-x)
                               (>= (entity-map-y ,cur-entity-sym) ,unint-start-global-map-y)
                               (< (entity-map-x ,cur-entity-sym) ,unint-end-global-map-x-exc)
                               (< (entity-map-y ,cur-entity-sym) ,unint-end-global-map-y-exc))
                     do ,@body-in)))))))
)

(defun get-entity-id-in-direction (map-chunks-in direction-in src-map-x src-map-y)
  (declare (type direction direction-in))
  (let ((target-map-x src-map-x)
        (target-map-y src-map-y))
    (ecase direction-in
      (:up (decf target-map-y))
      (:down (incf target-map-y))
      (:left (decf target-map-x))
      (:right (incf target-map-x)))
    (if (in-map-bounds-p target-map-x target-map-y)
      ;; (aref (game-state-map-entity-data game-state-in)
      ;;       target-map-y target-map-x)
      (chunk-get map-chunks-in
                 target-map-x target-map-y)
      0))
)

;; returns valid map-x and map-y
;;         or `nil` if none are found
;; `max-layers-in` must be >= 1
(defun get-next-available-pos (map-wall-data-in map-chunks-in map-x-in map-y-in max-layers-in)
  (unless (in-map-bounds-p map-x-in map-y-in)
    (error "`map-x-in` and `map-y-in` are not within the world bounds"))
  ;; only attempt searching if the original `map-x-in` and `map-y-in` are not valid
  (when (tile-open-p map-wall-data-in map-chunks-in map-x-in map-y-in)
    (return-from get-next-available-pos (values map-x-in map-y-in)))
  ;; square search out 1 layer at a time
  ;;   return first valid position
  (loop for layer-i from 1 to max-layers-in do
    (let ((start-x   (clamp (- map-x-in layer-i) 0 (1- +MAP_WIDTH+)))
          (end-x-inc (clamp (+ map-x-in layer-i) 0 (1- +MAP_WIDTH+)))
          (start-y   (clamp (- map-y-in layer-i) 0 (1- +MAP_HEIGHT+)))
          (end-y-inc (clamp (+ map-y-in layer-i) 0 (1- +MAP_HEIGHT+))))
      ;; top + bottom edges
      (loop for x from start-x to end-x-inc do
        (when (tile-open-p map-wall-data-in map-chunks-in x start-y)
          (return-from get-next-available-pos (values x start-y)))
        (when (tile-open-p map-wall-data-in map-chunks-in x end-y-inc)
          (return-from get-next-available-pos (values x end-y-inc))))
      ;; left + right edges (excluding corners)
      (loop for y from (1+ start-y) below end-y-inc do
        (when (tile-open-p map-wall-data-in map-chunks-in start-x y)
          (return-from get-next-available-pos (values start-x y)))
        (when (tile-open-p map-wall-data-in map-chunks-in end-x-inc y)
          (return-from get-next-available-pos (values end-x-inc y))))))
  (values nil nil)
)

;; returns a list of `(cons <entity-id> <direction-from-entity-*-in>)`
;; in the 4 cardinal directions from `entity-x-in` `entity-y-in`
(defun get-adjacent-entities (map-chunks-in entity-x-in entity-y-in)
  (let (;(map-entity-data (game-state-map-entity-data game-state-in))
        (ret-data '()))
    (when (> entity-y-in 0)
      (let ((up-entity-id (chunk-get map-chunks-in entity-x-in (1- entity-y-in)) ;(aref map-entity-data (1- entity-y-in) entity-x-in)
              ))
        (unless (zerop up-entity-id)
          (push (cons up-entity-id
                      :up)
                ret-data))))
    (when (> entity-x-in 0)
      (let ((left-entity-id (chunk-get map-chunks-in (1- entity-x-in) entity-y-in) ;(aref map-entity-data entity-y-in (1- entity-x-in))
              ))
        (unless (zerop left-entity-id)
          (push (cons left-entity-id
                      :left)
                ret-data))))
    (when (< entity-y-in (1- +MAP_HEIGHT+))
      (let ((down-entity-id (chunk-get map-chunks-in entity-x-in (1+ entity-y-in));(aref map-entity-data (1+ entity-y-in) entity-x-in)
              ))
        (unless (zerop down-entity-id)
          (push (cons down-entity-id
                      :down)
                ret-data))))
    (when (< entity-x-in (1- +MAP_WIDTH+))
      (let ((right-entity-id (chunk-get map-chunks-in (1+ entity-x-in) entity-y-in);(aref map-entity-data entity-y-in (1+ entity-x-in))
              ))
        (unless (zerop right-entity-id)
          (push (cons right-entity-id
                      :right)
                ret-data))))
    ret-data)
)

;; ;; returns a list of `(list <entity-id> <x> <y>)`
;; ;; in a 7x7 square centered on `entity-x-in` `entity-y-in`
;; (defun get-near-entities (map-chunks-in entity-x-in entity-y-in)
;;   (let (;(map-entity-data (game-state-map-entity-data game-state-in))
;;         (start-x (max 0 (- entity-x-in 3)))
;;         (start-y (max 0 (- entity-y-in 3)))
;;         (end-x-exc (min +MAP_WIDTH+ (+ entity-x-in 4)))
;;         (end-y-exc (min +MAP_HEIGHT+ (+ entity-y-in 4)))
;;         (ret-data '()))
;;     (loop for cur-y from start-y below end-y-exc do
;;       (loop for cur-x from start-x below end-x-exc do
;;         (let ((cur-entity-id (chunk-get map-chunks-in cur-x cur-y);(aref map-entity-data cur-y cur-x)
;;                 ))
;;           (unless (or (zerop cur-entity-id)
;;                       (and (= cur-x entity-x-in)
;;                            (= cur-y entity-y-in)))
;;             (push (list cur-entity-id cur-x cur-y)
;;                   ret-data)))))
;;     ret-data)
;; )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; should always be odd and <= `+LOOK_RANGE+`
(defparameter +NEAR_LOOK_RANGE+ 7)
(defparameter +NEAR_LOOK_HALF_FLOOR+ (floor +NEAR_LOOK_RANGE+ 2))
(defparameter +NEAR_LOOK_HALF_CEIL+ (ceiling +NEAR_LOOK_RANGE+ 2))
;; should always be odd and <= `+LOOK_RANGE+`
(defparameter +FAR_LOOK_RANGE+ 21)
(defparameter +FAR_LOOK_HALF_RANGE+ (truncate +FAR_LOOK_RANGE+ 2))
(defparameter +ALLY_HEAL_MIN_DIFF+ 20)

(defstruct pos-entity-id
  (id 0 :type entity-id)
  (x 0 :type fixnum)
  (y 0 :type fixnum))

;; returns `(values <need-heal-allies-pos-entity-id[]> <can-heal-allies-pos-entity-id[]> <enemies-pos-entity-id[]>)`
(defun --get-entities-in-bounds (entities-in map-chunks-in entity-in start-x start-y end-x-exc end-y-exc)
  ;; count how many of each entity there is
  (let ((need-heal-allies-count 0)
        (can-heal-allies-count 0)
        (enemies-count 0)
        (health-in (entity-health entity-in))
        (team-id-in (entity-team-id entity-in))
        (entity-id-in (entity-id entity-in)))
    (rect-do-entities (cur-entity (entities-in map-chunks-in
                                   start-x start-y end-x-exc end-y-exc))
      (unless (= (entity-id cur-entity)
                 entity-id-in)
        (let ((ally-p (= team-id-in (entity-team-id cur-entity))))
          (cond
            ;; allies that need healing
            ((and ally-p
                  (>= (- health-in (entity-health cur-entity))
                      +ALLY_HEAL_MIN_DIFF+))
              (incf need-heal-allies-count))
            ;; allies that can heal
            ((and ally-p
                  (>= (- (entity-health cur-entity) health-in)
                      +ALLY_HEAL_MIN_DIFF+))
              (incf can-heal-allies-count))
            ;; assumed to be an enemy
            (t
              (incf enemies-count))))))
    ;; create + populate the arrays
    (let ((ret-need-heal-allies (make-array need-heal-allies-count :element-type '(or null pos-entity-id) :initial-element nil))
          (ret-can-heal-allies (make-array can-heal-allies-count :element-type '(or null pos-entity-id) :initial-element nil))
          (ret-enemies (make-array enemies-count :element-type '(or null pos-entity-id) :initial-element nil))
          (need-heal-allies-i 0)
          (can-heal-allies-i 0)
          (enemies-i 0))
      (rect-do-entities (cur-entity (entities-in map-chunks-in
                                     start-x start-y end-x-exc end-y-exc))
        (unless (= (entity-id cur-entity)
                   entity-id-in)
          (let ((ally-p (= team-id-in (entity-team-id cur-entity)))
                (cur-pos-entity-id (make-pos-entity-id :id (entity-id cur-entity)
                                                       :x (entity-map-x cur-entity)
                                                       :y (entity-map-y cur-entity))))
            (cond
              ;; allies that need healing
              ((and ally-p
                    (>= (- health-in (entity-health cur-entity))
                        +ALLY_HEAL_MIN_DIFF+))
                (setf (aref ret-need-heal-allies need-heal-allies-i)
                      cur-pos-entity-id)
                (incf need-heal-allies-i))
              ;; allies that can heal
              ((and ally-p
                    (>= (- (entity-health cur-entity) health-in)
                        +ALLY_HEAL_MIN_DIFF+))
                (setf (aref ret-can-heal-allies can-heal-allies-i)
                      cur-pos-entity-id)
                (incf can-heal-allies-i))
              ;; assumed to be an enemy
              (t
                (setf (aref ret-enemies enemies-i)
                      cur-pos-entity-id)
                (incf enemies-i))))))

      (values ret-need-heal-allies
              ret-can-heal-allies
              ret-enemies)))
)

(declaim (inline get-near-entities get-direction-entities))

;; returns `(values <need-heal-allies-pos-entity-id[]> <can-heal-allies-pos-entity-id[]> <enemies-pos-entity-id[]>)`
;; in a `+NEAR_LOOK_RANGE+` square centered on `entity-in`
(defun get-near-entities (entities-in map-chunks-in entity-in)
  (let ((entity-x (entity-map-x entity-in))
        (entity-y (entity-map-y entity-in)))
    (--get-entities-in-bounds entities-in map-chunks-in
                              entity-in
                              (max 0 (- entity-x +NEAR_LOOK_HALF_FLOOR+))
                              (max 0 (- entity-y +NEAR_LOOK_HALF_FLOOR+))
                              (min +MAP_WIDTH+ (+ entity-x +NEAR_LOOK_HALF_CEIL+))
                              (min +MAP_HEIGHT+ (+ entity-y +NEAR_LOOK_HALF_CEIL+))))
)

;; returns `(values <need-heal-allies-pos-entity-id[]> <can-heal-allies-pos-entity-id[]> <enemies-pos-entity-id[]>)`
;; in a `+FAR_LOOK_RANGE+` square in `direction-in` centered on `entity-in`
(defun get-direction-entities (entities-in map-chunks-in entity-in direction-in)
  (declare (type direction direction-in))

  (let* ((entity-x (entity-map-x entity-in))
         (entity-y (entity-map-y entity-in))
         (rect-start-x (ecase direction-in
                         ((:up :down) (- entity-x +FAR_LOOK_HALF_RANGE+))
                         (:left (- entity-x (1- +FAR_LOOK_RANGE+)))
                         (:right entity-x)))
         (rect-start-y (ecase direction-in
                         (:up (- entity-y (1- +FAR_LOOK_RANGE+)))
                         (:down entity-y)
                         ((:left :right) (- entity-y +FAR_LOOK_HALF_RANGE+)))))
    (--get-entities-in-bounds entities-in map-chunks-in
                              entity-in
                              (max 0 rect-start-x)
                              (max 0 rect-start-y)
                              (min +MAP_WIDTH+ (+ rect-start-x +FAR_LOOK_RANGE+))
                              (min +MAP_HEIGHT+ (+ rect-start-y +FAR_LOOK_RANGE+))))
)

;; returns a new array with an even length of coordinates in alternating `<x>` and `<y>` of all entities in `pos-entity-id-arr-in`
(defun pos-entity-id-arr-to-poses-arr (pos-entity-id-arr-in)
  (let* ((ret-arr-length (* 2 (length pos-entity-id-arr-in)))
         (ret-arr (make-array ret-arr-length :element-type 'fixnum)))
    (loop for i from 0 below ret-arr-length by 2
          for j upfrom 0
          do
      (let ((cur-pos-entity-id (aref pos-entity-id-arr-in j)))
        (setf (aref ret-arr i)      (pos-entity-id-x cur-pos-entity-id)
              (aref ret-arr (1+ i)) (pos-entity-id-y cur-pos-entity-id))))
    ret-arr)
)
