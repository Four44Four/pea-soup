(in-package #:pea-soup)

(defparameter +LOOK_RANGE+ 21) ;; should be an odd number (can be locally shadowed to be smaller)
(defparameter +LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2))
(defparameter +LOOK_AREA+ (* +LOOK_RANGE+ +LOOK_RANGE+))

;; <pathfind-id (29 bits) | side bit (1 bit) | forward-direction (2 bits)>
;;   pathfind-id -> `*cur-pathfind-id*` for this visited-state-arr index
;;   side bit -> which side is this visited-state-arr index (0 -> forward, 1 -> backward)
;;   forward-direction -> which direction for the forward node here (0 -> up, 1 -> down, 2 -> west, 3 -> east)
(defparameter *pathfind-visited-state-arr* (make-array +LOOK_AREA+  :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cur-pathfind-id* 0)
(defparameter +PATHFIND_PAYLOAD_BITS+ 10)
(defparameter +PATHFIND_ID_MASK+ (logand #xFFFFFFFF (lognot (1- (ash 1 +PATHFIND_PAYLOAD_BITS+)))))
(defparameter +PATHFIND_ID_MAX_VAL+ (ash #xFFFFFFFF (- +PATHFIND_PAYLOAD_BITS+)))
(defparameter +PATHFIND_DIR_MASK+ #x00000003) ;; bits 0..1: initial direction (0-3)
(defparameter +PATHFIND_SIDE_BIT+ #x00000004) ;; bit 2: 0 = forward wave, 1 = backward wave
(defparameter +FLEE_DIST_MASK+ (1- (ash 1 +PATHFIND_PAYLOAD_BITS+)))
;; below is the layout for a pathfind *towards* only BFS buffer (no fleeing)
;; (defparameter +PATHFIND_ID_MAX_VAL+ #x1FFFFFFF)
;; (defparameter +PATHFIND_ID_MASK+ #xFFFFFFF8)

(defparameter *pathfind-forward-queue* (make-array +LOOK_AREA+ :element-type 'fixnum))
(defparameter *pathfind-backward-queue* (make-array +LOOK_AREA+ :element-type 'fixnum))

;; can return a `direction` or `nil` if outside of `+LOOK_RANGE+`
;; prioritizes `:right` and `:left`
(defun get-target-direction (src-x src-y target-x target-y)
  (let* ((x-delta (- target-x src-x))
         (y-delta (- target-y src-y))
         (x-abs-delta (abs x-delta))
         (y-abs-delta (abs y-delta))
         (max-forward (1- +LOOK_RANGE+))
         (min-sideways (- +LOOK_HALF_RANGE+))
         (max-sideways (- max-forward +LOOK_HALF_RANGE+)))
    (if (> x-abs-delta y-abs-delta)
      ;; horizontal (check if `y-delta` is inclusively between `min-sideways` and `max-sideways`)
      (when (and (<= x-abs-delta max-forward)
                 (<= min-sideways y-delta max-sideways))
        (if (plusp x-delta)
          :right
          :left))
      ;; vertical (check if `x-delta` is inclusively between `min-sideways` and `max-sideways`)
      (when (and (<= y-abs-delta max-forward)
                 (<= min-sideways x-delta max-sideways))
        (if (plusp y-delta)
          :down
          :up))))
)

;; returns `(values <boolean-if-any-target-is-reachable>
;;                  <:up-:down-:left-:right-nil>)`
(defun run-pathfind (map-wall-data
                     map-chunks
                     direction-in
                     src-x src-y
                     target-poses-arr)
  (declare (type direction direction-in))
  ;; attempt simple pathfinds
  (multiple-value-bind (closest-x closest-y)
      (get-closest-target src-x src-y target-poses-arr)
    (multiple-value-bind (simple-1-reachable-p simple-1-next-direction)
        (run-simple-pathfind map-wall-data map-chunks src-x src-y closest-x closest-y
                             :vertical)
      (declare (type (or null direction) simple-1-next-direction))
      ;; short circuit if first simple pathfind succeeds
      (when simple-1-reachable-p
        (return-from run-pathfind
                     (values t simple-1-next-direction))))
    ;; only attempt second simple pathfind if both x/y-deltas are non-zero (if either is zero, then the first simple pathfind has already explored the only path)
    (when (and (/= 0 (- closest-x src-x))
               (/= 0 (- closest-y src-y)))
      (multiple-value-bind (simple-2-reachable-p simple-2-next-direction)
          (run-simple-pathfind map-wall-data map-chunks src-x src-y closest-x closest-y)
        (declare (type (or null direction) simple-2-next-direction))
        ;; short circuit if second simple pathfind succeeds
        (when simple-2-reachable-p
          (return-from run-pathfind
                       (values t simple-2-next-direction))))))
  ;; attempt bfs pathfind
  (run-bfs-pathfind map-wall-data map-chunks direction-in src-x src-y target-poses-arr)
)

;; gets the closest target in **manhattan** distance
;; `target-poses-arr` is an array of target coordinates `#(<x1> <y1> <x2> <y2> <...>)`
;;   must be even number of elements
;; returns `(values <closest-x-from-pair> <closest-y-from-pair>)` to `src-x` and `src-y`
(defun get-closest-target (src-x src-y target-poses-arr)
  (let ((target-poses-length (length target-poses-arr)))
    (when (or (zerop target-poses-length)
              (oddp target-poses-length))
      (error "`target-poses-arr` must have an even number of element"))
    (let ((closest-x (aref target-poses-arr 0))
          (closest-y (aref target-poses-arr 1))
          (min-dist most-positive-fixnum))
      (loop for i from 0 below (1- target-poses-length) by 2
            for cur-x = (aref target-poses-arr i)
            for cur-y = (aref target-poses-arr (1+ i))
            do
        (let ((cur-dist (+ (abs (- src-x cur-x))
                           (abs (- src-y cur-y)))))
          (when (< cur-dist min-dist)
            (setq min-dist cur-dist
                  closest-x cur-x
                  closest-y cur-y)
            (when (<= cur-dist 1)
              (loop-finish)))))
      (values closest-x closest-y)))
)

;; runs L shaped manhattan pathfinding which aborts upon hitting any obstacle
;;   (NOT RESTRICTED BY `+LOOK_RANGE+`)
;; `vertical-first-p` is a boolean flag determining if the vertical path should be taken first, or the horizontal path
;; returns `(values <boolean-if-target-is-reachable>
;;                  <:up-:down-:left-:right-nil>)`
(defun run-simple-pathfind (map-wall-data
                            map-chunks
                            src-x src-y
                            target-x target-y
                            &optional vertical-first-p)
  (let* ((x-delta (- target-x src-x))
         (y-delta (- target-y src-y))
         (x-offset (signum x-delta))
         (y-offset (signum y-delta))
         (cur-x src-x)
         (cur-y src-y))
    (macrolet ((go-horizontal ()
                 `(loop while (/= cur-x target-x) do
                   (progn
                     (incf cur-x x-offset)
                     (unless (and (zerop (sbit map-wall-data cur-y cur-x))
                                  (zerop (chunk-get map-chunks cur-x cur-y)))
                       (return-from run-simple-pathfind
                                    (values nil nil))))))
               (go-vertical ()
                 `(loop while (/= cur-y target-y) do
                   (progn
                     (incf cur-y y-offset)
                     (unless (and (zerop (sbit map-wall-data cur-y cur-x))
                                  (zerop (chunk-get map-chunks cur-x cur-y)))
                       (return-from run-simple-pathfind
                                    (values nil nil)))))))
      (if vertical-first-p
        (progn
          (go-vertical)
          (go-horizontal))
        (progn
          (go-horizontal)
          (go-vertical))))

    (values t (cond
                ((zerop x-delta)
                  (if (plusp y-delta)
                    :down
                    :up))
                ((zerop y-delta)
                  (if (plusp x-delta)
                    :right
                    :left))
                (vertical-first-p
                  (if (plusp y-delta)
                    :down
                    :up))
                (t
                  (if (plusp x-delta)
                    :right
                    :left)))))
)

;; runs bidirectional BFS pathfinding for a single direction of square `+LOOK_RANGE+`
;; `map-wall-data` is a rectangular 2d array of bits (0 => floor, 1 => wall)
;; `map-chunks` is a rectangular 2d array of `map-chunk`s
;; `target-poses-arr` is an array of target coordinates `#(<x1> <y1> <x2> <y2> <...>)`
;;   must be even number of elements
;; returns `(values <boolean-if-any-target-is-reachable>
;;                  <:up-:down-:left-:right-nil>)`
(defun run-bfs-pathfind (map-wall-data
                         map-chunks
                         direction-in
                         src-x src-y
                         target-poses-arr)
  (declare (type (or null direction) direction-in))

  ;; check if invalid `target-poses-arr` format
  (when (or (zerop (length target-poses-arr))
            (oddp (length target-poses-arr)))
    (error "`target-poses-arr` must have an even number of elements"))


  (let* ((rect-start-x (ecase direction-in
                         ((:up :down nil) (- src-x +LOOK_HALF_RANGE+))
                         (:left (- src-x (1- +LOOK_RANGE+)))
                         (:right src-x)))
         (rect-start-y (ecase direction-in
                         (:up (- src-y (1- +LOOK_RANGE+)))
                         (:down src-y)
                         ((:left :right nil) (- src-y +LOOK_HALF_RANGE+))))
         (map-height (array-dimension map-wall-data 0))
         (map-width (array-dimension map-wall-data 1))
         (local-src-x (max 0 (- src-x rect-start-x)))
         (local-src-y (max 0 (- src-y rect-start-y)))
         (min-local-x (max 0 (- rect-start-x)))
         (max-local-x (min +LOOK_RANGE+ (- map-width rect-start-x)))
         (min-local-y (max 0 (- rect-start-y)))
         (max-local-y (min +LOOK_RANGE+ (- map-height rect-start-y))))
    ;; short-circuit if entire search rect is outside of `map-wall-data` bounds
    ;;   (no searchable area)
    (when (or (>= min-local-x max-local-x)
              (>= min-local-y max-local-y)
              (< local-src-x min-local-x)
              (>= local-src-x max-local-x)
              (< local-src-y min-local-y)
              (>= local-src-y max-local-y))
      (return-from run-bfs-pathfind
                   (values nil nil)))

    (incf *cur-pathfind-id*)

    ;; wrap around when all 22 bits for pathfind-id are set
    (when (>= *cur-pathfind-id* +PATHFIND_ID_MAX_VAL+)
      (fill *pathfind-visited-state-arr* 0)
      (setq *cur-pathfind-id* 1))

    (let* ((pathfind-prefix (ash *cur-pathfind-id* +PATHFIND_PAYLOAD_BITS+))
           (f-tag pathfind-prefix)
           (b-tag (logior pathfind-prefix +PATHFIND_SIDE_BIT+))
           (f-head 0)
           (b-head 0)
           (f-tail 0)
           (b-tail 0)
           (src-visited-state-index (+ (* local-src-y +LOOK_RANGE+) local-src-x)))
      ;; seed forward (from src-*)
      (setf (aref *pathfind-visited-state-arr* src-visited-state-index) f-tag
            (aref *pathfind-forward-queue* f-tail) src-visited-state-index)
      (incf f-tail)

      ;; seed backward (from targets-*)
      (loop for i from 0 below (1- (length target-poses-arr)) by 2
            for cur-target-x = (- (aref target-poses-arr i) rect-start-x)
            for cur-target-y = (- (aref target-poses-arr (1+ i)) rect-start-y)
            do
        (when (and (<= min-local-x cur-target-x)
                   (< cur-target-x max-local-x)
                   (<= min-local-y cur-target-y)
                   (< cur-target-y max-local-y)
                   (let ((cur-target-global-x (+ rect-start-x cur-target-x))
                         (cur-target-global-y (+ rect-start-y cur-target-y)))
                     (zerop (sbit map-wall-data cur-target-global-y cur-target-global-x))))
          (let ((cur-target-visited-state-index (+ (* cur-target-y +LOOK_RANGE+) cur-target-x)))
            (when (= cur-target-visited-state-index src-visited-state-index)
              (return-from run-bfs-pathfind
                           (values t nil)))
            (setf (aref *pathfind-visited-state-arr* cur-target-visited-state-index) b-tag
                  (aref *pathfind-backward-queue* b-tail) cur-target-visited-state-index)
            (incf b-tail))))

      (macrolet ((expand-step (queue-in head-in tail-in forward-p)
                  `(let* ((cur-visited-state-index (aref ,queue-in ,head-in))
                          ,@(when forward-p
                              `((cur-visited-state (aref *pathfind-visited-state-arr* cur-visited-state-index))
                                (src-p (= cur-visited-state-index src-visited-state-index))
                                (inherited-direction (logand cur-visited-state +PATHFIND_DIR_MASK+))))
                          (cur-x (mod cur-visited-state-index +LOOK_RANGE+))
                          (cur-y (truncate cur-visited-state-index +LOOK_RANGE+)))
                     (incf ,head-in)
                     (loop for cur-direction from 0 to 3
                           for neighbor-x = (+ cur-x (ecase cur-direction
                                                       (0 0)
                                                       (1 0)
                                                       (2 -1)
                                                       (3 1)))
                           for neighbor-y = (+ cur-y (ecase cur-direction
                                                       (0 -1)
                                                       (1 1)
                                                       (2 0)
                                                       (3 0)))
                           when (and (<= min-local-x neighbor-x)
                                     (< neighbor-x max-local-x)
                                     (<= min-local-y neighbor-y)
                                     (< neighbor-y max-local-y)
                                     (let ((neighbor-global-x (+ rect-start-x neighbor-x))
                                           (neighbor-global-y (+ rect-start-y neighbor-y)))
                                       (and (zerop (sbit map-wall-data neighbor-global-y neighbor-global-x))
                                            (zerop (chunk-get map-chunks neighbor-global-x neighbor-global-y)))))
                           do
                       (let* ((next-visited-state-index (+ (* neighbor-y +LOOK_RANGE+) neighbor-x))
                              (next-visited-state (aref *pathfind-visited-state-arr* next-visited-state-index)))
                         (cond
                           ;; if the pathfind-id bits don't match `pathfind-prefix`: handle non-visited
                           ((/= (logand next-visited-state +PATHFIND_ID_MASK+)
                                pathfind-prefix)
                             (setf (aref *pathfind-visited-state-arr* next-visited-state-index)
                                     ,(if forward-p
                                        `(logior f-tag (if src-p cur-direction inherited-direction))
                                        `b-tag)
                                   (aref ,queue-in ,tail-in)
                                     next-visited-state-index)
                             (incf ,tail-in))
                           ;; 
                           ((/= (logand next-visited-state +PATHFIND_SIDE_BIT+)
                                ,(if forward-p 0 '+PATHFIND_SIDE_BIT+))
                             (let ((first-direction ,(if forward-p
                                                       `(if src-p cur-direction inherited-direction)
                                                       `(if (= next-visited-state-index src-visited-state-index)
                                                          (ecase cur-direction
                                                            (0 1)
                                                            (1 0)
                                                            (2 3)
                                                            (3 2))
                                                          (logand next-visited-state +PATHFIND_DIR_MASK+)))))
                               (return-from run-bfs-pathfind
                                            (values t
                                                    (ecase first-direction
                                                      (0 :up)
                                                      (1 :down)
                                                      (2 :left)
                                                      (3 :right))))))))))))
        (loop while (and (< f-head f-tail)
                         (< b-head b-tail))
          do (if (<= (- f-tail f-head)
                     (- b-tail b-head))
               (expand-step *pathfind-forward-queue* f-head f-tail t)
               (expand-step *pathfind-backward-queue* b-head b-tail nil)))))

    (values nil nil))
)

;; runs BFS pathfinding for a single direction of square `+LOOK_RANGE+` to any direction that DECREASES distance to all `threat-poses-arr`
;; `map-wall-data` is a rectangular 2d array of bits (0 => floor, 1 => wall)
;; `map-chunks` is a rectangular 2d array of `map-chunk`s
;; `threat-poses-arr` is an array of target coordinates `#(<x1> <y1> <x2> <y2> <...>)`
;;   must be even number of elements
;; returns `<:up-:down-:left-:right-nil>`
;;   will return `nil` if either moving anywhere may increase distance to any `threat-poses-arr` OR if all `threat-poses-arr` are incessible/outside of the search area
(defun run-bfs-flee (map-wall-data
                     map-chunks
                     direction-in
                     src-x src-y
                     threat-poses-arr)
  (declare (type (or null direction) direction-in))

  ;; check if invalid `threat-poses-arr` format
  (when (or (zerop (length threat-poses-arr))
            (oddp (length threat-poses-arr)))
    (error "`threat-poses-arr` must have an even number of elements"))
  
  (let* ((rect-start-x (ecase direction-in
                         ((:up :down nil) (- src-x +LOOK_HALF_RANGE+))
                         (:left (- src-x (1- +LOOK_RANGE+)))
                         (:right src-x)))
         (rect-start-y (ecase direction-in
                         (:up (- src-y (1- +LOOK_RANGE+)))
                         (:down src-y)
                         ((:left :right nil) (- src-y +LOOK_HALF_RANGE+))))
         (map-height (array-dimension map-wall-data 0))
         (map-width (array-dimension map-wall-data 1))
         (local-src-x (- src-x rect-start-x))
         (local-src-y (- src-y rect-start-y))
         (min-local-x (max 0 (- rect-start-x)))
         (max-local-x (min +LOOK_RANGE+ (- map-width rect-start-x)))
         (min-local-y (max 0 (- rect-start-y)))
         (max-local-y (min +LOOK_RANGE+ (- map-height rect-start-y))))

    (when (or (>= min-local-x max-local-x)
              (>= min-local-y max-local-y)
              (< local-src-x min-local-x)
              (>= local-src-x max-local-x)
              (< local-src-y min-local-y)
              (>= local-src-y max-local-y))
      (return-from run-bfs-flee nil))

    (incf *cur-pathfind-id*)

    ;; wrap around when all 22 bits for pathfind-id are set
    (when (>= *cur-pathfind-id* +PATHFIND_ID_MAX_VAL+)
      (fill *pathfind-visited-state-arr* 0)
      (setq *cur-pathfind-id* 1))

    (let* ((pathfind-prefix (ash *cur-pathfind-id* +PATHFIND_PAYLOAD_BITS+))
           (tile-queue *pathfind-forward-queue*)
           (dist-queue *pathfind-backward-queue*)
           (head 0)
           (tail 0))
      ;; seed all threats at distance 0
      (loop for i from 0 below (1- (length threat-poses-arr)) by 2
            for tx = (- (aref threat-poses-arr i) rect-start-x)
            for ty = (- (aref threat-poses-arr (1+ i)) rect-start-y)
            do
        (when (and (<= min-local-x tx) (< tx max-local-x)
                   (<= min-local-y ty) (< ty max-local-y))
          (let ((idx (+ (* ty +LOOK_RANGE+) tx)))
            (when (/= (logand (aref *pathfind-visited-state-arr* idx) +PATHFIND_ID_MASK+)
                      pathfind-prefix)
              (setf (aref *pathfind-visited-state-arr* idx) pathfind-prefix
                    (aref tile-queue tail) idx
                    (aref dist-queue tail) 0)
              (incf tail)))))

      (when (zerop tail)
        (return-from run-bfs-flee nil))

      ;; flood-fill outward from threats to compute distance map
      (loop while (< head tail) do
        (let* ((cur-idx (aref tile-queue head))
               (cur-dist (aref dist-queue head))
               (next-dist (1+ cur-dist))
               (cur-x (mod cur-idx +LOOK_RANGE+))
               (cur-y (truncate cur-idx +LOOK_RANGE+)))
          (incf head)
          (loop for dir from 0 to 3
                for nx = (+ cur-x (ecase dir (0 0) (1 0) (2 -1) (3 1)))
                for ny = (+ cur-y (ecase dir (0 -1) (1 1) (2 0) (3 0)))
                when (and (<= min-local-x nx) (< nx max-local-x)
                          (<= min-local-y ny) (< ny max-local-y)
                          (let ((gx (+ rect-start-x nx))
                                (gy (+ rect-start-y ny)))
                            (and (zerop (sbit map-wall-data gy gx))
                                 (zerop (chunk-get map-chunks gx gy)))))
                do
            (let ((n-idx (+ (* ny +LOOK_RANGE+) nx)))
              (when (/= (logand (aref *pathfind-visited-state-arr* n-idx) +PATHFIND_ID_MASK+)
                        pathfind-prefix)
                (setf (aref *pathfind-visited-state-arr* n-idx) (logior pathfind-prefix next-dist)
                      (aref tile-queue tail) n-idx
                      (aref dist-queue tail) next-dist)
                (incf tail))))))

      ;; evaluate current tile + 4 neighbor tiles
      ;; pick the direction with the highest threat distance
      (let* ((src-idx (+ (* local-src-y +LOOK_RANGE+) local-src-x))
             (src-entry (aref *pathfind-visited-state-arr* src-idx))
             (best-dist (if (= (logand src-entry +PATHFIND_ID_MASK+) pathfind-prefix)
                            (logand src-entry +FLEE_DIST_MASK+)
                            +FLEE_DIST_MASK+))
             (best-dir nil))
        (loop for dir from 0 to 3
              for nx = (+ local-src-x (ecase dir (0 0) (1 0) (2 -1) (3 1)))
              for ny = (+ local-src-y (ecase dir (0 -1) (1 1) (2 0) (3 0)))
              when (and (<= min-local-x nx) (< nx max-local-x)
                        (<= min-local-y ny) (< ny max-local-y)
                        (let ((gx (+ rect-start-x nx))
                              (gy (+ rect-start-y ny)))
                          (and (zerop (sbit map-wall-data gy gx))
                               (zerop (chunk-get map-chunks gx gy)))))
              do
          (let* ((n-idx (+ (* ny +LOOK_RANGE+) nx))
                 (n-entry (aref *pathfind-visited-state-arr* n-idx))
                 (n-dist (if (= (logand n-entry +PATHFIND_ID_MASK+) pathfind-prefix)
                             (logand n-entry +FLEE_DIST_MASK+)
                             +FLEE_DIST_MASK+)))
            (when (> n-dist best-dist)
              (setq best-dist n-dist
                    best-dir (ecase dir
                               (0 :up)
                               (1 :down)
                               (2 :left)
                               (3 :right))))))
        best-dir)))
)
