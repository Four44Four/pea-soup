(in-package #:pea-soup)

(let* ((+CHUNK_SHIFT+ 4)
       (+CHUNK_INV_SHIFT+ (- +CHUNK_SHIFT+))
       (+CHUNK_SIZE+ (ash 1 +CHUNK_SHIFT+))
       (+CHUNK_MASK+ (1- +CHUNK_SIZE+)))

  (test-eql "--get-chunk-coord 0" 0
    (--get-chunk-coord 15))

  (test-eql "--get-chunk-coord 1" 1
    (--get-chunk-coord 16))

  (test-eql "--get-chunk-coord 2" 2
    (--get-chunk-coord 35))

  (test-eql "--get-chunk-coord 3" 3
    (--get-chunk-coord 50))

  (test-eql "--get-chunk-local-coord 0" 15
    (--get-chunk-local-coord 15))

  (test-eql "--get-chunk-local-coord 1" 0
    (--get-chunk-local-coord 16))

  (test-eql "--get-chunk-local-coord 2" 3
    (--get-chunk-local-coord 35))

  (test-eql "--get-chunk-local-coord 3" 2
    (--get-chunk-local-coord 50))

  (test-eql "--get-chunk-flat-entity-data-idx 0" 53
    (--get-chunk-flat-entity-data-idx 5 3))

  (test-eql "--get-chunk-flat-entity-data-idx 1" 18
    (--get-chunk-flat-entity-data-idx 34 17))

  (test-eql "--get-chunk-flat-entity-data-idx 2" 61
    (--get-chunk-flat-entity-data-idx 29 67))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(let* ((+MAP_WIDTH+ 48)
       (+MAP_HEIGHT+ 48)
       (+CHUNKS_PER_ROW+ (ceiling +MAP_WIDTH+ +CHUNK_SIZE+))
       (+CHUNKS_PER_COL+ (ceiling +MAP_HEIGHT+ +CHUNK_SIZE+))
       (+CHUNK_AREA+ (* +CHUNK_SIZE+ +CHUNK_SIZE+))
       (map-chunks (create-chunks +CHUNKS_PER_COL+ +CHUNKS_PER_ROW+ +CHUNK_AREA+))
       (entities (make-hash-table :test #'eql)))

;; +--------------------------------------------------+
;; |                |                |                |
;; |                |                |                |
;; |                | 3              |                |
;; |                |                |                |
;; |                |                |                |
;; |    0           |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |            6   |                |                |
;; |----------------|----------------|----------------|
;; |                |           4    |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |   1            |                |
;; |                |                |                |
;; |                |                |                |
;; |                |              *7|                |
;; |                |                |                |
;; |                |                |                |
;; |                |     2          |                |
;; |                |                |                |
;; |                |                |                |
;; |----------------|----------------|----------------|
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |         5      |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; |                |                |                |
;; +----------------|----------------|----------------+

  (test-eql "chunk-insert chunk-get 0" 67
    (let* ((entity-map-x 4)
           (entity-map-y 5)
           (entity-out (make-entity :id 67
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 0)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))

  (test-eql "chunk-insert chunk-get 1" 78
    (let* ((entity-map-x 19)
           (entity-map-y 23)
           (entity-out (make-entity :id 78
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 1)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))


  (test-eql "chunk-insert chunk-get 2" 99
    (let* ((entity-map-x 21)
           (entity-map-y 29)
           (entity-out (make-entity :id 99
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 2)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))

  (test-eql "chunk-insert chunk-get 3" 107
    (let* ((entity-map-x 17)
           (entity-map-y 2)
           (entity-out (make-entity :id 107
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 3)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))

  (test-eql "chunk-insert chunk-get 4" 91
    (let* ((entity-map-x 27)
           (entity-map-y 16)
           (entity-out (make-entity :id 91
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 4)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))

  (test-eql "chunk-insert chunk-get 5" 25
    (let* ((entity-map-x 9)
           (entity-map-y 39)
           (entity-out (make-entity :id 25
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 5)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))

  (test-eql "chunk-insert chunk-get 6" 83
    (let* ((entity-map-x 12)
           (entity-map-y 15)
           (entity-out (make-entity :id 83
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 6)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))

  (test-eql "chunk-get 0" 67
    (chunk-get map-chunks 4 5))

  (test-eql "chunk-get 1" 78
    (chunk-get map-chunks 19 23))

  (test-eql "chunk-get 2" 99
    (chunk-get map-chunks 21 29))

  (test-eql "chunk-get 3" 107
    (chunk-get map-chunks 17 2))

  (test-eql "chunk-get 4" 91
    (chunk-get map-chunks 27 16))

  (test-eql "chunk-get 5" 25
    (chunk-get map-chunks 9 39))

  (test-eql "chunk-get 6" 83
    (chunk-get map-chunks 12 15))

  (test-equal "chunk-do-entities 0" '(0 6)
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 0 0))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 1" '(3)
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 1 0))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 2" '()
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 2 0))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 3" '()
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 0 1))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 4" '(1 2 4)
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))


  (test-equal "chunk-do-entities 5" '()
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 2 1))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 6" '(5)
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 0 2))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 7" '()
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 1 2))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 8" '()
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 2 2))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "rect-do-entities 0" '(6 4)
    (let ((ret-list '()))
      (rect-do-entities (cur-entity (entities map-chunks 8 10
                                                         30 18))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "rect-do-entities 1" '(1 4)
    (let ((ret-list '()))
      (rect-do-entities (cur-entity (entities map-chunks 16 16
                                                         31 26))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "rect-do-entities 2" '(1)
    (let ((ret-list '()))
      (rect-do-entities (cur-entity (entities map-chunks 16 16
                                                         25 26))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "rect-do-entities 3" '(1 2 5)
    (let ((ret-list '()))
      (rect-do-entities (cur-entity (entities map-chunks 3 20
                                                         22 42))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "rect-do-entities 4" '(1 5)
    (let ((ret-list '()))
      (rect-do-entities (cur-entity (entities map-chunks 3 20
                                                         21 42))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "rect-do-entities 5" '(0 3)
    (let ((ret-list '()))
      (rect-do-entities (cur-entity (entities map-chunks -100 -100
                                                         17000 10))
        (push (entity-team-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-eql "entity-active-tiles-idx 0" 0
    (entity-chunk-active-tiles-idx (gethash 67 entities)))

  (test-eql "entity-active-tiles-idx 1" 0
    (entity-chunk-active-tiles-idx (gethash 78 entities)))

  (test-eql "entity-active-tiles-idx 2" 1
    (entity-chunk-active-tiles-idx (gethash 99 entities)))

  (test-eql "entity-active-tiles-idx 3" 0
    (entity-chunk-active-tiles-idx (gethash 107 entities)))

  (test-eql "entity-active-tiles-idx 4" 2
    (entity-chunk-active-tiles-idx (gethash 91 entities)))

  (test-eql "entity-active-tiles-idx 5" 0
    (entity-chunk-active-tiles-idx (gethash 25 entities)))

  (test-eql "entity-active-tiles-idx 6" 1
    (entity-chunk-active-tiles-idx (gethash 83 entities)))

  (test-equal "chunk-remove 0" '(83)
    (let ((ret-list '()))
      (chunk-remove entities map-chunks (gethash 67 entities))
      (chunk-do-entities (cur-entity (entities map-chunks 0 0))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-remove 1" '()
    (let ((ret-list '()))
      (chunk-remove entities map-chunks (gethash 83 entities))
      (chunk-do-entities (cur-entity (entities map-chunks 0 0))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-remove 2" '(91 99)
    (let ((ret-list '()))
      (chunk-remove entities map-chunks (gethash 78 entities))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-eql "chunk-insert chunk-get 7" 35
    (let* ((entity-map-x 31)
           (entity-map-y 26)
           (entity-out (make-entity :id 35
                                    :map-x entity-map-x :map-y entity-map-y
                                    :team-id 7)))
      (setf (gethash (entity-id entity-out)
                     entities)
            entity-out)
      (chunk-insert map-chunks entity-out entity-map-x entity-map-y)
      (chunk-get map-chunks entity-map-x entity-map-y)))

  (test-equal "chunk-do-entities 9" '(91 99 35)
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-move 0" '(91 99 35)
    (let ((target-entity (gethash 35 entities))
          (ret-list '()))
      (chunk-move entities map-chunks target-entity
                  (entity-map-x target-entity) (1- (entity-map-y target-entity)))
      (setf (entity-map-y target-entity)
            (1- (entity-map-y target-entity)))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-move 1" '(91 99 35)
    (let ((target-entity (gethash 35 entities))
          (ret-list '()))
      (chunk-move entities map-chunks target-entity
                  (entity-map-x target-entity) (- (entity-map-y target-entity) 5))
      (setf (entity-map-y target-entity)
            (- (entity-map-y target-entity) 5))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-move 2" '(91 99)
    (let ((target-entity (gethash 35 entities))
          (ret-list '()))
      (chunk-move entities map-chunks target-entity
                  (entity-map-x target-entity) (- (entity-map-y target-entity) 5))
      (setf (entity-map-y target-entity)
            (- (entity-map-y target-entity) 5))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 9" '(107 35)
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 1 0))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-move 3" '(107 35)
    (let ((target-entity (gethash 35 entities))
          (ret-list '()))
      (chunk-move entities map-chunks target-entity
                  (1- (entity-map-x target-entity)) (entity-map-y target-entity))
      (setf (entity-map-x target-entity)
            (1- (entity-map-x target-entity)))
      (chunk-do-entities (cur-entity (entities map-chunks 1 0))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-move 4" '(107)
    (let ((target-entity (gethash 35 entities))
          (ret-list '()))
      (chunk-move entities map-chunks target-entity
                  (entity-map-x target-entity) (1+ (entity-map-y target-entity)))
      (setf (entity-map-y target-entity)
            (1+ (entity-map-y target-entity)))
      (chunk-do-entities (cur-entity (entities map-chunks 1 0))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-do-entities 10" '(91 99 35)
    (let ((ret-list '()))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-remove 3" '(91 99)
    (let ((ret-list '()))
      (chunk-remove entities map-chunks (gethash 35 entities))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

  (test-equal "chunk-remove 4" '(91)
    (let ((ret-list '()))
      (chunk-remove entities map-chunks (gethash 99 entities))
      (chunk-do-entities (cur-entity (entities map-chunks 1 1))
        (push (entity-id cur-entity)
              ret-list))
      (nreverse ret-list)))

)
)
