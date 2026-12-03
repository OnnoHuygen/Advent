#lang racket

(define testlines (map string->list (file->lines "test_input"))) ;; list of lists of instructions
(define testlines2 (map string->list (file->lines "test_input2"))) ;; list of lists of instructions

(define lines (map string->list (file->lines "input"))) ;; list of instructions

;; (define (lines->grid lines)
;; Put them in a grid represented by nested hashes
(define (to-grid gridlines)
  (local ((define (to-line aline index gridline)
            (cond
              [(empty? aline) gridline]
              [else (to-line (rest aline) (+ index 1) (hash-set gridline index (first aline)))]))
          (define (to-grid gridlines index grid)
            (cond
              [(empty? gridlines) grid]
              [else (to-grid (rest gridlines) (+ index 1) (hash-set grid index (to-line (first gridlines) 0 (make-immutable-hash))))])))
    (to-grid gridlines 0 (make-immutable-hash))))

;; check squares
(define (check-squares grid)
  (local ((define (is-square? xpos ypos len grid)
            (cond
              [(and (char=? (hash-ref (hash-ref grid ypos) (+ xpos len)) #\#)
                    (char=? (hash-ref (hash-ref grid (+ ypos len)) xpos) #\#)
                    (char=? (hash-ref (hash-ref grid (+ ypos len)) (+ xpos len)) #\#)) true]
              [else false]))
          (define (all-squares xpos ypos maxx maxy len grid)
            (cond
              [(or (> (+ xpos len) maxx)
                   (> (+ ypos len) maxy)) 0]
              [(is-square? xpos ypos len grid)
               (+ 1 (all-squares xpos ypos maxx maxy (+ len 1) grid))]
              [else (all-squares xpos ypos maxx maxy (+ len 1) grid)]))
          (define (count-squares xpos ypos maxx maxy grid)
            (cond
              [(= ypos maxy) 0]
              [(= xpos maxx) (count-squares 0 (+ ypos 1) maxx maxy grid)]
              [(char=? (hash-ref (hash-ref grid ypos) xpos) #\.)
               (count-squares (+ xpos 1) ypos maxx maxy grid)]
              [(+ (all-squares xpos ypos maxx maxy 1 grid)
                  (count-squares (+ xpos 1) ypos maxx maxy grid))])))
    (let* [(xmax (foldl max 0 (hash-keys (hash-ref grid 0 (make-immutable-hash)))))
           (ymax (foldl max 0 (hash-keys grid)))]
      (count-squares 0 0 xmax ymax grid))))

(define testanswer1 (check-squares (to-grid testlines)))
(define testanswer2 (check-squares (to-grid testlines2)))
(define answer (check-squares (to-grid lines)))

;; ------------ Part two ---------------
;; Rotation should be checked easily by just checking the south-east quartile of the space
;; Adapt function a bit to include a ylen and iterate over that.

;; basis distances are length from upper left square to the square in its south-east quartile

;; Coordinates of rotated square:
;; (x,y), (x+xlen, y+ylen), (x+xlen-ylen, y+xlen+ylen), (x-ylen, y+xlen)

(define (check-squares-with-rotation grid)
  (local ((define (is-square? xpos ypos xlen ylen grid)
            (cond
              [(and (char=? (hash-ref (hash-ref grid (+ ypos ylen)) (+ xpos xlen)) #\#)
                    (char=? (hash-ref (hash-ref grid (+ ypos xlen ylen)) (+ xpos xlen (* -1 ylen))) #\#)
                    (char=? (hash-ref (hash-ref grid (+ ypos xlen)) (+ xpos (* -1 ylen))) #\#)) true]
              [else false]))
          (define (all-squares xpos ypos maxx maxy xlen ylen grid)
            (cond
              [(> (+ xpos xlen) maxx) 0]
              [(or (< (+ xpos xlen (* -1  ylen)) 0)
                   (< (- xpos ylen) 0)
                   (> (+ ypos xlen ylen) maxy)
                   (> (+ xpos xlen) maxx))
               (all-squares xpos ypos maxx maxy (+ xlen 1) 0 grid)]
              [(is-square? xpos ypos xlen ylen grid)
               (+ 1 (all-squares xpos ypos maxx maxy xlen (+ ylen 1) grid))]
              [else (all-squares xpos ypos maxx maxy xlen (+ ylen 1) grid)]))
          (define (count-squares xpos ypos maxx maxy grid)
            (cond
              [(= ypos maxy) 0]
              [(= xpos maxx) (count-squares 0 (+ ypos 1) maxx maxy grid)]
              [(char=? (hash-ref (hash-ref grid ypos) xpos) #\.)
               (count-squares (+ xpos 1) ypos maxx maxy grid)]
              [(+ (all-squares xpos ypos maxx maxy 1 0 grid)
                  (count-squares (+ xpos 1) ypos maxx maxy grid))])))
    (let* [(xmax (foldl max 0 (hash-keys (hash-ref grid 0 (make-immutable-hash)))))
           (ymax (foldl max 0 (hash-keys grid)))]
      (count-squares 0 0 xmax ymax grid))))

(define testanswer1 (check-squares-with-rotation (to-grid testlines)))
(define testanswer3 (check-squares-with-rotation (to-grid (map string->list (file->lines "test_input3")))))
(define answer (check-squares-with-rotation (to-grid lines)))
