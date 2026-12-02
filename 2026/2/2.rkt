#lang racket

;; imports as string, so need to change to number
(define testlines (map string->list (file->lines "test_input"))) ;; list of lists of instructions
(define lines (first (map string->list (file->lines "input")))) ;; list of instructions

(define order (list #\r #\o #\y #\g #\b #\v #\r #\o #\y #\g #\b #\v))

;; Follows list of instructions counting the distance traveled
(define (travel list-of-instructions)
  (local ((define (move-to-point orderlist start)
            (cond
              [(equal? (first orderlist) start) orderlist]
              [else (move-to-point (append (rest orderlist) (list (first orderlist))) start)]))
          (define (travel-to-next-point orderlist destination distance-traveled)
            (cond
              [(equal? (first orderlist) destination) (list distance-traveled orderlist)]
              [else (travel-to-next-point (append (rest orderlist) (list (first orderlist)))
                                          destination
                                          (+ distance-traveled 1))]))
          (define (total-distance list-of-instructions orderlist acc)
            (cond
              [(empty? list-of-instructions) acc]
              [else (let* [(next (travel-to-next-point (append (rest orderlist) (list (first orderlist)))
                                                       (first list-of-instructions)
                                                       1))
                           (acc (+ acc (first next)))
                           (next-orderlist (first (rest next)))]
                      (total-distance (rest list-of-instructions) next-orderlist acc))])))
    (total-distance list-of-instructions order 0)))

(define testanswers (map travel testlines))
(define answer (first (map travel lines)))

;; ----------------- Part two -----------------
(define testlines2 (map string->list (file->lines "test_input2")))
(define (rearrange instruction)
  (local ((define (reverse-orderlist ol)
            (let* [(new-ol (append (rest ol) (list (first ol))))]
              (reverse new-ol)))
          (define (get-count instruction cnt)
            (cond
              [(empty? instruction) cnt]
              [else (get-count (rest instruction)
                               (hash-set cnt (first instruction)
                                         (+ 1 (hash-ref cnt (first instruction) 0))))]))
          (define (append-instruction reverse-order cnt new-instructions);; pos of reverse order also denotes current pos.
            (cond
              [(= 0 (hash-ref cnt (first reverse-order) 0))
               (append-instruction (append (rest reverse-order) (list (first reverse-order)))
                                   cnt
                                   new-instructions)]
              [else (list reverse-order (hash-set cnt (first reverse-order)
                                                  (- (hash-ref cnt (first reverse-order)) 1))
                          (append new-instructions (list (first reverse-order))))]))
          (define (rearrange reverse-order cnt new-instructions)
            (cond
              [(= 0 (foldl + 0 (hash-values cnt))) new-instructions]
              [else (let [(next-step (append-instruction reverse-order cnt new-instructions))]
                      (rearrange (first next-step) (first (rest next-step)) (first (rest (rest next-step)))))])))
    (rearrange (reverse-orderlist order) (get-count instruction (make-immutable-hash)) empty)))

(define testanswers2 (map (lambda (el) (travel (rearrange el))) testlines2))
(define answer2 (travel (rearrange (first lines))))
