#!/usr/bin/racket
#lang racket

(define line (first (file->lines "input")))
(define testline (first (file->lines "test_input")))

(define (split aline)
  (local ((define (split aline files freespace)
            (cond
              [(empty? (rest (rest aline))) (list (reverse (cons (string->number (first aline)) files)) (reverse freespace))];; last entry is empty string, so can ignore
              [else (split (rest (rest aline))
                           (cons (string->number (first aline)) files)
                           (cons (string->number (first (rest aline))) freespace))])))
    (split (rest (string-split aline "")) empty empty)))

(define (n-times element n)
            (cond
              [(= 0 n) empty]
              [else (cons element (n-times element (- n 1)))]))

(define (decompress aline)
  (local ((define (back-place reverse-files freespace-amount id fs)
            (cond
              [(or (empty? reverse-files)) (list fs id reverse-files)]
              [(= 0 freespace-amount) (list fs id reverse-files)]
              [(= freespace-amount (first reverse-files)) (list (append fs (n-times id freespace-amount)) (- id 1) (rest reverse-files))]
              [(> (first reverse-files) freespace-amount) (list (append fs (n-times id freespace-amount)) id (cons (- (first reverse-files)
                                                                                                                      freespace-amount) (rest reverse-files)))]
              [(< (first reverse-files) freespace-amount)
               (back-place (rest reverse-files) (- freespace-amount (first reverse-files)) (- id 1) (append fs (n-times id (first reverse-files))))]))
          (define (decompress files freespace front-id back-id fs)
            (cond
              [(empty? files) fs]
              [else (let* ([fs-new (append fs (n-times front-id (first files)))]
                           [id-new (+ front-id 1)]
                           [result-backplace (back-place (reverse (rest files)) (first freespace) back-id fs-new)]
                           [fs-new (first result-backplace)]
                           [back-id-new (first (rest result-backplace))]
                           [files-new (reverse (first (rest (rest result-backplace))))])
                      (decompress files-new (rest freespace) id-new back-id-new fs-new))])))
    (let* ([spl (split aline)]
           [files (first spl)]
           [freespace (first (rest spl))])
      (decompress files freespace 0 (- (length files) 1) empty))))

(define (checksum aline)
  (local ((define (checksum dline c)
            (cond
              [(empty? dline) 0]
              [else (+ (* c (first dline))
                       (checksum (rest dline) (+ c 1)))])))
    (checksum (decompress aline) 0)))

(define testanswer (checksum testline))
(define answer1 (checksum line))

;; Part 2

(define (to-instructions files)
  (local ((define (to-instructions files c)
            (cond
              [(empty? files) empty]
              [else (cons (list (first files) c)
                          (to-instructions (rest files) (+ c 1)))])))
    (to-instructions files 0)))

(define (remove-last alist)
  (cond
    [(or (empty? alist) (empty? (rest alist))) empty]
    [else (cons (first alist) (remove-last (rest alist)))]))

(define (decompress2 instructions freespace)
  (local ((define (place-at alist element n)
            (cond
              [(empty? alist) (list element)]
              [(= 0 n) (cons element alist)]
              [else (cons (first alist) (place-at (rest alist) element (- n 1)))]))
          (define (place-left? instruction freespace index maxindex)
            (cond
              [(or (> index maxindex) (empty? freespace)) false]
              [(>= (first freespace) (first instruction)) index]
              [else (place-left? instruction (rest freespace) (+ index 1) maxindex)]))
          (define (remove-element alist index)
            (cond
              [(= 0 index) (rest alist)]
              [else (cons (first alist) (remove-element (rest alist) ( - index 1)))]))
          (define (replace-element alist index new-entry)
            (cond
              [(empty? alist) (list new-entry)]
              [(= 0 index) (cons new-entry (rest alist))]
              [else (cons (first alist) (replace-element (rest alist) (- index 1) new-entry))]))
          (define (update-freespace-list freespace instruction i position)
            (let* ([p1 position]
                   [p2 (- position 1)]
                   [opened-space (first instruction)])
              (cond
                [(>= position (length freespace))
                 (place-at (replace-element (remove-last freespace)
                                            (- i 1) (- (list-ref freespace (- i 1)) opened-space))
                           0 (- i 1))]
                [else (place-at (replace-element (place-at (remove-element (remove-element freespace p2) p2)
                                                 (+ (list-ref freespace p1)
                                                    (list-ref freespace p2)
                                                    opened-space) p2)
                                       (- i 1)
                                       (- (list-ref freespace (- i 1))
                                          opened-space))
                                0 (- i 1))])))
          (define (decompress instructions freespace current-pos)
            (cond
              [(empty? instructions) (list (append freespace (list 0)))]
              [else (let ([i (place-left? (first instructions) freespace 1 current-pos)]
                          [strlength (first (first instructions))])
                      (cond
                        [(not i)
                         (cons (first instructions) (decompress (rest instructions) freespace (- current-pos 1)))]
                        
                        [else (decompress (place-at (rest instructions) (first instructions) (- (length (rest instructions)) i))
                                          (update-freespace-list freespace (first instructions) i current-pos)
                                          current-pos)]))])))
    (decompress (reverse instructions) freespace (length freespace))))

(define (checksum2 aline)
  (local ((define (instructions-to-list instructions freespace)
            (cond
              [(empty? instructions) empty]
              [else (append (n-times (first (rest (first instructions))) (first (first instructions)))
                            (n-times 0 (first freespace))
                            (instructions-to-list (rest instructions) (rest freespace)))]))
          (define (checksum2 dlist c)
            (cond
              [(empty? dlist) 0]
              [else (+ (* c (first dlist))
                       (checksum2 (rest dlist) (+ c 1)))])))
    (let* ([spl (split aline)]
           [instr (to-instructions (first spl))]
           [freespace (first (rest spl))]
           [res (decompress2 instr freespace)]
           [instructions (reverse (remove-last res))]
           [fs (last res)]
           [dlist (instructions-to-list instructions fs)])
      (checksum2 dlist 0))))

(define testanswer2 (checksum2 testline))
(define answer2 (checksum2 line))

;; (define testanswer (let* ([spl (split testline)]
;;                           [instructions (to-instructions (first spl))]
;;                           [freespace (first (rest spl))])
;;                      (checksum


(define (first-n alist n)
  (cond
    [(= 0 n) empty]
    [else (cons (first alist) (first-n (rest alist) (- n 1)))]))
