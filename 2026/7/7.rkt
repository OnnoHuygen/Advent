#lang racket

(define testlines (map (lambda (el) (string-split el " ")) (file->lines "test_input")))
(define lines (map (lambda (el) (string-split el " ")) (file->lines "input")))

(define (nth alist n)
  (cond
    [(= 0 n) (first alist)]
    [else (nth (rest alist) (- n 1))]))

(define (follow-to-coords instruction-hash ref); ref: coord or function
    (cond
      [(list? ref) ref]
      [else (ref instruction-hash)])); function

(define (fill-hash lines)
  (local ((define (c-string->list c-string)
            (let* ([spl (string-split c-string ",")]
                   [x (string->number (first spl))]
                   [y (string->number (first (rest spl)))])
              (list x y)))
          (define (add-instruction instruction resulthash)
            (cond
              [(string=? "at" (first (rest (rest instruction))))
               (hash-set resulthash (first instruction)
                         (c-string->list (nth instruction 3)))]
              [(string=? "between" (nth instruction 2))
               (hash-set resulthash (first instruction)
                         (lambda (instruction-hash)
                           (let* ([ref1 (hash-ref instruction-hash (nth instruction 3))]; coord or function
                                  [ref2 (hash-ref instruction-hash (nth instruction 5))]
                                  [c1 (follow-to-coords instruction-hash ref1)]
                                  [c2 (follow-to-coords instruction-hash ref2)]
                                  [x (/ (+ (first c1) (first c2)) 2)]
                                  [y (/ (+ (first (rest c1)) (first (rest c2))) 2)])
                             (list x y))))]
              [else ; relative to other coor
               (hash-set resulthash (first instruction)
                         (lambda (instruction-hash)
                           (let* ([ref (hash-ref instruction-hash (nth instruction 4))]
                                  [c (follow-to-coords instruction-hash ref)]
                                  [spl (string-split (nth instruction 2) ",")]
                                  [xdif (string->number (first spl))]
                                  [ydif (string->number (first (rest spl)))]
                                  [x (+ (first c) xdif)]
                                  [y (+ (first (rest c)) ydif)])
                             (list x y))))]))
          (define (fill-hash resulthash lines)
            (cond
              [(empty? lines) resulthash]
              [else (fill-hash (add-instruction (first lines) resulthash)
                               (rest lines))])))
    (fill-hash (make-immutable-hash) lines)))

(define testanswer ((hash-ref (fill-hash testlines) "SHOVEL") (fill-hash testlines)))
(define answer ((hash-ref (fill-hash lines) "SHOVEL") (fill-hash lines)))

;; -------------- Part 2 -------------
;; lol X is only present in the second part 
;(define answer2 ((hash-ref (fill-hash lines) "X") (fill-hash lines)))
(define filled-hash (fill-hash lines))
(define testhash (fill-hash testlines))

(define (contains? instruction location)
  (cond
    [(empty? instruction) false]
    [(string=? (first instruction) location) true]
    [else (contains? (rest instruction) location)]))

(define x-instruction (filter (lambda (el) (contains? el "X")) lines))


(define (get-all-unfilled lines filled-hash)
  (local ((define (get-all-locations-line line)
            (cond
              [(string=? (nth line 2) "at")
               (list (first line))]
              [(string=? (nth line 2) "between")
               (list (first line) (nth line 3) (nth line 5))]
              [(string=? (nth line 3) "from")
               (list (first line) (nth line 4))]))
          (define (get-all-unfilled lines filled-hash)
            (cond
              [(empty? lines) empty]
              [else (append (filter (lambda (el) (not (hash-has-key? filled-hash el)))
                                    (get-all-locations-line (first lines)))
                            (get-all-unfilled (rest lines) filled-hash))])))
    (get-all-unfilled lines filled-hash)))

;; Back filling can not contain instructions "is at ..,..", as those
;; would have been filled in the forward fill.
(define (backwards-fill filled-hash lines unfilled-locations)
  (local ((define (fetch-instruction location lines)
            (first (filter (lambda (el) (contains? el location)) lines)))
          (define (backfill instruction location filled-hash)
            (cond
              [(string=? "from" (nth instruction 3))
               (hash-set filled-hash location
                         (lambda (instruction-hash)
                           (let* ([ref (hash-ref instruction-hash (first instruction))]
                                  [c (follow-to-coords instruction-hash ref)]
                                  [spl (string-split (nth instruction 2) ",")]
                                  [xdif (* -1 (string->number (first spl)))]
                                  [ydif (* -1 (string->number (first (rest spl))))]
                                  [x (+ (first c) xdif)]
                                  [y (+ (first (rest c)) ydif)])
                             (list x y))))]
              [(and (string=? "between" (nth instruction 2))
                    (string=? location (nth instruction 3)))
               (hash-set filled-hash location
                         (lambda (instruction-hash)
                           (let* ([ref1 (hash-ref instruction-hash (nth instruction 0))]; coord or function
                                  [ref2 (hash-ref instruction-hash (nth instruction 5))]
                                  [c1 (follow-to-coords instruction-hash ref1)]
                                  [c2 (follow-to-coords instruction-hash ref2)]
                                  [x (- (* 2  (first c1)) (first c2))]
                                  [y (- (* 2 (first (rest c1))) (first c2))])
                             (list x y))))]
              [(and (string=? "between" (nth instruction 2))
                    (string=? location (nth instruction 5)))
               (hash-set filled-hash location
                         (lambda (instruction-hash)
                           (let* ([ref1 (hash-ref instruction-hash (nth instruction 0))]; coord or function
                                  [ref2 (hash-ref instruction-hash (nth instruction 3))]
                                  [c1 (follow-to-coords instruction-hash ref1)]
                                  [c2 (follow-to-coords instruction-hash ref2)]
                                  [x (- (* 2  (first c1)) (first c2))]
                                  [y (- (* 2 (first (rest c1))) (first c2))])
                             (list x y))))]))
          (define (backwards-fill filled-hash lines unfilled-locations)
            (cond
              [(empty? unfilled-locations) filled-hash]
              [else (backwards-fill (backfill (fetch-instruction (first unfilled-locations) lines)
                                              (first unfilled-locations) filled-hash)
                                    lines (rest unfilled-locations))])))
    (backwards-fill filled-hash lines unfilled-locations)))

(define full-hash (backwards-fill filled-hash lines (get-all-unfilled lines filled-hash)))

;; (define answer
;;   (let ([full-hash (backwards-fill filled-hash lines (get-all-unfilled lines filled-hash))])
;;     ((hash-ref full-hash "X") full-hash)))
