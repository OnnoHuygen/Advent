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

;; Some progress
;; code below resolves unkowns that can simply be solved by following references.

;; This does not solve it yet. I should put everything in a large augmented matrix and
;; solve that matrix.
(define filled-hash (fill-hash lines))
(define testhash (fill-hash testlines))

(define x-instruction (filter (lambda (el) (contains? el "X")) lines))

(define (fill-only-definite instructions)
  (local ((define (c-string->list c-string)
            (let* ([spl (string-split c-string ",")]
                   [x (string->number (first spl))]
                   [y (string->number (first (rest spl)))])
              (list x y)))
          (define (fill instructions result-hash)
            (cond
              [(empty? instructions) result-hash]
              [(string=? "at" (nth (first instructions) 2))
               (fill (rest instructions)
                     (hash-set result-hash (first (first instructions))
                               (c-string->list (nth (first instructions) 3))))]
              [else (fill (rest instructions) result-hash)])))
    (fill instructions (make-immutable-hash))))

(define test-definite (fill-only-definite testlines))
(define definite (fill-only-definite lines))
             
(define (contains? instruction location)
  (cond
    [(empty? instruction) false]
    [(string=? (first instruction) location) true]
    [else (contains? (rest instruction) location)]))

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

(define (fetch-instructions location lines)
            (filter (lambda (el) (contains? el location)) lines))

(define (resolve-layer definite-hash lines unfilled-locations)
  (local ((define (fetch-instructions location lines)
            (filter (lambda (el) (contains? el location)) lines))
          (define (resolve-layer unfilled-locations definite-hash lines)
            (cond
              [(empty? unfilled-locations) definite-hash]
              [else (let ([instructions (fetch-instructions (first unfilled-locations) lines)])
                      (resolve-layer (rest unfilled-locations) (fill-try-list instructions (first unfilled-locations) definite-hash) lines))]))
          (define (fill-try-list instructions location definite-hash)
            (cond
              [(empty? instructions) definite-hash]
              [else (fill-try-list (rest instructions) location (fill-try (first instructions) location definite-hash))]))
          (define (fill-try instruction location definite-hash);; either returns definite-hash or definite-hash with filled location.
            (cond
              [(hash-has-key? definite-hash location) definite-hash]; already filled by a different instruction.
              [(string=? "between" (nth instruction 2))
               (cond
                 [(string=? (first instruction) location)
                  (cond
                    [(and (hash-has-key? definite-hash (nth instruction 3))
                          (hash-has-key? definite-hash (nth instruction 5)))
                     (let* ([c1 (hash-ref definite-hash (nth instruction 3))]; coord or function
                            [c2 (hash-ref definite-hash (nth instruction 5))]
                            ;; [c1 (follow-to-coords definite-hash ref1)]
                            ;; [c2 (follow-to-coords definite-hash ref2)]
                            [x (/ (+ (first c1) (first c2)) 2)]
                            [y (/ (+ (first (rest c1)) (first (rest c2))) 2)])
                       (hash-set definite-hash location (list x y)))]
                    [else definite-hash])]
                 [(string=? location (nth instruction 3))
                  (cond
                    [(and (hash-has-key? definite-hash (nth instruction 0))
                          (hash-has-key? definite-hash (nth instruction 5)))
                     (let* ([c1 (hash-ref definite-hash (nth instruction 0))]; coord or function
                            [c2 (hash-ref definite-hash (nth instruction 5))]
                            ;; [c1 (follow-to-coords definite-hash ref1)]
                            ;; [c2 (follow-to-coords definite-hash ref2)]
                            [x (- (* 2  (first c1)) (first c2))]
                            [y (- (* 2 (first (rest c1))) (first c2))])
                       (hash-set definite-hash location (list x y)))]
                    [else definite-hash])]
                 [(string=? location (nth instruction 5))
                  (cond
                    [(and (hash-has-key? definite-hash (nth instruction 0))
                          (hash-has-key? definite-hash (nth instruction 3)))
                     (let* ([c1 (hash-ref definite-hash (nth instruction 0))]; coord or function
                            [c2 (hash-ref definite-hash (nth instruction 3))]
                            ;; [c1 (follow-to-coords definite-hash ref1)]
                            ;; [c2 (follow-to-coords definite-hash ref2)]
                            [x (- (* 2  (first c1)) (first c2))]
                            [y (- (* 2 (first (rest c1))) (first c2))])
                       (hash-set definite-hash location (list x y)))]
                    [else definite-hash])])]
              [(string=? "from" (nth instruction 3))
               (cond
                 [(string=? (first instruction) location)
                  (cond
                    [(hash-has-key? definite-hash (nth instruction 4))
                     (let* ([c (hash-ref definite-hash (nth instruction 4))]
                            ;; [c (follow-to-coords definite-hash ref)]
                            [spl (string-split (nth instruction 2) ",")]
                            [xdif (string->number (first spl))]
                            [ydif (string->number (first (rest spl)))]
                            [x (+ (first c) xdif)]
                            [y (+ (first (rest c)) ydif)])
                       (hash-set definite-hash location (list x y)))]
                    [else definite-hash])]
                 [(string=? location (nth instruction 4))
                  (cond
                    [(hash-has-key? definite-hash (first instruction))
                     (let* ([c (hash-ref definite-hash (first instruction))]
                            ;; [c (follow-to-coords instruction-hash ref)]
                            [spl (string-split (nth instruction 2) ",")]
                            [xdif (* -1 (string->number (first spl)))]
                            [ydif (* -1 (string->number (first (rest spl))))]
                            [x (+ (first c) xdif)]
                            [y (+ (first (rest c)) ydif)])
                       (hash-set definite-hash location (list x y)))]
                    [else definite-hash])]
                 [else (print "hello")])])))
    (resolve-layer unfilled-locations definite-hash lines)))


(define (recursively-resolve definite-hash lines)
  (local ((define (recursively-resolve definite-hash lines prev-size)
            (let ([unfilled-locations (get-all-unfilled lines definite-hash)])
              (cond
                [(= (length unfilled-locations) prev-size) definite-hash]
                [else (recursively-resolve (resolve-layer definite-hash lines unfilled-locations)
                                           lines
                                           (length unfilled-locations))]))))
    (recursively-resolve definite-hash lines 0)))


(define filled-definite-hash (recursively-resolve definite lines))

;;; --------------------- This did not work --------------------
;; backfilling does, but there are multiple instructions containing         
;; Back filling can not contain instructions "is at ..,..", as those
;; would have been filled in the forward fill.
(define (backwards-fill filled-hash lines unfilled-locations)
  (local ((define (fetch-instructions location lines)
            (filter (lambda (el) (contains? el location)) lines))
          (define (backfill instruction location filled-hash)
            (cond
              [(and (string=? "from" (nth instruction 3))
                    (hash-has-key? filled-hash (first instruction)))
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
                    (string=? location (nth instruction 3))
                    (hash-has-key? filled-hash (nth instruction 0))
                    (hash-has-key? filled-hash (nth instruction 5)))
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
                    (string=? location (nth instruction 5))
                    (hash-has-key? filled-hash (nth instruction 0))
                    (hash-has-key? filled-hash (nth instruction 3)))
               (hash-set filled-hash location
                         (lambda (instruction-hash)
                           (let* ([ref1 (hash-ref instruction-hash (nth instruction 0))]; coord or function
                                  [ref2 (hash-ref instruction-hash (nth instruction 3))]
                                  [c1 (follow-to-coords instruction-hash ref1)]
                                  [c2 (follow-to-coords instruction-hash ref2)]
                                  [x (- (* 2  (first c1)) (first c2))]
                                  [y (- (* 2 (first (rest c1))) (first c2))])
                             (list x y))))]
              [else filled-hash]))
          ;; iterates over instructions
          (define (backwards-fill-location filled-hash lines location instructions)
            (cond
              [(empty? instructions) filled-hash]
              [else (backwards-fill-location (backfill (first instructions) location filled-hash)
                                             lines location (rest instructions))]))
          (define (backwards-fill-locations filled-hash lines locations)
            (cond
              [(empty? locations) filled-hash]
              [else (backwards-fill-locations
                     (backwards-fill-location filled-hash lines (first locations)
                                              (fetch-instructions (first locations) lines))
                     lines (rest locations))])))
    (backwards-fill-locations filled-hash lines unfilled-locations)))

(define (iteratively-backfill filled-hash lines)
  (local ((define (iteratively-backfill filled-hash lines previous-size)
            (let* ([unfilled (get-all-unfilled lines filled-hash)])
              (cond
                [(= 0 (length unfilled)) filled-hash]
                [(= (length unfilled) previous-size) filled-hash]
                [else (iteratively-backfill (backwards-fill filled-hash lines unfilled) lines
                                            (length unfilled))]))))
    (iteratively-backfill filled-hash lines 100)))

(define full-hash (iteratively-backfill filled-hash lines))

(define full-hash (backwards-fill filled-hash lines (get-all-unfilled lines filled-hash)))
(define full-hash2 (backwards-fill full-hash lines (get-all-unfilled lines full-hash)))

;; (define answer
;;   (let ([full-hash (backwards-fill filled-hash lines (get-all-unfilled lines filled-hash))])
;;     ((hash-ref full-hash "X") full-hash)))
;; Gets caught up in a loop....
;; I.e. there are some locations that cannot have definite locations
;; The challenge is then to find paths from X that avoid those locations, as there are
;; multiple paths possible.
