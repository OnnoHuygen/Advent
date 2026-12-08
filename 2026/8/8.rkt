#lang racket

(define testlines (file->lines "test_input"))
(define lines (file->lines "input"))

(define (to-nth alist N)
            (cond
              [(= 1 N) alist]
              [else (to-nth (rest alist) (- N 1))]))
          (define (first-n alist N)
            (cond
              [(= 0 N) empty]
              [else (cons (first alist) (first-n (rest alist) (- N 1)))]))

(define (extend-until seed start len)
  (local ((define (extend pw N)
            (append pw (reverse (first-n (to-nth pw N) N))))
          (define (extend-until pw start len N)
            (cond
              [(>= (length pw) (+ start len)) pw]
              [else (extend-until (extend pw N) start len (+ N 1))])))
    (extend-until (string->list seed) start len 1)))

(define (get-pw password start len)
  (foldr string-append "" (map string (first-n (to-nth password start) len))))

(define answer
  (let ([seed (first (rest (string-split (first lines) ": ")))]
        [start (string->number (first (rest (string-split (first (rest lines)) ": "))))]
        [len (string->number (first (rest (string-split (first (rest (rest lines))) ": "))))])
    (get-pw (extend-until seed start len) start len)))

;; ---------- Part two ---------
;; hmmmm of course, this is not going to work using the above method

(define seed (string->list (first (rest (string-split (first lines) ": ")))))
(define start (+ 100000000000000 (string->number (first (rest (string-split (first (rest lines)) ": "))))))
(define len (string->number (first (rest (string-split (first (rest (rest lines))) ": ")))))

;; get N using N(N+1)/2 = start
(define N (ceiling (+ (/ -1 2) (sqrt (+ (/ 1 4) (* 2 start))))))

(define (get-N index seed-len) ; start of block
  (cond
    [(< index seed-len) 0]
    [else (inexact->exact (ceiling (+ (/ -1 2) (sqrt (- (/ 1 4) (* 2 (- seed-len index)))))))]))
          (define (get-rest index N seed-len)
            (cond
              [(< N 1) index]
              [else (- index (+ seed-len (/ (* (- N 1) N) 2)))]))

(define (refer-index index N rst)
  (+ N (- N rst)))

;; ;; Idea: it should be relatively easy to refer a digit index back to a previous index
;; ;; Then we do this recursively until the index <= the seed length, so we can get the nr
(define (back-ref digit-index seed-len)
  (local (;; N gives the number of time the pw must have been extended to have a pw
          ;; long enough to contain digit-index.
          (define (get-N index seed-len) ; start of block
            (cond
              [(<= index seed-len) 0]
              [else (inexact->exact (ceiling (+ (/ -1 2) (sqrt (- (/ 1 4) (* 2 (- seed-len index)))))))]))
          (define (get-rest index N seed-len)
            (cond
              [(or (<= index seed-len)
                   (< N 1)) (* -1 index)]
              [else (- index (+ seed-len (/ (* (- N 1) N) 2)))]))
          (define (refer-index index N rst)
            (+ N (- N rst)))) ;; this is in fact just -rst, so the refer index is just -rst?
    (let*
        ([N (get-N digit-index seed-len)]
         [rst (get-rest digit-index N seed-len)])
      (refer-index digit-index N rst))))

(define (nth alist N)
  (cond
    [(= N 1) (first alist)]
    [else (nth (rest alist) (- N 1))]))

(define (get-token index seed)
  (cond
    [(<= index (length seed)) (nth seed index)]
    [else (get-token (back-ref index (length seed)) seed)]))

(define answer2 (foldr string-append "" (map string (map (lambda (el) (get-token el seed)) (range start (+ start len))))))
