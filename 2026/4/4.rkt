#lang racket

(define testlines (file->lines "test_input"))
(define lines (file->lines "input"))

(define (first-n alist n)
  (cond
    [(or (empty? alist)
         (= 0 n)) empty]
    [else (cons (first alist) (first-n (rest alist) (- n 1)))]))

(define (list-after alist n)
  (cond
    [(or (empty? alist)
         (= 0 n)) alist]
    [else (list-after (rest alist) (- n 1))]))

(define (cut-chunks alist size)
  (cond
    [(empty? alist) empty]
    [else (cons (first-n alist size)
                (cut-chunks (list-after alist size) size))]))

(define (smallest-instruction blist)
  (local ((define (check ilist blist)
            (cond
              [(empty? blist) true]
              [(and (not (char=? (first ilist) #\?))
                    (not (char=? (first blist) #\?))
                    (not (char=? (first ilist) (first blist)))) false]
              [else (check (rest ilist) (rest blist))]))
          (define (merge ilist blist)
            (cond
              [(empty? blist) ilist]
              [(not (char=? (first blist) #\?))
               (cons (first blist) (merge (rest ilist) (rest blist)))]
              [else (cons (first ilist) (merge (rest ilist) (rest blist)))]))
          (define (check-barcode blistlist ilist)
            (cond
              [(empty? blistlist) true]
              [(check ilist (first blistlist))
               (check-barcode (rest blistlist)
                              (merge ilist (first blistlist)))]
              [else false]))
          (define (smallest-instruction blist size)
            (cond
              [(= size (length blist)) (length blist)]
              [else
               (let* ([cut-barcode (cut-chunks blist size)]
                      [ilist (first cut-barcode)]
                      [blistlist (rest cut-barcode)])
                 (cond
                   [(check-barcode blistlist ilist) size]
                   [else (smallest-instruction blist (+ size 1))]))])))
    (smallest-instruction (string->list blist) 1)))

(define answer (foldl + 0 (map smallest-instruction lines)))

;; -------------- Part two ----------
(define answer2 (smallest-instruction (foldr string-append "" lines)))
