#!/usr/bin/racket
#lang racket

;; imports as string, so need to change to number
(define testlines (map string->number (file->lines "test_input")))
(define lines (map string->number (file->lines "input")))

;; count IDs and put counts in hash
(define (list-to-count alist)
  (local ((define (list-to-count alist cnt)
            (cond
              [(empty? alist) cnt]
              [else (list-to-count
                     (rest alist)
                     (hash-set cnt (first alist) (+ (hash-ref cnt (first alist) 0) 1)))])))
    (list-to-count alist (make-immutable-hash))))

;; get list of sorted keys by their values from a hash
(define (quicksort-keys-by-values cnt [order <])
  (local ((define (quicksort-list-by-hash alist cnt order)
            (cond
              [(empty? alist) alist]
              [else (let* [(piv (first alist))
                           (alist (rest alist))
                           (pivval (hash-ref cnt piv))]
                      (append (quicksort-list-by-hash
                               (filter (lambda (el) (order (hash-ref cnt el) pivval)) alist) cnt order)
                              (list piv)
                              (quicksort-list-by-hash
                               (filter (lambda (el) (not (order (hash-ref cnt el) pivval))) alist) cnt order)))])))
    (quicksort-list-by-hash (hash-keys cnt) cnt order)))

(define (first-n alist n)
  (cond
    [(= 0 n) empty]
    [else (cons (first alist) (first-n (rest alist) (- n 1)))]))

(define testanswer (foldl * 1 (first-n (quicksort-list-by-hash (list-to-count testlines) >) 3)))
(define answer (foldl * 1 (first-n (quicksort-list-by-hash (list-to-count lines) >) 3)))


;; ----------- part two -------------
;; glad I added the order abstraction in my quicksort
(define testanswer2 (foldl * 1 (first-n (quicksort-list-by-hash (list-to-count testlines) <) 3)))
(define answer2 (foldl * 1 (first-n (quicksort-list-by-hash (list-to-count lines) <) 3)))
