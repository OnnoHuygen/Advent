#lang racket

(define testlines (file->lines "test_input"))
(define lines (file->lines "input"))

;; do this without brute forcing.

;; general idea:
;; We check this by constructing tokens that we repeat
;; The token sizes can only be of length equal to factors of lengths that are contained in the range.
;; Additionally, these factors have to be repeated at least once.

;; E.g. tokens of 1 are possible if the range contains numbers of at least 2 digits.
;; Tokens of size 2 are possible only if the range contains numbers of at least 4 digits and their number of digits is divisible by 2
;; Tokens of size 3 are only possible if the range contains numbers of at least 6 digits and their number of digits is divisible by 3
;; etc. (token sizes can be non-prime)

;; (define (factorize n)
;;   (local ((define (fact n acc)
;;             (cond
;;               [(> acc (sqrt n)) (list n)]
;;               [(= 0 (modulo n acc)) (cons acc (fact (/ n acc) acc))]
;;               [else (fact n (+ acc 2))])))
;;     (cond
;;       [(<= n 2) (list n)]
;;       [(even? n) (cons 2 (factorize (/ n 2)))]
;;       [else (fact n 3)])))

;; ;; unique-union-of-sorted-lists: union of unique elements of two sorted lists.
;; (define (unique-union-of-sorted-lists l1 l2)
;;   (local ((define (uuosl l1 l2 acc)
;;             (cond
;;               [(and (empty? l1) (empty? l2)) (reverse acc)]
;;               [(and (empty? l1) (= (first l2) (first acc)))
;;                (uuosl l1 (rest l2) acc)]
;;               [(empty? l1) (uuosl l1 (rest l2) (cons (first l2) acc))]
;;               [(and (empty? l2) (= (first l1) (first acc)))
;;                (uuosl (rest l1) l2 acc)]
;;               [(empty? l2) (]
;;               [(= (first acc) (first l1)) (]

(define (possible-tokene-lengths mn mx)
  (let* ([minsize (length (string->list (number->string mn)))]
         [maxsize (length (string->list (number->string mx)))])
    (local ((define (check-token-length size-range tokenlength)
              (cond
                [(empty? size-range) false]
                [(]
            (define (possible-token-lengths minsize maxsize size)
              (cond
                [(> size (/ maxsize 2)) empty]
                []
