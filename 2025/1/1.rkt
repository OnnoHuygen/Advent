#lang racket

(define testlines (file->lines "test_input"))
(define lines (file->lines "input"))

(define (process-instruction instruction base)
  (let* ([charlist (string->list instruction)]
         [right-or-left (first charlist)]
         [amount (string->number (list->string (rest charlist)))])
    (local ((define (process-instruction base amount operation)
              (modulo (operation base amount) 100)))
      (cond
        [(char=? right-or-left #\R) (process-instruction base amount +)]
        [else ;(char=? right-or-left #\L)
         (process-instruction base amount -)]))))

(define (process-and-count instructions base)
  (cond
    [(empty? instructions) 0]
    [else (let ([new-base (process-instruction (first instructions) base)])
            (cond
              [(= 0 new-base) (+ 1 (process-and-count (rest instructions) new-base))]
              [else (process-and-count (rest instructions) new-base)]))]))

(define testanswer (process-and-count testlines 50))
(define answer1 (process-and-count lines 50))

;; Second part
(define (process-instruction2 instruction base)
  (let* ([charlist (string->list instruction)]
         [right-or-left (first charlist)]
         [amount (string->number (list->string (rest charlist)))])
    (cond
      [(char=? right-or-left #\R) (+ base amount)]
      [else ;(char=? right-or-left #\L)
       (- base amount)])))

(define (process-and-count2 instructions base)
  (cond
    [(empty? instructions) 0]
    [else (let ([new-base (process-instruction2 (first instructions) base)])
            (cond
              [(= 0 new-base) (+ 1 (process-and-count2 (rest instructions) new-base))]
              [(and (< new-base 0)
                    (not (= base 0)))
               (+ 1 (abs (quotient new-base 100)) (process-and-count2 (rest instructions) (modulo new-base 100)))]
              [(< new-base 0) ; but also came from 0
               (+ (abs (quotient new-base 100)) (process-and-count2 (rest instructions) (modulo new-base 100)))]
              [else (+ (quotient new-base 100) (process-and-count2 (rest instructions) (modulo new-base 100)))]))]))

(define testanswer (process-and-count2 testlines))
(define answer (process-and-count2 lines))
