#lang racket

(define testlines (string-split (first (file->lines "test_input")) " "))
(define lines (string-split (first (file->lines "input")) " "))

;; many ugly data conversions in this exercise..

;; get the octal rep of a nr.
;; just doing this the naive way.
(define (octal nr)
  (local ((define (octal nr power)
            (let ([base (expt 8 power)])
              (cond
                ;[(= 0 nr)]
                [(and (< nr 8)
                      (= power 0)) (list nr)]
                [(>= (/ nr base) 8)
                 (octal nr (+ power 1))]
                [(< (/ nr base) 1)
                 (cons 0 (octal nr (- power 1)))]
                [else (let ([digit (quotient nr base)])
                        (cons digit (octal (- nr (* digit base)) (- power 1))))]))))
    (cond
      [(= 0 nr) (list 0)]
      [else (octal nr 1)])))

;; convert to nr
(define (list-of-digits->nr lod)
  (foldl (lambda (e1 e2)
           (+ (* 10 e2) e1))
         0 lod))

;; very ugly
(define (nr->lod nr)
  (map string->number (map string (string->list (number->string nr)))))

;; replace elements in lists
(define (replace alist e1 e2)
  (cond
    [(empty? alist) empty]
    [(= (first alist) e1) (cons e2 (replace (rest alist) e1 e2))]
    [else (cons (first alist) (replace (rest alist) e1 e2))]))

;; current-nr: list of digits
(define (press-button current-nr button)
  (cond
    [(regexp-match? (regexp "^\\[[0-9]\\]$") button)
     (append current-nr (list (string->number (string (first (rest (string->list button)))))))]
    [(regexp-match? (regexp "^\\[\\*[0-9]\\]$") button)
     (nr->lod (* (string->number (string (first (rest (rest (string->list button))))))
                 (list-of-digits->nr current-nr)))]
    [(regexp-match? (regexp "^\\[/[0-9]\\]$") button)
     (nr->lod (quotient (list-of-digits->nr current-nr)
                        (string->number (string (first (rest (rest (string->list button))))))))]
    [(regexp-match? (regexp "^\\[[0-9]->[0-9]\\]$") button)
     (let* ([buttonlist (string->list button)]
            [n1 (string->number (string (first (rest buttonlist))))]
            [n2 (string->number (string (first (rest (rest (rest (rest buttonlist)))))))])
       (replace current-nr n1 n2))]
    [(regexp-match? (regexp "^\\[oct\\]$") button)
     (octal (list-of-digits->nr current-nr))]
    [(regexp-match? (regexp "^\\[bksp\\]$") button)
     (cond
       [(= (length current-nr) 1) (list 0)]
       [else (reverse (rest (reverse current-nr)))])]))

(define (all-numbers nr-button-presses list-of-buttons)
  (local ((define (add-button list-of-buttons current-number);; list of new numbers after buttons were pressed
            (cond
              [(empty? list-of-buttons) empty]
              [else (cons (press-button current-number (first list-of-buttons))
                          (add-button (rest list-of-buttons) current-number))]))
          (define (all-numbers nr-button-presses list-of-buttons list-of-results)
            (cond
              [(= 0 nr-button-presses) list-of-results]
              [else (all-numbers (- nr-button-presses 1) list-of-buttons
                                 (foldr append empty (map (lambda (el) (add-button list-of-buttons el))
                                                          list-of-results)))]))
          (define (results->hash resultlist resulthash)
            (cond
              [(empty? resultlist) resulthash]
              [else (results->hash (rest resultlist)
                                   (hash-set resulthash (list-of-digits->nr (first resultlist))
                                             (+ (hash-ref resulthash (list-of-digits->nr (first resultlist)) 0) 1)))])))
    (results->hash (all-numbers nr-button-presses list-of-buttons (list (list 0))) (make-immutable-hash))))

(define testanswer (foldr + 0 (hash-keys (all-numbers 3 testlines))))
(define answer (foldr + 0 (hash-keys (all-numbers 3 lines))))

;; -------------- Part two -------------
(define (all-possible-numbers list-of-buttons)
  (local ((define (add-button list-of-buttons current-number);; Now need to do nothing if the resulting number > 4 digits.
            (cond
              [(empty? list-of-buttons) empty]
              [else (let ([newnr (press-button current-number (first list-of-buttons))])
                      (cond
                        [(> (length newnr) 4) (add-button (rest list-of-buttons) current-number)]
                        [else (cons newnr
                                    (add-button (rest list-of-buttons) current-number))]))]))
          (define (filter-new-numbers new-numbers resulthash)
            (filter (lambda (el) (not (hash-has-key? resulthash (list-of-digits->nr el))))
                    new-numbers))
          (define (add-to-hash new-numbers resulthash)
            (cond
              [(empty? new-numbers) resulthash]
              [else (add-to-hash (rest new-numbers) (hash-set resulthash (list-of-digits->nr (first new-numbers)) 1))]))
          (define (all-possible-numbers list-of-buttons resulthash new-numbers)
            (cond
              [(empty? new-numbers) resulthash]
              [else (let ([new-nrs (filter-new-numbers (foldr append empty (map (lambda (el) (add-button list-of-buttons el))
                                                                               new-numbers)) resulthash)])
                      (all-possible-numbers
                       list-of-buttons
                       (add-to-hash new-nrs resulthash)
                       new-nrs))])))
    (all-possible-numbers list-of-buttons (make-immutable-hash) (list (list 0)))))

(define testanswer (foldr + 0 (hash-keys (all-possible-numbers testlines))))
(define answer (foldr + 0 (hash-keys (all-possible-numbers lines))))
