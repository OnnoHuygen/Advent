#lang racket

;; imports as string, so need to change to number
(define testlines (map string->number (file->lines "test_input")))
(define lines (map string->number (file->lines "input")))

