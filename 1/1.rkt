#lang racket

; TASK:
; (PART 1)
; Multiply the three most common IDs in the list.
; (PART 2)
; Multiply the three least common IDs in the list.


; SORT IDS BY FREQUENCY

(define file-lines
  (filter non-empty-string?
    (file->lines "input")))

(define ids
  (map string->number file-lines))

(define frequencies
  (for/fold ([counts (hash)]) ([item (in-list ids)])
    (hash-update counts item add1 0)))

(define unique-ids
  (hash-keys frequencies))

(define (get-frequency id)
  (hash-ref frequencies id))

(define unique-ids-sorted-by-frequency
  (sort unique-ids > #:key get-frequency))

; MULTIPLY THE THREE MOST COMMON IDS

(define x1 (first unique-ids-sorted-by-frequency))
(define x2 (second unique-ids-sorted-by-frequency))
(define x3 (third unique-ids-sorted-by-frequency))
(define product-of-most-common-ids (* x1 x2 x3))

; MULTIPLY THE THREE LEAST COMMON IDS

(define (nth-to-last lst n)
  (list-ref lst (- (length lst) n)))

(define (second-to-last lst) (nth-to-last lst 2))
(define (third-to-last lst) (nth-to-last lst 3))

(define x-1 (last unique-ids-sorted-by-frequency))
(define x-2 (second-to-last unique-ids-sorted-by-frequency))
(define x-3 (third-to-last unique-ids-sorted-by-frequency))
(define product-of-least-common-ids (* x-1 x-2 x-3))


; PRINT THE RESULTS

(displayln "PART 1:")

(display "The three most common IDs are ")
(printf "~a (~a×), ~a (~a×), and ~a (~a×).~n"
 x1 (get-frequency x1) x2 (get-frequency x2) x3 (get-frequency x3))

(printf "Their product is ~a.~n" product-of-most-common-ids)

(displayln "PART 2:")

(display "The three least common IDs are ")
(printf "~a (~a×), ~a (~a×), and ~a (~a×).~n"
 x-1 (get-frequency x-1) x-2 (get-frequency x-2) x-3 (get-frequency x-3))

(printf "Their product is ~a.~n" product-of-least-common-ids)
