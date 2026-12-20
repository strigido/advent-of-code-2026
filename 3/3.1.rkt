#lang racket

#|
TASK:
(PART 1)
Count how many squares with trees on the four corner tiles the map contains.
Tiles with trees are marked with `#`, empty tiles are represented with `.`.
|#


; LOAD THE MAP INTO A 1-D VECTOR

(define map-lines (file->lines "input"))

(define map-vector
  (list->vector
   (append*
    (for/list
        ([line map-lines])
      (map (lambda (char)
             (case char
               [(#\#) 'tree]
               [(#\.) 'empty]))
           (string->list line))))))

(define row-count (length map-lines))
(define col-count (string-length (list-ref map-lines 0)))

(define (rowcol->idx row-idx col-idx)
  (+ col-idx (* row-idx row-count)))

(define (grid-ref vec row-idx col-idx)
  (vector-ref vec (rowcol->idx row-idx col-idx)))


; COUNT THE SQUARES WITH TREES IN THE CORNERS

(define (is-valid-square? row-idx col-idx size)
  (define offset (sub1 size))
  (and
   (equal? 'tree (grid-ref map-vector row-idx col-idx))
   (equal? 'tree (grid-ref map-vector (+ row-idx offset) col-idx))
   (equal? 'tree (grid-ref map-vector row-idx (+ col-idx offset)))
   (equal? 'tree (grid-ref map-vector (+ row-idx offset) (+ col-idx offset)))))

(define square-count
  (for/fold ([count 0]) ([row-idx row-count])
    (+ count
       (for/fold ([count 0]) ([col-idx col-count])
         ; looping through each tile
         (+ count
            (for/fold ([count 0])
                      ([size (in-range
                              2
                              (add1
                               (min
                                (- row-count row-idx)
                                (- col-count col-idx))))])
              (+ count
                 (if (is-valid-square? row-idx col-idx size)
                     1
                     0))))))))


; PRINT THE RESULT

(displayln "PART 1:")

(printf "The map contains ~a squares.~n" square-count)
