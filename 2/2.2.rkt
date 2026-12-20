#lang racket

#|
TASK:
(PART 2)
Rearrange the program's instructions to maximise the distance moved.
The waypoints appear in a repeating pattern of roygbvroygbv...
The program tells it which waypoint it should move to next.
|#


; CALCULATE THE MAX POSSIBLE DISTANCE

(define program
  (string-trim (file->string "input")))

(define (count-item lst item)
  (for/fold ([count 0]) ([x lst])
    (if (equal? x item)
        (+ count 1)
        count)))

(define (calculate-max-possible-distance program
                                         [color-index 0]
                                         [offset 0])
  (define optimal-order "rvbgyo")
  (define n (string-length optimal-order))
  (if (= color-index n)
      0
      (let* ([color (string-ref optimal-order color-index)]
             [color-count (count-item program color)])
        (+ (* color-count n)
           (if (positive? color-count)
               offset
               0)
           (calculate-max-possible-distance program
                                            (add1 color-index)
                                            (if (positive? color-count)
                                                -1
                                                (sub1 offset)))))))

(define maximum-possible-distance
  (calculate-max-possible-distance program))


; PRINT THE RESULT

(displayln "PART 2:")

(printf "The maximum possible distance is ~a.~n" maximum-possible-distance)
