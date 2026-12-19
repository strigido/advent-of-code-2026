#lang racket

#|
TASK:
(PART 1)
Find out how far the robot will travel.
The waypoints appear in a repeating pattern of roygbvroygbv...
The program tells it which waypoint it should move to next.
|#


; CALCULATE THE TOTAL DISTANCE TRAVELED

(define program
  (string-trim (file->string "input")))

(define waypoint-to-index
  (for/hash ([waypoint "roygbv"] [i (in-naturals)])
    (values waypoint i)))

(define (distance-to-move curr-position next-waypoint)
  (define result
    (modulo (+ (- (hash-ref waypoint-to-index next-waypoint) (modulo curr-position 6)) 6) 6))
  (if (= result 0) 6 result))

(define total-distance-traveled
  (for/fold ([position 0]) ([next-waypoint program])
    (+ position (distance-to-move position next-waypoint))))


; PRINT THE RESULT

(displayln "PART 1:")

(printf "The total distance traveled is ~a.~n" total-distance-traveled)
