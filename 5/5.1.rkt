#lang racket

#|
TASK:
(PART 1)
There are 6 types of buttons:
- [A] appends the digit A to the number
- [*A] multiplies the number by A
- [/A] divides the number by A, rounding down
- [A->B] replaces all digits A with B
- [oct] converts the number into its octal representation and treats it
        as a decimal number (e.g. 123 becomes 173).
- [bksp] removes the rightmost digit of the number
Figure out the sum of every number reachable with at most 3 button presses.
|#


; DEFINE BUTTON FUNCTIONS AND FUNCTION FACTORIES

(define (button-append digit)
  (lambda (n) (+ (* 10 n) digit)))

(define (button-multiply multiplier)
  (lambda (n) (* n multiplier)))

(define (button-divide divisor)
  (lambda (n) (quotient n divisor)))

(define (button-replace from-digit to-digit)
  ;) I wanted to do it with recursion
  (define (recursive-replace-digits n [first-call #t])
    (if (= n 0)
        (if (and first-call (= from-digit 0))
            to-digit
            0)
        (let ([least-significant-digit (modulo n 10)]
              [other-digits (quotient n 10)])
          (+ (* 10 (recursive-replace-digits other-digits #f))
             (if (= least-significant-digit from-digit)
                 to-digit
                 least-significant-digit)))))
  recursive-replace-digits)

(define (button-oct n)
  (string->number (number->string n 8) 10))

(define (button-bksp n)
  (quotient n 10))


; LOAD AND PARSE THE INPUT

(define input-text
  (string-trim (file->string "input")))

(define button-texts (string-split input-text))

(define button-functions
  (for/list ([text button-texts])
    (cond
      [(regexp-match-exact? #rx"\\[[0-9]\\]" text)
       (button-append (string->number (substring text 1 2)))]
      
      [(regexp-match-exact? #rx"\\[\\*[0-9]\\]" text)
       (button-multiply (string->number (substring text 2 3)))]
      
      [(regexp-match-exact? #rx"\\[/[0-9]\\]" text)
       (button-divide (string->number (substring text 2 3)))]
      
      [(regexp-match-exact? #rx"\\[[0-9]->[0-9]\\]" text)
       (button-replace
        (string->number (substring text 1 2))
        (string->number (substring text 4 5)))]
      
      [(equal? "[oct]" text) button-oct]
      
      [(equal? "[bksp]" text) button-bksp]
      
      [else -1])))


; FIND ALL REACHABLE NUMBERS AND CALCULATE SUM

(define (explore-reachable-numbers max-presses [presses 0] [n 0])
  (if (= presses max-presses)
      (set n)
      (set-union
       (set n) ; current value of n
       ; all other values you can get from n by pressing more buttons:
       (for/fold
        ([derivable-nums (set)])
        ([button-func (in-list button-functions)])
         (set-union derivable-nums
                    (explore-reachable-numbers
                     max-presses
                     (add1 presses)
                     (button-func n)))))))

(define reachable-numbers
  (explore-reachable-numbers 3))

(define sum-of-reachable-numbers
  (for/sum ([x (in-set reachable-numbers)]) x))


; PRINT THE RESULT

(displayln "PART 1:")

(printf "Available buttons: ~a~n" input-text)
(printf "There are ~a numbers reachable with at most 3 of these button presses: ~a.~n"
        (set-count reachable-numbers)
        (string-join
         (map (lambda (x) (number->string x))
              (sort (set->list reachable-numbers) <))
         ", "))
(printf "The sum of these numbers is ~a.~n" sum-of-reachable-numbers)
