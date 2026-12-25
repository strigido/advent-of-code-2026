#lang racket

#|
TASK:
(PART 2)
There are 6 types of buttons:
- [A] appends the digit A to the number
- [*A] multiplies the number by A
- [/A] divides the number by A, rounding down
- [A->B] replaces all digits A with B
- [oct] converts the number into its octal representation and treats it
        as a decimal number (e.g. 123 becomes 173).
- [bksp] removes the rightmost digit of the number
Figure out the sum of every number reachable with any number of button
 presses. The display can only handle 4-digit numbers (stop at any
 5-digit number).
|#


; DEFINE BUTTON FUNCTIONS AND FUNCTION FACTORIES

(define (button-append digit)
  (lambda (n)
    (if (< n 1000)
        (+ (* 10 n) digit)
        n)))

(define (button-multiply multiplier)
  (lambda (n)
    (if (< (* n multiplier) 10000)
        (* n multiplier)
        n)))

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
  (if (< n 4096) ; 4096 is 10000 in octal
      (string->number (number->string n 8) 10)
      n))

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

(define reachable-numbers (mutable-seteqv))

(define (explore-reachable-numbers! [n 0])
  (unless (set-member? reachable-numbers n)
    (set-add! reachable-numbers n)
    (for ([button-func (in-list button-functions)])
      (explore-reachable-numbers! (button-func n)))
    ))

(explore-reachable-numbers!)

(define sum-of-reachable-numbers
  (for/sum ([x (in-set reachable-numbers)]) x))


; PRINT THE RESULT

(displayln "PART 2:")

(printf "Available buttons: ~a~n" input-text)
(printf "There are ~a numbers with at most 4 digits reachable with these button presses.~n"
        (set-count reachable-numbers))
(printf "The sum of these numbers is ~a.~n" sum-of-reachable-numbers)
