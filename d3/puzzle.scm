#!/usr/bin/guile -s
; !#

(use-modules (ice-9 rdelim))

; get input as 2d vector
(define* (get-input #:optional (fname "input.txt"))
  (let ((in-file (open-input-file fname)))
    (define (read-lines)
      (let ((line (read-line in-file)))
        (if (not (eof-object? line))
          (append! (list (list->vector (string->list line))) (read-lines))
          '())))
    (list->vector (read-lines))))

; get a character at an x/y pos in a vector
(define (get-char-at inp-vec x y)
  (vector-ref (vector-ref inp-vec y) x))

; check if a square of size <size> exists with a top-left corner of (x-offset, y-offset)
; does no error checking. Returns 1 if there's a square, 0 otherwise
(define (square inp-vec size x-offset y-offset)
  (let* ((size (- size 1))
         (chars (list
                 (get-char-at inp-vec x-offset y-offset)
                 (get-char-at inp-vec (+ x-offset size) y-offset)
                 (get-char-at inp-vec x-offset (+ y-offset size))
                 (get-char-at inp-vec (+ x-offset size) (+ y-offset size)))))
    (if (and (char=? (car chars) #\#) (apply char=? chars)) 1 0)))

; #...# .#... ..#.. ...#. #...#
; ..... ....# ..... #.... .....
; ..... ..... #...# ..... .....
; ..... #.... ..... ....# .....
; #...# ...#. ..#.. .#... #...#

; #....# .#.... ..#... ...#.. ....#. #....#
; ...... .....# ...... ...... #..... ......
; ...... ...... .....# #..... ...... ......
; ...... ...... #..... .....# ...... ......
; ...... #..... ...... ...... .....# ......
; #....# ....#. ...#.. ..#... .#.... #....#

(define (rotated-square inp-vec size x-offset y-offset)
  (define (rotate by-amount)
    (if (= by-amount (- size 1))
      0
      (let* ((size (- size 1))
             (chars (list
                     (get-char-at inp-vec (+ x-offset by-amount) y-offset)                  ; top left
                     (get-char-at inp-vec (+ x-offset size) (+ y-offset by-amount))         ; top right
                     (get-char-at inp-vec (- (+ x-offset size) by-amount) (+ y-offset size)); bottom right
                     (get-char-at inp-vec x-offset (- (+ y-offset size) by-amount))         ; bottom left
                     ))
            (score (if (and (char=? (car chars) #\#) (apply char=? chars)) 1 0)))
        (+ score (rotate (+ 1 by-amount))))))
  (rotate 0))

; get the number of squares in an input
; inp-vec: 2d (square) vector
; square-check: func to check if there exists a square of length `size` with a corner at (x-offset, y-offset)
(define (count-squares inp-vec square-check)
  ; recurse over a square, checking for squares of size n on every possible offset
  (define (loop size x-offset y-offset)
    (cond 
      ((< size 2)
       0) ; base case - nothing to do with a size of 0
      ((> (+ size y-offset) (vector-length inp-vec))
       (loop (- size 1) 0 0)) ; if we're out of space with this size, go to one lower
      ((> (+ size x-offset) (vector-length inp-vec))
       (loop size 0 (+ 1 y-offset))) ; we're out of space on the x; go down one on y
      (else (begin
              ; (when (square? inp-vec size x-offset y-offset) (format #t "square found of size ~a at (~a, ~a)\n" size x-offset y-offset))
              (+ (square-check inp-vec size x-offset y-offset) (loop size (+ 1 x-offset) y-offset))))))
  (loop (vector-length inp-vec) 0 0))

(format #t "part 1 answer: ~a\n" (count-squares (get-input) square))
(format #t "part 2 answer: ~a\n" (count-squares (get-input) rotated-square))
