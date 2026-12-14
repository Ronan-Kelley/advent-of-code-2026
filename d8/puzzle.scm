#!/usr/bin/guile -s
; !#

(define (get-passcode seed start len)
  (define (loop cur step)
    (let* ((new-start (substring cur 1))
           (new-reverse (string-reverse (substring cur 0 step)))
           (new (string-append/shared new-start new-reverse)))
      ; (format #t "step ~a: (~a + ~a) = ~a\n" step new-start new-reverse new)
      (if (>= (string-length cur) (+ start len step))
        new ; we're done
        (loop new (+ 1 step)))))
  (substring (loop seed 1) (- start 2) (- (+ start len) 2)))

(format #t "part 1: ~a\n" (get-passcode "mrsnwqfb" 1631 16))
; windowing isn't enough - probably need to predict the pattern to have any hope of actually calculating this.
(format #t "part 2: ~a\n" (get-passcode "mrsnwqfb" (+ 100000000000000 1631) 16))
