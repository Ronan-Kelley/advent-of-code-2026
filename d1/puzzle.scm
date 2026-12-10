#!/usr/bin/guile -s
; !#

(use-modules (ice-9 rdelim)
             (ice-9 hash-table)
             (oop goops))

(define in-file (open-input-file "./input.txt"))
(define histogram (make-hash-table))

; increment a value in a hash set
(define (hash-incr! hash val)
  (hash-set! hash val (+ 1 (hash-ref hash val 0))))

; debug print
(hash-for-each-handle (lambda (x) (display x) (newline)) histogram)

; recursive solution to reading file line-by-line, calling func on every line
(define (m-read-lines inp func)
  ; read the current line
  (let ((line (read-line inp)))
    ; if the current line isn't EOF, call func with it and recurse
    (when (not (eof-object? line))
      (func line)
      (m-read-lines inp func))))

(define (print-n lst n)
  (when (> n 0)
    (display (car lst))
    (newline)
    (print-n (cdr lst) (- n 1))))

(define (sum-n lst n)
  (if (> n 0)
    (*
      (car (car lst))           ; add first element
      (sum-n (cdr lst) (- n 1))); to recursion result
    1))

(define (main)
  ; reset defines. Could just make them lets, I guess.
  (seek in-file 0 SEEK_SET)
  (hash-clear! histogram)
  (m-read-lines in-file (lambda (line)
                          ; parse the number; if it's invalid, it will be #f. All other values are truthy.
                          (let ((num (string->number line)))
                            (when num (hash-incr! histogram num)))))
  (let ((vals (hash-map->list cons histogram)))
    (let ((sorted (stable-sort vals (lambda (l r) (> (cdr l) (cdr r))))))
      (display (sum-n sorted 3))
      (newline)
      (print-n (reverse sorted) 5)
      (newline)
      (display (sum-n (reverse sorted) 3)))))

; note that this gives a correct answer, but not THE correct answer - that is because
; there are 2 IDs that appear twice and 2 IDs that appear once. My sort happens to put
; a different n=2 ID into the third-from-last slot than the puzzle wants, and so it
; doesn't like the input.
(main)

(close-port in-file)
