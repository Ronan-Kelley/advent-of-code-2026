#!/usr/bin/guile -s
; !#

(use-modules (ice-9 string-fun)
             (ice-9 rdelim)
             (ice-9 hash-table))

; process an input file and run proc on every line
(define (process-file fname proc)
  (let ((in-file (open-input-file fname))
        (total 0))
    (define (read-lines)
      (let ((line (read-line in-file)))
        (when (not (eof-object? line))
          (proc line)
          (read-lines))))
    (read-lines)
    (close-port in-file)
    total))

; convert a numeric character directly to that number
(define (char->number chr)
  (- (char->integer chr) 48))

; convert a string representing buttons into tokens
; I.E. "[9][oct][1->9]" -> (('append 9) ('oct) ('convert 1 9))
(define (buttons-tokenize buttons)
  (let ((char-lists (map
                      (lambda (x) (string->list x))
                      (string-tokenize
                        buttons
                        (string->char-set "0123456789*/->octbksp")))))
    (define (loop cur next)
      (when (not (nil? cur))
        (append
          (cond
            ; tokenize [A]
            ((= 1 (length cur))
             (list (list 'append (char->number (car cur)))))
            ; tokenize [*A]
            ((char=? (car cur) #\*)
             (list (list 'multiply (char->number (list-ref cur 1)))))
            ; tokenize [/A]
            ((char=? (car cur) #\/)
             (list (list 'divide (char->number (list-ref cur 1)))))
            ; tokenize [A->B]
            ((char=? (list-ref cur 1) #\-)
             (list (list 'convert
                         (char->number (car cur))
                         (char->number (list-ref cur 3)))))
            ; tokenize [oct]
            ((= 3 (length cur))
             (list (list 'oct)))
            ; tokenize [bksp]
            ((= 4 (length cur))
             (list (list 'bksp))))
          (if (not (nil? next))
            (loop (car next) (cdr next))
            '()))))
    (loop (car char-lists) (cdr char-lists))))

; (buttons-tokenize "[9][*9][/9][1->2][oct][bksp]")

; interpret a string of buttons and return the final value
(define (buttons-interpret tokens)
  (let ((val 0))
    (define (loop cur-token incoming-tokens)
      (let ((op (car cur-token))
            (args (cdr cur-token)))
        (cond
          ; handle [A]
          ((eq? op 'append)
           (set! val (+ (* 10 val) (car args))))
          ; handle [*A]
          ((eq? op 'multiply)
           (set! val (* val (car args))))
          ; handle [/A]
          ((eq? op 'divide)
           (set! val (quotient val (car args))))
          ; handle [A->B]
          ((eq? op 'convert)
           (set! val (string->number
                       (string-replace-substring
                         (number->string val)
                         (number->string (car args))
                         (number->string (list-ref args 1))))))
          ; handle [oct]
          ((eq? op 'oct)
           (set! val (string->number (number->string val 8))))
          ; handle bksp
          ((eq? op 'bksp)
           (set! val (quotient val 10)))
        )
        (when (not (nil? incoming-tokens))
          (loop (car incoming-tokens) (cdr incoming-tokens)))))
    (loop (car tokens) (cdr tokens))
    val))

; generate a list of all possible permutations of len buttons
(define (generate-permutations)
  (let ((all-possible-ops '(append multiply divide convert oct bksp))
        (all-possible-numbers '(1 2 3 4 5 6 7 8 9))
        (all-permutations (list '() '() '())))
    ; recursive func to actually generate all permutations
    (define (generate base possible-ops possible-numbers)
      (let ((cur-op (car possible-ops))
            (cur-number (car possible-numbers))
            (all-permutations-idx (length base)))
        (cond
          ; handle the three single-digit buttons
          ((or
            (eq? cur-op 'append)
            (eq? cur-op 'multiply)
            (eq? cur-op 'divide))
           (for-each 
             (lambda (x)
               (list-set!
                 all-permutations
                 all-permutations-idx
                 (append! base (list-ref all-permutations all-permutations-idx) (list (list (list cur-op x))))))
             all-possible-numbers)
           )
          ; handle the one double-digit button
          ((eq? cur-op 'convert)
           (for-each
             (lambda (x)
               (list-set!
                 all-permutations
                 all-permutations-idx
                 (append! base (list-ref all-permutations all-permutations-idx) (list (list (list cur-op x (car possible-numbers)))))))
             all-possible-numbers))
          ; handle the two no-digit buttons
          ((or
             (eq? cur-op 'bksp)
             (eq? cur-op 'oct))
           (list-set!
             all-permutations
             all-permutations-idx
             (append! base (list-ref all-permutations all-permutations-idx) (list (list (list cur-op))))))
          ) ; cond
        (when (not (nil? (cdr possible-ops)))
          (if (eq? cur-op 'convert)
            ; we are converting
            (if (nil? (cdr possible-numbers))
              ; we are out of possible numbers; recurse as normal
              (generate base (cdr possible-ops) possible-numbers)
              ; we are not out of possible numbers; recurse on the same op with less possible numbers
              (generate base possible-ops (cdr possible-numbers)))
            ; we are not converting
            (generate base (cdr possible-ops) possible-numbers)))
        )) ; (generate)'s defs, (generate)
    (generate '() all-possible-ops all-possible-numbers)
    ; generate second layer
    (for-each
      (lambda (x)
        (for-each
          (lambda (y)
            (list-set!
              all-permutations
              1
              (append! (list-ref all-permutations 1) (list (list (car x) (car y))))))
          (car all-permutations)))
      (car all-permutations)) ; for-each outer
    ; generate third layer
    (for-each
      (lambda (x)
        (for-each
          (lambda (y)
            (list-set!
              all-permutations
              2
              (append! (list-ref all-permutations 2) (list (append x y)))))
          (car all-permutations)))
      (car (cdr all-permutations)))
    all-permutations
    ))

; (format #t "~a\n" (generate-permutations))

; (process-file
;   "button-presses.txt"
;   (lambda (x)
;       (format #t "~a: ~a\n" x (buttons-interpret (buttons-tokenize x)))))

; (car (list-ref (generate-permutations) 0))
; (buttons-interpret (car (list-ref (generate-permutations) 0)))

; (for-each
;   (lambda (x) (display x))
;   (list-ref (generate-permutations) 0))


(define (test-inp)
  (let ((my-hash (make-hash-table))
        (total 0))
    (process-file
      "button-presses.txt"
      (lambda (x)
          (hash-set! my-hash (buttons-interpret (buttons-tokenize x)) 1)))
    (hash-for-each-handle
      (lambda (handle)
        (set! total (+ total (car handle))))
      my-hash)
    (format #t "test input: ~a\n" total)))

(test-inp)

(define (part-1)
  (let ((my-hash (make-hash-table))
        (total 0))
    (for-each
      (lambda (x)
        (for-each
          (lambda (y) (hash-set! my-hash (buttons-interpret y) 1))
          x))
      (generate-permutations))
    (hash-for-each-handle
      (lambda (handle)
        (begin
          (set! total (+ total (car handle)))
          (format #t "adding ~a to total\n" (car handle))))
      my-hash)
    (format #t "part 1: ~a\n" total)
    ))
(part-1)
