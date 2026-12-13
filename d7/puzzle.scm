#!/usr/bin/guile -s
; !#

(use-modules (ice-9 rdelim)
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

; parse input lines into a hash table of points
; and relations. Points convert as follows:
; P is at x,y             -> ('at x y)
; P is +-x, +-y from P'   -> ('relative x y P')
; P is between P' and P'' -> ('between P' P'')
(define (parse-file fname)
  (let ((hash (make-hash-table)))
    (process-file
      fname
      (lambda (line)
        (let* ((parsed (string-tokenize line (char-set-delete char-set:graphic #\, #\+)))
               (origin (car parsed)))
          (hash-set!
            hash
            origin
            (cond
              ; 'at case
              ((equal? (list-ref parsed 2) "at")
               (list
                 'at
                 (string->number (list-ref parsed 3))
                 (string->number (list-ref parsed 4))))
              ; 'between case
              ((equal? (list-ref parsed 2) "between")
               (list
                 'between
                 (list-ref parsed 3)
                 (list-ref parsed 5)))
              ; 'relative case
              (else
                (list
                  'relative
                  (string->number (list-ref parsed 2))
                  (string->number (list-ref parsed 3))
                  (list-ref parsed 5)))) ; cond
            ))))
    hash))

; resolve a point to its location
(define (resolve-point hash point)
  (let* ((point-ref (hash-ref hash point))
         (type (car point-ref)))
    (cond
      ((eq? type 'at)
       (cdr point-ref))

      ((eq? type 'between)
       (let* ((left (resolve-point hash (list-ref point-ref 1)))
              (lx (car left))
              (ly (car (cdr left)))
              (right (resolve-point hash (list-ref point-ref 2)))
              (rx (car right))
              (ry (car (cdr right)))
              (resolved-pos (list
                              (quotient (+ lx rx) 2)
                              (quotient (+ ly ry) 2))))
         (hash-set! hash point (append '(at) resolved-pos)) ; memoization
         resolved-pos))

      ((eq? type 'relative)
       (let* ((x (list-ref point-ref 1))
              (y (list-ref point-ref 2))
              (P (resolve-point hash (list-ref point-ref 3)))
              (Px (car P))
              (Py (car (cdr P)))
              (resolved-pos (list
                              (+ x Px)
                              (+ y Py))))
         (hash-set! hash point (append '(at) resolved-pos)) ; memoization
         resolved-pos)))))

(let ((hash (parse-file "input.txt")))
  (define (print-resolve point)
    (format #t "~a: ~a\n" point (resolve-point hash point)))
  (print-resolve "SHOVEL"))
