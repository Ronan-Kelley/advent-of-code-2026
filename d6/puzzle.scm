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

; build a map of connections
(define (build-map hash line)
         ; collect input as a list of numeric points
         ; I.E. "6-9,8" -> (6 9 8)
  (let* ((all-connections
           (map
             string->number
             (string-tokenize
               line
               (string->char-set "0123456789"))))
         ; point all others are adjacent to
         (origin (car all-connections))
         ; adjacent points
         (adjacents (cdr all-connections)))
    (for-each
      (lambda (x)
        (begin
          (hash-set! hash origin (append! (hash-ref hash origin '()) (list x)))
          (hash-set! hash x (append! (hash-ref hash x '()) (list origin)))))
      adjacents)))

; reduce a map of connections by deleting
; any entries that do not possess an adjacency of at least 4
; and then removing references to them from the rest of the map
(define (reduce-map hash) ; returns a new hash map
  (let ((new-map (make-hash-table)))
    ; initialize all points with the minimum adjacency to empty lists
    (hash-for-each-handle
      (lambda (handle)
        (when (= (length (cdr handle)) 4)
          (hash-set! new-map (car handle) '())))
      hash)
    ; add adjacency matrices back in only if
    ; 1. the origin point exists in the new map
    ; 2. the adjacent point exists in the new map
    (hash-for-each-handle
      (lambda (handle)
        (when (hash-ref new-map (car handle))
          (for-each
            (lambda (adjacent)
              (when (hash-ref new-map adjacent)
                (hash-set! new-map (car handle) (append! (hash-ref new-map (car handle)) (list adjacent)))))
            (cdr handle))))
      hash)
    new-map))

(let ((hash (make-hash-table)))
  (process-file
    "input.txt"
    (lambda (line) (build-map hash line)))
  (format #t "initial:\n")
  (hash-for-each-handle
    (lambda (x) (format #t "~a\n" x))
    hash)
  (define (loop)
    (format #t "reduced:\n")
    (set! hash (reduce-map hash))
    (hash-for-each-handle
      (lambda (x) (format #t "~a\n" x))
      hash)
    (when (not (= (hash-count (const #t) hash) 1))
      (loop))
    )
  (loop)
  (hash-for-each-handle
    (lambda (x) (format #t "final answer pt. 1: ~a\n" (car x)))
    hash)
  )
