#!/usr/bin/guile -s
; !#

(use-modules (srfi srfi-1)
             (ice-9 rdelim)
             (ice-9 textual-ports))

(define (process-file fname)
  (let ((in-file (open-input-file fname))
        (total 0))
    (define (read-lines)
      (let ((line (read-line in-file)))
        (when (not (eof-object? line))
          (let* ((inp (process-barcode line))
                 (barcode (car inp))
                 (available (cdr inp)))
            (set! total (+ total (get-most-efficient-code barcode available))))
          (read-lines))))
    (read-lines)
    (close-port in-file)
    total))

; process a barcode string into a vector of chars
; and a list of instructions - (vec . instructions)
(define (process-barcode str)
  (let* ((as-list (string->list str))
         (as-vector (list->vector as-list))
         (instructions (filter (lambda (x) (not (char=? #\? x))) as-list)))
    ; (format #t "processed \"~a\" into ~a and ~a\n" str as-vector (delete-duplicates instructions))
    (cons as-vector (delete-duplicates instructions))))

; (process-barcode "o??v???y")

; determine if a solution is valid given the target barcode
; original-barcode: char vec representing original barcode
; solution: char list representing solution
(define (is-solution? original-barcode solution)
  ; (format #t "checking solution ~a\n" solution)
  (if (zero? (length solution))
    #f ; special case - can't be a solution with no characters
    (let ((vec (list->vector solution)))
      (define (loop idx)
        (if (< idx (vector-length original-barcode))
          (cond
            ((char=?
               (vector-ref original-barcode idx)
               #\?)
             (loop (+ 1 idx))) ; char matches wildcard, keep going
            ((char=?
               (vector-ref original-barcode idx)
               (vector-ref vec (remainder idx (vector-length vec))))
             (loop (+ 1 idx))) ; char matches exactly, keep going
            (else #f)) ; char doesn't match; solution is not valid
          #t) ; ran out of chars to check; solution must be valid
      )
      (loop 0))))

; (is-solution?
;   (car (process-barcode "o??v???y"))
;   (string->list "ovyvo"))

; determine if a solution is impossible
; original-barcode: char vec representing original barcode
; solution: char list representing solution
(define (impossible-solution? original-barcode solution)
  ; (format #t "checking solution ~a\n" solution)
  (if (zero? (length solution))
    #f ; special case - can't be impossible with 0 characters
    (let ((vec (list->vector solution)))
      (define (loop idx)
        (if (< idx (vector-length vec)) ; loop over current vector characters
          (cond
            ((char=?
               (vector-ref original-barcode idx)
               #\?)
             (loop (+ 1 idx))) ; char matches wildcard, keep going
            ((char=?
               (vector-ref original-barcode idx)
               (vector-ref vec (remainder idx (vector-length vec))))
             (loop (+ 1 idx))) ; char matches exactly, keep going
            (else #t)) ; char doesn't match; solution is impossible
          #f) ; ran out of chars to check; solution is not impossible
      )
      (loop 0))))

; (impossible-solution?
;   (car (process-barcode "rgbrgbrgbr"))
;   (string->list "rgb"))

(define (get-most-efficient-code barcode available-instructions)
  (cond
    ; special case - all ?s
    ((nil? available-instructions) 1)
    ; special case - there's only one instruction
    ((nil? (cdr available-instructions)) 1)
    (else (let ((best-so-far (vector-length barcode))) ; at the very worst, it will be as long as the barcode
            (define (loop current-instructions)
              ; (format #t "instructions: ~a\n" current-instructions)
              (if (is-solution? barcode current-instructions)
                (begin ; is solution, update best and stop branching
                  ; (format #t "new best solution ~a\n" current-instructions)
                  (set! best-so-far (length current-instructions)))
                ; not a solution; is there a point in continuing?
                (if (or
                      (>= (+ 1 (length current-instructions)) best-so-far) ; can't beat best
                      (impossible-solution? barcode current-instructions))
                  '() ; no point continuing, stop
                  ; we might beat our best - keep going
                  (for-each (lambda (x) (begin
                                          ; (format #t "adding ~a to ~a\n" x current-instructions)
                                          (loop (append current-instructions (list x))))) available-instructions))))
            (for-each (lambda (x) (loop (list x))) available-instructions)
            best-so-far))))

; concatenate input file to a single line
; and return it as a string
(define (file-to-barcode fname)
  (let* ((in-file (open-input-file fname))
         (file-contents (string-delete #\newline (get-string-all in-file))))
    file-contents))

(format #t "part 1: ~a\n" (process-file "input.txt"))
(let* ((str (file-to-barcode "input.txt"))
       (processed (process-barcode str))
       (barcode (car processed))
       (available (cdr processed)))
  (format #t "part 2: ~a\n" (get-most-efficient-code barcode available)))
