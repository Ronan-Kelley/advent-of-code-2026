#!/usr/bin/guile -s
; !#

(use-modules (ice-9 string-fun)
             (ice-9 rdelim))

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

(buttons-tokenize "[9][*9][/9][1->2][oct][bksp]")

(define (buttons-interpret str)
  (let ((tokens (buttons-tokenize str))
        (val 0))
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
           (set! val (string-replace-substring
                       (number->string val)
                       (number->string (car args))
                       (number->string (list-ref args 1)))))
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

(buttons-interpret "[9]") ; 9
(buttons-interpret "[9][*9]") ; 81
(buttons-interpret "[9][*9][/9]") ; 9
(buttons-interpret "[9][bksp]") ; 0
(buttons-interpret "[9][oct]") ; 11

(process-file
  "button-presses.txt"
  (lambda (x)
      (format #t "~a: ~a\n" x (buttons-interpret x))))
