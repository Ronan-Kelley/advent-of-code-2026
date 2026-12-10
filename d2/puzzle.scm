#!/usr/bin/guile -s
; !#

; I'm too lazy to read from a file
(define input "vobroyyyrrvyyyyyorvbyrobrvyyvryybyvyrrvvbovorvvobvbvyvyryrvbyyyyvyvbyvrovoobvvvyooyrvbyrvyoyooyyyvobryyrbyrybyobyvboryvrobyyvoooyyvvvoorovrbryrroryyrroyyyybovbovboorvovvrbvrybryyvbyoovrybrryvryvyrbyvybvovrorbrvyvyvbvyrrybyvvbrbrvryyybyobbvyryorvooybvrvybyyyryvbbrbyvvyryrvbovrrbobyrbrbvbvyrobyyvyrorbrbbybvbyobrbyryvyyyrovyvrrrvvyboyrbvyrvbryrrrrbbrvbrvyrryrorrbyyrroovybryvvbyobyyyyboyrvvyooboooyyybbbyyyvobyrrbrorrrrrryoyvbyvbyrvrvrvyoyvvvyvbyvbyorrvvybyyvbyvoryrvbrvrbvvbovrbrvoybbbvovboovyrvrvobyvoorybyvybbyyvryryvyryrrvorbyrobrvbvyybyvyryvvyvyvrybyrybbyyorbvryrbyrbyyorbvvyrvyyvyvyryrvorrorvyrrvyrrbvvvvrovyoyoybrryrbrryyryrbvyvbyyyvybrroyyoyrrborroyyrbrovvvroboybvryryvvobbvbvyovorvrbyvvyyvyvoobroyyyvyovyyrbobvyrooroyvyvbyoboovyyvrbvyvyyrryroybrybooybbyyvyvyoyybvryybvobobyyoryyryrryyoooorrvvbyybyyobyvvrrorrvyboorrooyovyyvyybrvryyvobborrroboyvyvvrrvrorbroryyrvyyrybyryvrryoryoybyyybrbvyryryvbrbovrovrvyroorobyvvvooybyvrvrbyrbyvbvybvrbroyrvvrbyrryrrbrrvyrvyryyyvrroyvbryovvvvoryrryobyorrybyrbryrbyryyyoryvovvorrrvvyryrovvoyyoorrvyyoybrvyvrvyyrorbyvvovrvryryb")

(define (waypoint->number waypoint)
  (case waypoint
    ((#\r) 1)
    ((#\o) 2)
    ((#\y) 3)
    ((#\g) 4)
    ((#\b) 5)
    ((#\v) 6)))

(define (number->waypoint number)
  (case number
    ((1) #\r)
    ((2) #\o)
    ((3) #\y)
    ((4) #\g)
    ((5) #\b)
    ((6) #\v)))

; get the distance between two waypoints
(define (dist start end)
  (let ((p1 (waypoint->number start))
        (p2 (waypoint->number end)))
    (if (= p2 p1)
      6                     ; special case - self -> self
      (if (> p2 p1)
        (- p2 p1)           ; just subtract current from next
        (- (+ p2 6) p1))))) ; add 6 before subtracting to emulate a ring

; get the sum distance of a "program"
(define* (sum-dist inp #:optional (start #\r))
           (if (null? inp)
             0
             (+ (dist start (car inp)) (sum-dist (cdr inp) (car inp)))))

; increment index i of a list
(define (list-incr! lst i)
  (if (zero? i)
    (set-car! lst (+ 1 (car lst)))
    (list-incr! (cdr lst) (- i 1))))

; decrement index i of a list
(define (list-decr! lst i)
  (if (zero? i)
    (set-car! lst (- (car lst) 1))
    (list-decr! (cdr lst) (- i 1))))

; index a list
(define (list-index lst i)
  (if (zero? i)
    (car lst)
    (list-incr! (cdr lst) (- i 1))))

; get the remaining waypoints to choose from in a list
(define (counts->waypoints counts n)
  (if (zero? n)
    '()
    (if (not (zero? (car counts)))
      (append! (list (number->waypoint (- 7 n))) (counts->waypoints (cdr counts) (- n 1)))
      (counts->waypoints (cdr counts) (- n 1)))))

; determine the next highest waypoint given a list of possible waypoints
; returns the waypoint and its distance as (waypoint . distance)
(define (next-highest-waypoint current to-check)
  (if (null? to-check)
    '(0 . 0)
    (let ((val (dist current (car to-check)))
          (next-val (next-highest-waypoint current (cdr to-check))))
      (if (> val (cdr next-val))
        (cons (car to-check) val)
        next-val))))

; determine the number of each waypoint present in a list
; outp should always be '(0 0 0 0 0 0) becuase optionals don't
; work the way I thought they would and I'm too lazy to make pure
; functions to replace list-incr! and list-decr!
(define (tally-waypoints inp outp)
  (newline)
  (if (null? inp)
    outp
    (begin
      (list-incr! outp (- (waypoint->number (car inp)) 1))
      (tally-waypoints (cdr inp) outp))))

(define (optimize-length counts current)
  (if (and (zero? (car counts)) (apply = counts))
    ""
    (let* ((waypoints-available (counts->waypoints counts 6))
           ; (waypoint . dist)
           (best-waypoint (next-highest-waypoint current waypoints-available)))
      (list-decr! counts (- (waypoint->number (car best-waypoint)) 1))
      (string-append (string (car best-waypoint)) (optimize-length counts (car best-waypoint)))))) ; add current best waypoint

(format #t "part 1: ~A\n" (sum-dist (string->list input)))

(let* ((optimized (optimize-length (tally-waypoints (string->list input) '(0 0 0 0 0 0)) #\r))
       (optimized-len (sum-dist (string->list optimized))))
  (format #t "part 2: \"~A\" (~A)" optimized optimized-len))

