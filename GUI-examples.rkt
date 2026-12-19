#lang racket/base
(require (only-in racket ~r))

;=====================================================================================================

; Legend
; pegs  are numbered 0, 1 and 2
; disks are numbered from 0 in order of increasing size
; h     : height
; f     : from peg
; t     : to peg, t≠f
; r     : third peg, r=3-f-t, (f t r) always is a rearrangement of (0 1 2)
; h-1   : number of disks smaller than the largest one
;         also ordinal of the disk to be moved
; distr : distribution of disks among the pegs in order of increasing size
 
(module recursive racket/base

  (require (only-in racket ~r))

  (define (shortest-path h f t)
    (printf "~nShortest path with ~s disks from peg ~s to peg ~s~n" h f t)
    (initialize h f)
    (short-path h f t))
 
  (define (short-path h f t)
    (when (> h 0)
      (define h-1 (sub1 h))
      (define r (- 3 f t))
      (short-path h-1 f r)
      (move-disk  h-1 f t)
      (short-path h-1 r t)))

  (define (move-disk d f t)
    (check-move d f t)
    (set! move-count (add1 move-count))
    (vector-set! distr d t)
    (printf "~a move disk ~s from peg ~s to peg ~s ~s~n"
      (~r move-count #:min-width 2) d f t distr))

  (define (check-move d f t)
    (define r (- 3 f t))
    (unless
      (for/and ((d (in-range 1 d)))
        (= (vector-ref distr d) r))
      (error "illegal move")))

  (define height     "yet to be initialized")
  (define distr      "yet to be initialized")
  (define move-count "yet to be initialized")

  (define (initialize h f)
    (set! height h)
    (set! distr (make-vector h f))
    (set! move-count 0)
    (printf "   Initial distribution of disks   ~s~n" distr))

  (shortest-path 4 0 2)

  ;=====================================================================================================

  (define (longest-path h f t)
    (printf "~nLongest path with ~s disks from peg ~s to peg ~s~n" h f t)
    (initialize h f)
    (long-path h f t))

  (define (long-path h f t)
    (when (> h 0)
      (define h-1 (sub1 h))
      (define r (- 3 f t))
      (long-path h-1 f t)
      (move-disk h-1 f r)
      (long-path h-1 t f)
      (move-disk h-1 r t)
      (long-path h-1 f t)))

  (longest-path 3 0 2)

;=====================================================================================================

  (define (circular-path h f t)
    (printf "~nCircular path with ~s disks from peg ~s to via peg ~s and peg~s back to peg ~s~n"
      h f t (- 3 f t) f)
    (initialize h f)
    (define h-1 (sub1 h))
    (define r (- 3 f t))
    (start-path  h-1 f r)
    (move-disk   h-1 f t)
    (long-path   h-1 r f)
    (move-disk   h-1 t r)
    (long-path   h-1 f t)
    (move-disk   h-1 r f)
    (finish-path h-1 t f))

  (define (start-path h f t)
    (unless (zero? h)
      (define h-1 (sub1 h))
      (define r (- 3 f t))
      (start-path h-1 f r)
      (move-disk  h-1 f t)
      (long-path  h-1 r t)))

  (define (finish-path h f t)
    (unless (zero? h)
      (define h-1 (sub1 h))
      (define r (- 3 f t))
      (long-path   h-1 f r)
      (move-disk   h-1 f t)
      (finish-path h-1 r t)))

  (circular-path 3 0 1))

;=====================================================================================================

(module short racket/base
  (define (exp2 n)         (arithmetic-shift 1 n))
  (define (mod2 n)         (bitwise-and n 1))
  (define (mod3 n)         (modulo n 3))
  (define (pari n)         (add1 (mod2 (add1 n))))
  (define (rotd   h d f t) (mod3 (* (- t f) (pari (- h d)))))
  (define (rotr   h   f t) (rotd h 0 t f))
  (define (mcnt m   d)     (quotient (+ m (exp2 d)) (exp2 (add1 d))))
  (define (thrd m h   f t) (mod3 (+ f (* m (rotr h f t)))))
  (define (onto m h   f t) (mod3 (- (thrd m h f t) (rotd h (disk m) f t))))
  (define (from m h   f t) (mod3 (+ (thrd m h f t) (rotd h (disk m) f t))))
  (define (posi m h d f t) (mod3 (+ f (* (rotd h d f t) (mcnt m d)))))
  (define (disk m)         (sub1 (integer-length (bitwise-xor m (sub1 m)))))

  (define (pad/print fmt datum width)
    (define str (format "~s" datum))
    (printf fmt
      (string-append
        (make-string (- width (string-length str)) #\space)
        str)))
  
  (time
    (define h 80)
    (define N-Avogadro 602214076000000000000000)
    (define f 0)
    (define t 2)
    (pad/print "~nMove number              : ~a~n" N-Avogadro        25)
    (pad/print "Length of the whole path : ~a~n" (sub1 (expt 2 h)) 25)
    (printf "Number of disks  : ~s~n" h)
    (printf "Starting peg     : ~s~n" f)
    (printf "Destination peg  : ~s~n" t)
    (printf "Disk to be moved : ~s~n" (disk N-Avogadro))
    (printf "From peg         : ~s~n" (from N-Avogadro h f t))
    (printf "Onto peg         : ~s~n" (onto N-Avogadro h f t))
    (printf "Thrd peg         : ~s~n" (thrd N-Avogadro h f t))
    (printf "Positions of the disks in the resulting distribution~n")
    (printf "of disks in increasing order their sizes~n")
    (for ((d (in-range 80)))
      (when (= d 40) (newline))
      (printf "~s" (posi N-Avogadro h d f t)))
    (printf "~nTimes in ms: ")))

;=====================================================================================================

(module long racket/base
  (newline)
  (define (exp3 n)       (expt        3 n))
  (define (mod3 n)       (modulo      n 3))
  (define (mod4 n)       (bitwise-and n 3))
  (define (thrd m   f t) (if (odd? m) t f))
  (define (onto m h f t) (posi m (disk m) f t))
  (define (from m h f t) (- 3 (onto m h f t) (thrd m f t)))
  (define (disk m) (if (zero? (mod3 m)) (add1 (disk (quotient m 3))) 0))
  ;  
  ; (disk m) is recursive.
  ; It is possible, to make it non-recursive. See below
  ;  
  (define (posi m d f t)
    (case (mod4 (mcnt m d))
      ((0) f)
      ((1 3) (- 3 f t))
      ((2) t)))
  (define (mcnt m d)
    (+
      (* 2 (quotient m (exp3 (add1 d))))
      (mod3 (quotient m (exp3 d)))))

  (define (alternative-disk m)
    (define (3log x) (inexact->exact (log x 3)))
    (round (3log (gcd m (expt 3 (ceiling (3log m)))))))

  (define (pad/print fmt datum width)
    (define str (format "~s" datum))
    (printf fmt
      (string-append
        (make-string (- width (string-length str)) #\space)
        str)))

  (time
    (define h 80)
    (define N-Avogadro 602214076000000000000000)
    (define f 0)
    (define t 2)
    (pad/print "Move number              : ~a~n" N-Avogadro        39)
    (pad/print "Length of the whole path : ~a~n" (sub1 (expt 3 h)) 39)
    (printf "Number of disks  : ~s~n" h)
    (printf "Starting peg     : ~s~n" f)
    (printf "Destination peg  : ~s~n" t)
    (printf "Disk to be moved : ~s~n" (disk N-Avogadro))
    (printf "From peg         : ~s~n" (from N-Avogadro h f t))
    (printf "Onto peg         : ~s~n" (onto N-Avogadro h f t))
    (printf "Thrd peg         : ~s~n" (thrd N-Avogadro   f t))
    (printf "Positions of the disks in the resulting distribution~n")
    (printf "of disks in increasing order their sizes~n")
    (for ((d (in-range 80)))
      (when (= d 40) (newline))
      (printf "~s" (posi N-Avogadro d f t)))
    (printf "~nTimes in ms: ")))

;=====================================================================================================

(require 'recursive)
(require 'short)
(require 'long)
