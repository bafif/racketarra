#lang racket/base
;; The mix is checked as sound: which pitches it has, when each string enters
;; and how loud it is. Nothing here needs a sound card.
(require rackunit
         racket/flonum
         racket/list
         racket/math
         "../src/include/AUDIO.rkt")

(define RATE 44100)

(define (wav-frames wav) (quotient (- (bytes-length wav) 44) 2))
(define (wav-ref wav i) ; -1.0 to 1.0
  (fl/ (->fl (integer-bytes->integer wav #t #f (+ 44 (* 2 i)) (+ 46 (* 2 i)))) 32768.0))
(define (peak wav #:from [from 0] #:to [to (wav-frames wav)])
  (for/fold ([m 0.0]) ([i (in-range from to)]) (max m (abs (wav-ref wav i)))))

(define (midi->hz midi) (* 440.0 (expt 2.0 (/ (- midi 69) 12.0))))
(define (shift-cents hz cents) (* hz (expt 2.0 (/ cents 1200.0))))

;; A second or less of sound, after the attack, faded at both ends.
(define excerpts (make-weak-hasheq))
(define (excerpt wav)
  (define (cut)
    (define from 2205)
    (define n (min RATE (- (wav-frames wav) from)))
    (for/flvector #:length n ([i (in-range n)])
      (fl* (wav-ref wav (+ from i))
           (fl- 0.5 (fl* 0.5 (flcos (fl/ (fl* (fl* 2.0 pi) (->fl i)) (->fl n))))))))
  (hash-ref! excerpts wav cut))

;; Strength of one frequency in that excerpt (Goertzel's algorithm).
(define (strength wav hz)
  (define k (fl* 2.0 (flcos (fl/ (fl* (fl* 2.0 pi) (real->double-flonum hz)) (->fl RATE)))))
  (define-values (s1 s2)
    (for/fold ([s1 0.0] [s2 0.0]) ([v (in-flvector (excerpt wav))])
      (values (fl- (fl+ v (fl* k s1)) s2) s1)))
  (flsqrt (flmax 0.0 (fl- (fl+ (fl* s1 s1) (fl* s2 s2)) (fl* k (fl* s1 s2))))))

;; How many cents the strongest frequency near `hz` is away from it, and its
;; strength.
(define (deviation wav hz)
  (define STEP 5)
  (define scan
    (for/list ([c (in-range -60 61 STEP)]) (cons c (strength wav (shift-cents hz c)))))
  (define top (argmax cdr scan))
  (define (at c) (log (strength wav (shift-cents hz c))))
  (define-values (a b c) (values (at (- (car top) STEP)) (at (car top)) (at (+ (car top) STEP))))
  (values (+ (car top) (* STEP 0.5 (/ (- a c) (+ a (* -2 b) c)))) (cdr top)))

;; Error in cents over the first three partials, the strong ones counting
;; more: on the low strings the fundamental is the weakest of them.
(define (tuning-error wav midi)
  (define-values (sum weights)
    (for/fold ([sum 0.0] [weights 0.0]) ([partial '(1 2 3)])
      (define-values (cents weight) (deviation wav (* partial (midi->hz midi))))
      (values (+ sum (* cents weight)) (+ weights weight))))
  (/ sum weights))

(test-case "every note is in tune, recorded or stretched"
  (for ([midi '(23 28 31 36 40 42 45 50 52 55 57 59 60 62 64 66 69 72 77 81 84 88)])
    (define wav (mix-midis (list midi)))
    (check-true (< (abs (tuning-error wav midi)) 10)
                (format "note ~a is ~a cents off" midi (tuning-error wav midi)))))

(test-case "every note is in its octave"
  ;; An octave too low would show odd multiples of half the frequency; an
  ;; octave too high would lack the first and third partials.
  (for ([midi '(28 40 45 50 55 59 64 76 88)])
    (define wav (mix-midis (list midi)))
    (define f (midi->hz midi))
    (define harmonic (+ (strength wav f) (strength wav (* 3 f))))
    (define below (+ (strength wav (* 0.5 f)) (strength wav (* 1.5 f))))
    (check-true (> harmonic (* 10 below)) (format "note ~a" midi))))

(test-case "a chord has its notes and not others"
  (define am (mix-midis '(45 52 57 60 64) #:strum-ms 0)) ; x02210
  (define present (map (lambda (m) (strength am (midi->hz m))) '(45 52 57 60 64)))
  (define absent (map (lambda (m) (strength am (midi->hz m))) '(47 50 54 58 62)))
  (check-true (> (apply min present) (* 3 (apply max absent)))))

(test-case "the strum goes from the lowest note to the highest"
  (define low (mix-midis '(40)))
  (define both (mix-midis '(64 40) #:strum-ms 200))
  (define second-string (* 200 44))
  ;; Before the second string enters only the low one sounds.
  (check-equal? (subbytes both 44 (+ 44 (* 2 second-string)))
                (subbytes low 44 (+ 44 (* 2 second-string))))
  (check-not-equal? (subbytes both 44 (+ 44 (* 2 RATE))) (subbytes low 44 (+ 44 (* 2 RATE))))
  (check-equal? (mix-midis '(40 47 52)) (mix-midis '(52 40 47)) "the order given is irrelevant"))

(test-case "notes start at once"
  ;; A late attack in one sample would spoil the rhythm of the strum.
  (for ([midi (in-range 23 89)])
    (define wav (mix-midis (list midi)))
    (check-true (> (peak wav #:to (quotient RATE 25)) (* 0.1 (peak wav))) (format "note ~a" midi))))

(test-case "nothing clips and nothing is too quiet"
  (for ([midis '((40 47 52 56 59 64) (40 40 40 40 40 40 40 40 40 40) (76 77 78 79 80 81) (64))])
    (define top (peak (mix-midis midis #:strum-ms 0 #:volume 1.0)))
    (check-true (< 0.2 top 0.98) (format "~a peaks at ~a" midis top))))

(test-case "it ends in silence, without a click"
  (define wav (mix-midis '(40 47 52 56 59 64) #:volume 1.0))
  (check-true (< (peak wav #:from (- (wav-frames wav) 100)) 0.005)))

(test-case "the volume scales the sound"
  (define full (peak (mix-midis '(40 52 64) #:volume 1.0)))
  (check-= (peak (mix-midis '(40 52 64) #:volume 0.5)) (/ full 2) 0.001)
  (check-equal? (peak (mix-midis '(40 52 64) #:volume 0)) 0.0)
  (check-equal? (mix-midis '(40) #:volume 7) (mix-midis '(40) #:volume 1)))

(test-case "the header describes the sound"
  (define wav (mix-midis '(40 64)))
  (define (number from to) (integer-bytes->integer wav #f #f from to))
  (check-equal? (subbytes wav 0 4) #"RIFF")
  (check-equal? (number 4 8) (- (bytes-length wav) 8))
  (check-equal? (number 24 28) RATE)
  (check-equal? (number 40 44) (- (bytes-length wav) 44))
  (check-equal? (bytes-length (mix-midis '())) 44))

(test-case "a chord is mixed quickly"
  (define midis '(40 47 52 56 59 64))
  (void (mix-midis midis)) ; reads the samples
  (collect-garbage)
  (define-values (_ cpu real gc) (time-apply mix-midis (list midis)))
  (check-true (< cpu 150) (format "~a ms" cpu)))

;; Without any player to find, all these must simply do nothing.
(define (without-players thunk)
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"PATH" #"")
  (parameterize ([current-environment-variables env]) (thunk)))

(test-case "no player: silence, never an exception"
  (without-players
   (lambda ()
     (when (eq? (system-type 'os) 'unix)
       (check-false (audio-available?)))
     (check-not-exn (lambda ()
                      (stop-audio)
                      (play-midis '())
                      (play-midis '(40 47))
                      (play-midis '(not a note) #:volume 0)
                      (stop-audio)
                      (stop-audio))))))
