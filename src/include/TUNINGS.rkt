#lang racket/base

(require racket/string
         "THEORY.rkt")

(provide TUNING_PRESETS
         tuning-preset
         re-entrant-tuning?
         midi->label
         tuning-label)

; A tuning is a list of MIDI numbers, starting at the string drawn at the
; bottom of the neck. The first string of a ukulele is not its lowest one.
(define TUNING_PRESETS
  '((standard        . (40 45 50 55 59 64))
    (drop-d          . (38 45 50 55 59 64))
    (half-step-down  . (39 44 49 54 58 63))
    (whole-step-down . (38 43 48 53 57 62))
    (open-g          . (38 43 50 55 59 62))
    (dadgad          . (38 45 50 55 57 62))
    (seven-string    . (35 40 45 50 55 59 64))
    (bass-4          . (28 33 38 43))
    (bass-5          . (23 28 33 38 43))
    (ukulele         . (67 60 64 69))))

(define (tuning-preset tuning)
  (for/first ([preset (in-list TUNING_PRESETS)]
              #:when (equal? (cdr preset) tuning))
    (car preset)))

; Whether the strings do not go from low to high: the first one of a ukulele
; is not its bass.
(define (re-entrant-tuning? tuning)
  (> (car tuning) (apply min tuning)))

; Scientific pitch notation: the sixth string of a guitar is E2.
(define (midi->label midi [notation 'american])
  (string-append (note-name midi notation)
                 (number->string (- (quotient midi 12) 1))))

(define FLAT_NAMES (hash "C#" "Db" "F#" "Gb" "G#" "Ab" "Do#" "Reb" "Fa#" "Solb" "Sol#" "Lab"))

; A tuning is written with one kind of accidental: a guitar tuned a half step
; down is "Eb Ab Db Gb Bb Eb", never "Eb G# C# F# Bb Eb".
(define (tuning-label tuning [notation 'american])
  (let ([flats? (for/or ([midi (in-list tuning)]) (memv (modulo midi 12) '(3 10)))])
    (string-join
     (for/list ([midi (in-list tuning)])
       (let ([name (note-name midi notation)])
         (if flats? (hash-ref FLAT_NAMES name name) name)))
     " ")))
