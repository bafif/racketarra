#lang racket/base

(require rackunit
         "../src/include/TUNINGS.rkt")

(define (preset name) (cdr (assq name TUNING_PRESETS)))

(test-case "the open strings of each preset"
  (define (label name) (tuning-label (preset name)))
  (check-equal? (label 'standard) "E A D G B E")
  (check-equal? (label 'drop-d) "D A D G B E")
  (check-equal? (label 'half-step-down) "Eb Ab Db Gb Bb Eb")
  (check-equal? (label 'whole-step-down) "D G C F A D")
  (check-equal? (label 'open-g) "D G D G B D")
  (check-equal? (label 'dadgad) "D A D G A D")
  (check-equal? (label 'seven-string) "B E A D G B E")
  (check-equal? (label 'bass-4) "E A D G")
  (check-equal? (label 'bass-5) "B E A D G")
  (check-equal? (label 'ukulele) "G C E A"))

(test-case "strings have their real pitch"
  (check-equal? (map midi->label (preset 'standard)) '("E2" "A2" "D3" "G3" "B3" "E4"))
  (check-equal? (map midi->label (preset 'bass-4)) '("E1" "A1" "D2" "G2"))
  (check-equal? (map midi->label (preset 'ukulele)) '("G4" "C4" "E4" "A4"))
  (check-equal? (midi->label 23) "B0"))

(test-case "a tuning is recognised by its notes"
  (for ([entry (in-list TUNING_PRESETS)])
    (check-equal? (tuning-preset (cdr entry)) (car entry)))
  (check-false (tuning-preset '(40 45 50 55 59 65)))
  (check-false (tuning-preset '(40 45 50 55 59))))

(test-case "tunings with sharps keep them"
  (check-equal? (tuning-label '(42 47 52)) "F# B E")
  (check-equal? (tuning-label '(39 44 49 54 58 63) 'latin) "Mib Lab Reb Solb Sib Mib"))
