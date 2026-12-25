#lang racket/base

(require rackunit
         "../src/include/BASE.rkt"
         "../src/include/THEORY.rkt"
         "../src/include/TUNINGS.rkt"
         "../src/include/NAMING.rkt")

(define STANDARD (cdr (assq 'standard TUNING_PRESETS)))
(define UKULELE (cdr (assq 'ukulele TUNING_PRESETS)))

; Names of a shape as strings, "*" marking the ones without a fifth.
(define (names shape [tuning STANDARD])
  (for/list ([n (in-list (identify-shape shape tuning))])
    (string-append (chord-name (naming-chord n) 'american) (if (naming-no-fifth? n) "*" ""))))

(test-case "the shapes of every songbook"
  (check-equal? (names '(x 3 2 0 1 0)) '("C"))
  (check-equal? (names '(0 3 2 0 1 0)) '("C/E"))
  (check-equal? (names '(3 2 0 0 0 3)) '("G"))
  (check-equal? (names '(1 3 3 2 1 1)) '("F"))
  (check-equal? (names '(x 0 2 2 1 0)) '("Am"))
  (check-equal? (names '(x 2 1 2 0 2)) '("B7"))
  (check-equal? (names '(x 3 2 3 3 3)) '("C9"))
  (check-equal? (names '(2 x 0 2 3 2)) '("D/F#"))
  (check-equal? (names '(0 0 0 3) UKULELE) '("C")))

(test-case "the bass decides which name goes first"
  (check-equal? (names '(x 3 2 2 1 0)) '("Am/C"))
  (check-equal? (names '(x 3 2 2 1 3)) '("C6" "Am7/C"))
  (check-equal? (names '(x 0 2 0 1 0)) '("Am7" "C6/A"))
  (check-equal? (names '(x x 0 2 3 0)) '("Dsus2" "Asus4/D"))
  (check-equal? (names '(x 0 2 2 0 0)) '("Asus2" "Esus4/A"))
  (check-equal? (names '(x 0 2 2 3 0)) '("Asus4" "Dsus2/A")))

(test-case "a symmetrical chord has one name per note"
  (check-equal? (names '(x 2 3 1 3 x)) '("Bdim7" "Ddim7/B" "Fdim7/B" "G#dim7/B"))
  (check-equal? (names '(x 3 2 1 1 0)) '("Caug" "Eaug/C" "Abaug/C")))

(test-case "a ukulele names its shapes without the bass"
  (check-equal? (names '(2 0 1 0) UKULELE) '("F"))
  (check-equal? (names '(0 2 3 2) UKULELE) '("G"))
  (check-equal? (names '(2 0 0 0) UKULELE) '("Am"))
  (check-equal? (names '(0 0 0 0) UKULELE) '("C6" "Am7")))

(test-case "a bass from outside the chord"
  (check-equal? (names '(2 x 2 0 1 0)) '("C/F#"))
  (check-equal? (names '(4 x 2 2 1 0)) '("Am/G#"))
  (check-equal? (names '(6 x 5 5 x x)) '("C5/Bb"))
  ; when a chord of the table has exactly those notes, that is its name
  (check-equal? (names '(x x 0 0 1 0)) '("Cadd9/D"))
  (check-equal? (names '(2 x 2 2 1 0)) '("F#m7b5" "Am6/F#")))

(test-case "a missing perfect fifth is accepted and told"
  (check-equal? (names '(x 3 2 3 1 x)) '("C7*"))
  (check-equal? (names '(x 3 2 3 1 0)) '("C7*"))
  (check-equal? (names '(x 3 2 4 x 0)) '("Cmaj7*"))
  (check-equal? (names '(x 3 1 3 1 x)) '("Cm7*"))
  ; the lowered fifth is what makes a diminished chord
  (check-equal? (names '(x 3 4 5 4 x)) '("Cdim")))

(test-case "power chords need three strings"
  (check-equal? (names '(3 5 5 x x x)) '("G5"))
  (check-equal? (names '(3 5 x x x x)) '())
  (check-equal? (names '(x 5 5 7 x x)) '("G5/D")))

(test-case "fewer than three strings or a cluster have no name"
  (check-equal? (names '(x x x x x x)) '())
  (check-equal? (names '(0 x x x x x)) '())
  (check-equal? (names '(0 x x 1 x x)) '())
  (check-equal? (names '(0 x 2 x x 0)) '())
  (check-equal? (names '(0 1 2 3 4 5)) '()))

(test-case "sounding notes go from low to high"
  (check-equal? (shape-midis '(x 3 2 0 1 0) STANDARD) '(48 52 55 60 64))
  (check-equal? (shape-midis '(0 0 0 3) UKULELE) '(60 64 67 72))
  (check-equal? (shape-midis '(x x x x x x) STANDARD) '()))

(test-case "every full chord is found by its own notes"
  (for* ([root 12] [quality (in-list QUALITIES)])
    (let* ([ch (chord root quality #f)]
           [midis (cons (+ 36 root) (map (lambda (i) (+ 48 root i)) (chord-intervals quality)))]
           [found (identify-shape (map (lambda (m) 0) midis) midis)])
      (check-equal? (car found) (naming ch #f) (chord-name ch 'american)))))

(test-case "the chord that explains a foreign note"
  (define (suggested text pc)
    (let ([ch (suggest-with-note (parse-chord text) pc)])
      (and ch (chord-name ch 'american))))
  (check-equal? (suggested "C" 5) "Csus4")
  (check-equal? (suggested "C" 9) "C6")
  (check-equal? (suggested "C" 10) "C7")
  (check-equal? (suggested "C" 11) "Cmaj7")
  (check-equal? (suggested "C" 2) "Cadd9")
  (check-equal? (suggested "C" 3) "Cm")
  (check-equal? (suggested "C" 8) "Caug")
  (check-equal? (suggested "Am" 7) "Am7")
  (check-equal? (suggested "Am" 6) "Am6")
  (check-equal? (suggested "C7" 2) "C9")
  (check-equal? (suggested "C5" 4) "C")
  (check-equal? (suggested "C/G" 5) "Csus4/G")
  (check-equal? (suggested "C/E" 5) "Csus4")
  ; another chord altogether is not an explanation
  (check-false (suggested "Am" 5))
  (check-false (suggested "C" 6))
  (check-false (suggested "C7" 8))
  (check-false (suggested "C" 1)))
