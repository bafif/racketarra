#lang racket/base

(require rackunit
         racket/list
         "../src/include/BASE.rkt"
         "../src/include/THEORY.rkt"
         "../src/include/TUNINGS.rkt"
         "../src/include/VOICINGS.rkt")

(define (preset name) (cdr (assq name TUNING_PRESETS)))
(define STANDARD (preset 'standard))

(define (shapes text [tuning STANDARD] #:pins [pins #f] #:max-fret [max-fret 24]
                #:inversions? [inversions? #t] #:order [order 'position])
  (map voicing-frets
       (find-voicings (parse-chord text) tuning #:pins pins #:max-fret max-fret
                      #:inversions? inversions? #:order order)))

(define (find-shape text shape [tuning STANDARD])
  (findf (lambda (v) (equal? (voicing-frets v) shape)) (find-voicings (parse-chord text) tuning)))

(test-case "the first shape is the one in every songbook"
  (for ([(text shape) (in-hash (hash "C"  '(x 3 2 0 1 0)
                                     "D"  '(x x 0 2 3 2)
                                     "E"  '(0 2 2 1 0 0)
                                     "F"  '(1 3 3 2 1 1)
                                     "G"  '(3 2 0 0 0 3)
                                     "A"  '(x 0 2 2 2 0)
                                     "Am" '(x 0 2 2 1 0)
                                     "Dm" '(x x 0 2 3 1)
                                     "Em" '(0 2 2 0 0 0)
                                     "G7" '(3 2 0 0 0 1)
                                     "A7" '(x 0 2 0 2 0)
                                     "E7" '(0 2 0 1 0 0)
                                     "D7" '(x x 0 2 1 2)
                                     "B7" '(x 2 1 2 0 2)
                                     ; Nearer the nut there are only hands wide open.
                                     "G#m" '(4 6 6 4 4 4)
                                     "Ab" '(4 6 6 5 4 4)
                                     "C#m" '(x 4 6 6 5 4)
                                     "Db9" '(x 4 3 4 4 4)
                                     "C9" '(x 3 2 3 3 3)
                                     "Cmaj7" '(x 3 2 0 0 0)
                                     "Dsus4" '(x x 0 2 3 3)
                                     "Asus2" '(x 0 2 2 0 0)
                                     "Bm" '(x 2 4 4 3 2)
                                     "F7" '(1 3 1 2 1 1)
                                     "Fmaj7" '(1 3 2 2 1 1)
                                     "Fadd9" '(x x 3 2 1 3)
                                     "C/G" '(3 3 2 0 1 0)
                                     "D/F#" '(2 0 0 2 3 2)
                                     "E5" '(0 2 2 x x x)
                                     "A5" '(x 0 2 2 x x)
                                     "G5" '(3 5 5 x x x)))])
    (check-equal? (first (shapes text)) shape text)))

(test-case "other well-known shapes are in the list"
  (check-not-false (find-shape "F" '(x x 3 2 1 1)))
  (check-not-false (find-shape "G" '(3 5 5 4 3 3)))
  (check-not-false (find-shape "G" '(3 2 0 0 3 3)))
  (check-not-false (find-shape "Bm" '(x 2 4 4 3 2)))
  (check-not-false (find-shape "C" '(x 3 5 5 5 3)))
  (check-not-false (find-shape "C" '(8 10 10 9 8 8)))
  (check-not-false (find-shape "C/G" '(3 3 2 0 1 0)))
  (check-not-false (find-shape "C/E" '(0 3 2 0 1 0)))
  (check-not-false (find-shape "C/D" '(x x 0 0 1 0))))

(test-case "other tunings and instruments"
  (check-equal? (first (shapes "D" (preset 'drop-d))) '(0 0 0 2 3 2))
  (check-equal? (first (shapes "G" (preset 'open-g))) '(x 0 0 0 0 0))
  (check-equal? (first (shapes "G" (preset 'bass-4))) '(3 2 0 0))
  ; the low B would turn it into an Em/B
  (check-equal? (first (shapes "Em" (preset 'seven-string))) '(x 0 2 2 0 0 0)))

(test-case "a ukulele starts with the shapes of every ukulele book, and has no inversions"
  (for ([(text shape) (in-hash (hash "C"  '(0 0 0 3) "F"  '(2 0 1 0) "G"  '(0 2 3 2)
                                     "Am" '(2 0 0 0) "A"  '(2 1 0 0) "D"  '(2 2 2 0)
                                     "Dm" '(2 2 1 0) "Gm" '(0 2 3 1) "Bm" '(4 2 2 2)
                                     "Bb" '(3 2 1 1) "G7" '(0 2 1 2) "C7" '(0 0 0 1)
                                     "A7" '(0 1 0 0) "E7" '(1 2 0 2) "Am7" '(0 0 0 0)))])
    (for ([order '(position ease)])
      (check-equal? (first (shapes text (preset 'ukulele) #:order order)) shape text))
    (check-equal? (shapes text (preset 'ukulele) #:inversions? #f)
                  (shapes text (preset 'ukulele)) text))
  (check-false (ormap voicing-inversion? (find-voicings (parse-chord "Am") (preset 'ukulele))))
  ; whoever writes the bass still gets it
  (for ([v (in-list (find-voicings (parse-chord "F/A") (preset 'ukulele)))])
    (check-equal? (voicing-bass v) 9)))

(test-case "fingers and barres"
  (define (hand text shape [tuning STANDARD])
    (let ([v (find-shape text shape tuning)])
      (list (voicing-fingers v) (voicing-barre v) (voicing-span v))))
  (check-equal? (hand "F" '(1 3 3 2 1 1)) '(4 (1 0 5) 3))
  (check-equal? (hand "F" '(x x 3 2 1 1)) '(3 (1 4 5) 3))
  (check-equal? (hand "Bm" '(x 2 4 4 3 2)) '(4 (2 1 5) 3))
  (check-equal? (hand "C" '(x 3 2 0 1 0)) '(3 #f 3))
  (check-equal? (hand "D" '(x x 0 2 3 2)) '(3 #f 2))
  (check-equal? (hand "A" '(x 0 2 2 2 0)) '(3 #f 1))
  (check-equal? (hand "B7" '(x 2 1 2 0 2)) '(4 #f 2))
  ; here the ring finger is the one that lies flat
  (check-equal? (hand "C9" '(x 3 2 3 3 3)) '(3 (3 3 5) 2))
  (check-equal? (hand "C" '(x 3 5 5 5 3)) '(4 (3 1 5) 3))
  (check-equal? (hand "F#m7b5" '(x x 4 5 5 5)) '(2 (5 3 5) 2))
  (check-equal? (hand "G" '(x 0 0 0 0 0) (preset 'open-g)) '(0 #f 0)))

(test-case "a barre cannot pass over an open string"
  (let-values ([(fingers barre) (shape-fingering '(2 2 2 2 2 0))])
    (check-equal? fingers 5)
    (check-false barre)))

(test-case "a fragment stays only when it is easier"
  (check-false (find-shape "C" '(x 3 2 0 1 x)))
  (check-not-false (find-shape "D" '(x x 0 2 3 2))) ; although x50232 exists
  (check-false (find-shape "Am" '(x 0 2 2 1 x)))
  (check-false (find-shape "F" '(1 3 3 2 x x)))
  (check-false (find-shape "G" '(3 5 5 4 x x)))
  ; unless somebody has it on the neck
  (define (kept text shape)
    (member shape (map voicing-frets
                       (find-voicings (parse-chord text) STANDARD #:keep shape))))
  (check-not-false (kept "C" '(x 3 2 0 1 x)))
  (check-false (kept "C" '(x 3 2 0 0 x))))

(test-case "the movable shapes are there for every root"
  ; how far each string is from the root, which goes on the string given
  (for* ([row (in-list '(("5" 0 (0 2 2 x x x)) ("5" 0 (0 2 x x x x)) ("5" 1 (x 0 2 2 x x))
                         ("" 0 (0 2 2 1 0 0)) ("" 1 (x 0 2 2 2 0)) ("m" 1 (x 0 2 2 1 0))
                         ("7" 1 (x 0 2 0 2 0)) ("m7" 1 (x 0 2 0 1 0)) ("maj7" 1 (x 0 2 1 2 0))
                         ("sus4" 1 (x 0 2 2 3 0)) ("9" 1 (x 0 -1 0 0 0))
                         ("dim7" 1 (x 0 1 -1 1 x)) ("dim7" 2 (x x 0 1 0 1))
                         ("m7b5" 1 (x 0 1 0 1 x)) ("m7b5" 2 (x x 0 1 1 1))))]
         [root 12])
    (define-values (suffix string offsets) (apply values row))
    (define ch (chord root (chord-quality (parse-chord (string-append "C" suffix))) #f))
    (define fret (modulo (- root (list-ref STANDARD string)) 12))
    (define shape
      (for/list ([o offsets]) (if (symbol? o) o (+ fret o (if (zero? fret) 12 0)))))
    ; Next to the nut another open string may complete them.
    (unless (memv 0 shape)
      (check-not-false (member shape (map voicing-frets (find-voicings ch STANDARD)))
                       (format "~a ~a" (chord-name ch 'american) shape)))))

(test-case "nothing asks for the thumb over the neck"
  (for ([(text shape) (in-hash (hash "F7" '(1 0 1 2 1 1) "Fmaj7" '(1 0 2 2 1 1)
                                     "F6" '(1 0 0 2 1 1) "Fadd9" '(1 0 3 0 1 1)
                                     "F" '(1 0 3 2 1 1) "Bm" '(x 2 0 4 3 2)))])
    (check-false (find-shape text shape) text))
  ; these look alike and are played every day
  (check-not-false (find-shape "D/F#" '(2 0 0 2 3 2)))
  (check-not-false (find-shape "C9" '(x 3 2 3 3 3)))
  (check-not-false (find-shape "F#m7" '(2 0 2 2 2 2))))

(test-case "roots in the bass first, inversions after and only if wanted"
  (for* ([text '("C" "G" "Am" "D7" "F#m7")] [order '(position ease)])
    (let* ([ch (parse-chord text)]
           [all (find-voicings ch STANDARD #:order order)]
           [flags (map voicing-inversion? all)])
      (check-equal? flags (sort flags (lambda (a b) (and (not a) b))))
      (check-true (last flags))
      (for ([v (in-list all)])
        (check-equal? (voicing-inversion? v) (not (= (voicing-bass v) (chord-root ch)))))
      (check-equal? (find-voicings ch STANDARD #:order order #:inversions? #f)
                    (filter-not voicing-inversion? all)))))

(test-case "a chord with a bass note has no inversions"
  (for ([text '("C/G" "C/D" "Am/G" "D/F#")])
    (let ([ch (parse-chord text)])
      (define found (find-voicings ch STANDARD #:inversions? #f))
      (check-true (pair? found))
      (for ([v (in-list found)])
        (check-equal? (voicing-bass v) (chord-bass ch))
        (check-false (voicing-inversion? v))))))

(test-case "a foreign bass sounds only in the bass, unless it is pinned"
  (define (pitches-of-d shape)
    (remove-duplicates
     (for/list ([fret shape] [open STANDARD]
                #:when (and (integer? fret) (= 2 (modulo (+ fret open) 12))))
       (+ fret open))))
  (for ([shape (in-list (shapes "C/D"))])
    (check-equal? (length (pitches-of-d shape)) 1))
  (let ([pinned (shapes "C/D" #:pins '(#f 5 #f #f 3 #f))])
    (check-true (pair? pinned))
    (for ([shape (in-list pinned)])
      (check-equal? (pitches-of-d shape) '(50 62)))))

(test-case "by position the hand moves away from the nut"
  (define (place shape)
    (let ([pressed (filter (lambda (f) (and (integer? f) (> f 0))) shape)])
      (if (null? pressed) 0 (apply min pressed))))
  (let ([places (map place (shapes "D" #:inversions? #f))])
    (check-equal? places (sort places <))))

(test-case "by ease the first shape is the one a guitarist expects"
  (for ([(text shape) (in-hash (hash "C" '(x 3 2 0 1 0) "D" '(x x 0 2 3 2) "E" '(0 2 2 1 0 0)
                                     "F" '(x x 3 2 1 1) "G" '(3 2 0 0 0 3) "A" '(x 0 2 2 2 0)
                                     "B" '(x 2 4 4 4 2) "Am" '(x 0 2 2 1 0) "Dm" '(x x 0 2 3 1)
                                     "Em" '(0 2 2 0 0 0) "Bm" '(x 2 4 4 3 2) "Gm" '(3 5 5 3 3 3)
                                     "Bb" '(x 1 3 3 3 1) "Eb" '(x x 1 3 4 3) "D7" '(x x 0 2 1 2)
                                     "E7" '(0 2 0 1 0 0) "G7" '(3 2 0 0 0 1) "A7" '(x 0 2 0 2 0)
                                     "B7" '(x 2 1 2 0 2) "Cm7" '(x 3 5 3 4 3) "Am6" '(x 0 2 2 1 2)
                                     "E6" '(0 2 2 1 2 0) "Dsus4" '(x x 0 2 3 3) "A9" '(x 0 2 4 2 3)
                                     "Cmaj7" '(x 3 2 0 0 0) "Fmaj7" '(x x 3 2 1 0)
                                     "C/G" '(3 3 2 0 1 0) "D/F#" '(2 0 0 2 3 2)
                                     "G5" '(3 5 5 x x x)))])
    (check-equal? (first (shapes text #:order 'ease)) shape text)))

(test-case "by ease the small F goes before the full barre"
  (let ([easy (shapes "F" #:order 'ease)])
    (check-equal? (first easy) '(x x 3 2 1 1))
    (check-equal? (sort easy string<? #:key (lambda (s) (format "~a" s)))
                  (sort (shapes "F") string<? #:key (lambda (s) (format "~a" s))))
    (check-equal? (first (shapes "C" #:order 'ease)) '(x 3 2 0 1 0))
    (check-equal? (first (shapes "Em" #:order 'ease)) '(0 2 2 0 0 0))))

(test-case "pins are respected"
  (define (check-pins text pins)
    (let ([found (shapes text #:pins pins)])
      (check-true (pair? found) (format "~a ~a" text pins))
      (for ([shape (in-list found)])
        (check-true (andmap (lambda (pin fret) (or (not pin) (equal? pin fret))) pins shape)))))
  (check-pins "C" '(#f 3 #f #f #f #f))
  (check-pins "C" '(#f #f #f #f #f 0))
  (check-pins "C" '(x #f #f #f #f #f))
  (check-pins "C" '(#f 3 #f 0 #f x))
  (check-equal? (shapes "C" #:pins '(x 3 2 0 1 0)) '((x 3 2 0 1 0)))
  ; muting the first string brings back the fragment that x32010 was hiding
  (check-equal? (first (shapes "C" #:pins '(x 3 2 0 1 x))) '(x 3 2 0 1 x)))

(test-case "pins that no shape can satisfy"
  (check-equal? (shapes "C" #:pins '(#f #f #f #f #f 1)) '())     ; F is not in C
  (check-equal? (shapes "C" #:pins '(#f 3 #f #f #f 12)) '())     ; too far apart
  (check-equal? (shapes "C" #:pins '(0 #f x #f #f 0)) '())       ; silent string in the middle
  (check-equal? (shapes "C" #:pins '(x x x x x x)) '())
  (check-equal? (shapes "C" #:pins '(#f #f #f #f #f 12) #:max-fret 10) '())
  (check-exn exn:fail? (lambda () (shapes "C" #:pins '(#f #f)))))

(test-case "the neck ends at the last usable fret"
  (define (highest shape) (apply max 0 (filter integer? shape)))
  (check-equal? (apply max (map highest (shapes "C" #:max-fret 24))) 24)
  (for ([limit '(0 1 5 17)])
    (for ([shape (in-list (shapes "C" #:max-fret limit))])
      (check-true (<= (highest shape) limit)))))

; Every rule, checked from the notes and not from what the search says.
(define (check-playable ch tuning v)
  (define shape (voicing-frets v))
  (define sounding (filter integer? shape))
  (define pressed (filter positive? sounding))
  (define midis (for/list ([f shape] [open tuning] #:when (integer? f)) (+ f open)))
  (define pcs (remove-duplicates (map (lambda (m) (modulo m 12)) midis)))
  (define fifth (modulo (+ 7 (chord-root ch)) 12))
  (define missing (remove* pcs (chord-pcs ch)))
  (define info (format "~a ~a ~a" (chord-name ch 'american) tuning v))
  (check-equal? (length shape) (length tuning) info)
  (check-true (andmap (lambda (pc) (and (memv pc (chord-pcs ch)) #t)) pcs) info)
  (check-true (or (null? missing)
                  (and (equal? missing (list fifth))
                       (< (length tuning) (length (chord-pcs ch)))))
              info)
  (check-true (and (<= (length sounding) (length shape))
                   (equal? sounding ; silent strings only at the edges
                           (takef (dropf shape symbol?) integer?)))
              info)
  (check-equal? (voicing-span v)
                (if (null? pressed) 0 (+ 1 (- (apply max pressed) (apply min pressed)))) info)
  (check-true (<= (voicing-span v) 4) info)
  (check-true (<= (voicing-fingers v) 4) info)
  (define barre (voicing-barre v))
  (cond
    [barre
     (define fret (first barre))
     (define held (drop (take shape (+ 1 (third barre))) (second barre)))
     (check-equal? (first held) fret info)
     (check-equal? (last held) fret info)
     (check-true (andmap (lambda (f) (or (symbol? f) (>= f fret))) (drop shape (second barre))) info)
     (check-equal? (voicing-fingers v)
                   (+ 1 (- (length pressed) (count (lambda (f) (eqv? f fret)) held))) info)]
    [else (check-equal? (voicing-fingers v) (length pressed) info)])
  (check-equal? (voicing-bass v) (modulo (apply min midis) 12) info))

(test-case "all qualities on all roots in several tunings are playable"
  (for* ([name '(standard drop-d dadgad seven-string bass-4 bass-5 ukulele)]
         [quality (in-list QUALITIES)]
         [root 12])
    (let* ([tuning (preset name)]
           [ch (chord root quality #f)]
           [found (find-voicings ch tuning)])
      (check-false (check-duplicates (map voicing-frets found)))
      (unless (< (length tuning) 6)
        (check-true (pair? found) (format "~a in ~a" (chord-name ch 'american) name)))
      (for ([v (in-list found)]) (check-playable ch tuning v)))))

(test-case "the search answers while the user types"
  ; Time of the processor: a busy computer is not a slow search.
  (define (slowest tuning)
    (for*/fold ([worst 0]) ([quality (in-list QUALITIES)] [root 12])
      (let ([start (current-process-milliseconds)])
        (find-voicings (chord root quality #f) tuning #:max-fret 23)
        (max worst (- (current-process-milliseconds) start)))))
  (check-true (< (slowest STANDARD) 200))
  (check-true (< (slowest (preset 'seven-string)) 200))
  (check-true (< (slowest '(28 33 38 40 45 50 55 59 64 69)) 1000)))

(test-case "open strings are not mixed with the hand up the neck, unless asked for"
  (define am (chord 9 'min #f))
  (define (far-open? shape) (and (memv 0 shape) (> (apply max (filter integer? shape)) 4)))
  (define high '(x 0 7 5 5 5))
  (check-false (ormap far-open? (map voicing-frets (find-voicings am STANDARD))))
  (check-not-false (member high (map voicing-frets (find-voicings am STANDARD #:pins '(#f 0 #f #f #f #f)))))
  (check-not-false (member high (map voicing-frets (find-voicings am STANDARD #:keep high)))))

(test-case "a hand wide open does not come first, unless the comfortable one is far away"
  (define (first-of text [tuning STANDARD]) (voicing-frets (first (find-voicings (parse-chord text) tuning))))
  (check-equal? (first-of "Db") '(x 4 6 6 6 4))
  (check-equal? (first-of "Eb") '(x 6 8 8 8 6))
  (check-equal? (first-of "Absus2") '(4 1 1 1 4 4))
  (check-equal? (first-of "Db" '(67 60 64 69)) '(1 1 1 4))
  ; It is only moved.
  (define shapes (map voicing-frets (find-voicings (parse-chord "G#m") STANDARD)))
  (check-equal? (second shapes) '(4 2 1 4 4 4)))
