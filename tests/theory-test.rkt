#lang racket/base

(require rackunit
         racket/list
         "../src/include/BASE.rkt"
         "../src/include/THEORY.rkt")

(define (check-parses expected . texts)
  (for ([text (in-list texts)])
    (check-equal? (parse-chord text) expected text)))

(define (names . texts)
  (for/list ([text (in-list texts)]) (chord-name (parse-chord text) 'american)))

(define (spelled text [notation 'american])
  (let ([ch (parse-chord text)])
    (for/list ([pc (in-list (chord-pcs ch))]) (note-name pc notation #:chord ch))))

(test-case "a chord over its own root is the plain chord"
  (check-equal? (chord 0 'maj 0) (chord 0 'maj #f))
  (check-equal? (chord 12 'maj -5) (chord 0 'maj 7)))

(test-case "there are sixteen qualities, in order"
  (check-equal? QUALITIES
                '(maj min |7| maj7 m7 sus2 sus4 dim aug |6| m6 add9 |5| m7b5 dim7 |9|)))

(test-case "the same chord in every common writing"
  (check-parses (chord 9 'min #f)
                "Am" "am" "lam" "Lam" "LAm" "la menor" "La Menor" "LA MENOR" "A minor"
                "A min" "A-" "Ami" "  la   m " "a m")
  (check-parses (chord 10 'maj #f)
                "Bb" "bb" "BB" "B♭" "sib" "Sib" "SIB" "a#" "A♯" "la#" "si bemol" "La sostenido"
                "sib mayor" "si bemol mayor")
  (check-parses (chord 10 'min #f) "A#m" "Bbm" "La#m" "Sibm" "bbm" "si bemol menor")
  (check-parses (chord 6 'm7 #f) "F#m7" "f#m7" "Gbm7" "fa#m7" "Solbm7" "F#-7" "fa sostenido menor 7"))

(test-case "Latin names win over American letters, but not at any price"
  (check-parses (chord 0 'maj #f) "C" "c" "Do" "do" "DO" "do mayor" "CM")
  (check-parses (chord 2 'dim #f) "Ddim" "ddim" "D°" "Dº" "Redim" "re disminuido")
  (check-parses (chord 5 'add9 #f) "Fadd9" "fadd9" "Faadd9" "Fa add9" "F(add9)" "F(9)")
  (check-parses (chord 5 'aug #f) "Faug" "Faaug" "F+" "F(#5)" "fa aumentado")
  (check-parses (chord 5 'maj #f) "F" "Fa" "fa")
  (check-parses (chord 4 'maj #f) "E" "Mi" "mi" "Fab" "Fb")
  (check-parses (chord 4 'min #f) "Mim" "mim" "Em" "Emi")
  (check-parses (chord 11 'min #f) "Sim" "sim" "Bm" "si menor")
  (check-parses (chord 6 'maj #f) "Solb" "Gb" "F#" "Fa#" "sol bemol")
  (check-parses (chord 7 'maj #f) "Sol" "G" "sol")
  (check-parses (chord 0 'min #f) "Dom" "Cm" "do menor")
  (check-parses (chord 11 'maj #f) "B" "b" "Si" "Cb" "Dob"))

(test-case "M is major and m is minor"
  (check-parses (chord 0 'maj7 #f) "CM7" "Cmaj7" "CMaj7" "CMAJ7" "C7M" "CΔ" "C△7" "DoM7" "Domaj7"
                "do mayor séptima")
  (check-parses (chord 0 'm7 #f) "Cm7" "cm7" "Cmin7" "C-7" "Dom7" "do menor 7" "do menor séptima")
  (check-parses (chord 0 '|7| #f) "C7" "c7" "Do7" "do séptima" "do septima" "C dom7"))

(test-case "every other quality"
  (check-parses (chord 2 'sus4 #f) "Dsus4" "Dsus" "Resus4" "D4" "re sus 4")
  (check-parses (chord 9 'sus2 #f) "Asus2" "Lasus2")
  (check-parses (chord 0 '|6| #f) "C6" "Do6")
  (check-parses (chord 0 'm6 #f) "Cm6" "Dom6")
  (check-parses (chord 0 'dim #f) "Cdim" "C°" "Co" "Cm(b5)")
  (check-parses (chord 0 '|5| #f) "C5" "Do5")
  (check-parses (chord 6 '|5| #f) "Gb5" "F#5")
  (check-parses (chord 1 '|5| #f) "C#5")
  (check-parses (chord 0 'aug #f) "C(#5)" "C #5" "Caug")
  (check-parses (chord 11 'm7b5 #f) "Bm7b5" "Bm7(b5)" "Bø" "BØ" "Sim7b5" "Bm7-5")
  (check-parses (chord 11 'dim7 #f) "Bdim7" "B°7" "Bo7" "Sidim7")
  (check-parses (chord 0 '|9| #f) "C9" "Do9" "C7/9" "C7(9)"))

(test-case "extensions said in Spanish"
  (for ([row (in-list '(("do séptima mayor" "Cmaj7") ("do mayor séptima" "Cmaj7")
                        ("si disminuido séptima" "Bdim7") ("Do sexta" "C6") ("la menor sexta" "Am6")
                        ("re quinta" "D5") ("C2" "Csus2") ("do séptima" "C7")))])
    (check-equal? (parse-chord (car row)) (parse-chord (cadr row)) (car row))))

(test-case "chords with a bass note"
  (check-parses (chord 0 'maj 7) "C/G" "c/g" "Do/Sol" "do / sol" "C/Sol" "C / G")
  (check-parses (chord 0 'maj 2) "C/D" "Do/Re")
  (check-parses (chord 9 'min 7) "Am/G" "lam/sol" "la menor / sol")
  (check-parses (chord 2 'maj 6) "D/F#" "Re/Fa#" "D/Gb" "re/fa sostenido")
  (check-parses (chord 0 'maj 10) "C/Bb" "C/bb" "Do/Sib")
  (check-parses (chord 0 '|9| 4) "C9/E" "C7/9/E")
  (check-parses (chord 0 'maj #f) "C/C" "Do/C"))

(test-case "nonsense is not a chord"
  (for ([text (in-list '("" " " "H" "dim" "m" "7" "#" "/" "C/" "/G" "C/H" "C//G" "C/G/E" "C6/9"
                         "Cxyz" "hola" "Do re mi" "Sida" "C##" "C13" "C7#9" "Dod" "la la" "C b5"
                         "Am7x" "λ" "\0"))])
    (check-false (parse-chord text) text)))

(test-case "every name that the program writes can be read back"
  (for* ([root 12] [quality (in-list QUALITIES)] [bass (cons #f (range 12))]
         [notation '(american latin)])
    (let ([ch (chord root quality bass)])
      (check-equal? (parse-chord (chord-name ch notation)) ch))))

(test-case "notes of the chords"
  (define (pcs text) (chord-pcs (parse-chord text)))
  (check-equal? (pcs "C") '(0 4 7))
  (check-equal? (pcs "Am") '(9 0 4))
  (check-equal? (pcs "G7") '(7 11 2 5))
  (check-equal? (pcs "Fmaj7") '(5 9 0 4))
  (check-equal? (pcs "Bdim7") '(11 2 5 8))
  (check-equal? (pcs "Bm7b5") '(11 2 5 9))
  (check-equal? (pcs "C9") '(0 4 7 10 2))
  (check-equal? (pcs "E5") '(4 11))
  (check-equal? (pcs "C/G") '(0 4 7))
  (check-equal? (pcs "C/D") '(0 4 7 2)))

(test-case "chord names"
  (check-equal? (chord-name (chord 9 'min #f) 'american) "Am")
  (check-equal? (chord-name (chord 9 'min #f) 'latin) "Lam")
  (check-equal? (chord-name (chord 9 'min #f) 'both) "Am · Lam")
  (check-equal? (chord-name (chord 0 'maj 7) 'both) "C/G · Do/Sol")
  (check-equal? (names "a#" "d#" "gb" "dbm" "g#" "abm" "db" "A#m7" "la#")
                '("Bb" "Eb" "F#" "C#m" "Ab" "G#m" "Db" "Bbm7" "Bb"))
  (check-equal? (names "Cmaj7" "Cm7b5" "Cdim7" "C5" "C9" "Csus4" "Cadd9" "Cm6")
                '("Cmaj7" "Cm7b5" "Cdim7" "C5" "C9" "Csus4" "Cadd9" "Cm6")))

(test-case "the bass is spelled like the chord"
  (check-equal? (names "D/F#" "D/Gb" "C/A#" "Gm/A#" "Am/G#" "Am/F#" "E/G#" "Cm/Eb" "C7/Bb" "F/A")
                '("D/F#" "D/F#" "C/Bb" "Gm/Bb" "Am/G#" "Am/F#" "E/G#" "Cm/Eb" "C7/Bb" "F/A")))

(test-case "each note takes the letter that the chord gives it"
  (check-equal? (spelled "C7") '("C" "E" "G" "Bb"))
  (check-equal? (spelled "A") '("A" "C#" "E"))
  (check-equal? (spelled "Cm") '("C" "Eb" "G"))
  (check-equal? (spelled "B") '("B" "D#" "F#"))
  (check-equal? (spelled "Fm") '("F" "Ab" "C"))
  (check-equal? (spelled "Caug") '("C" "E" "G#"))
  (check-equal? (spelled "Cdim") '("C" "Eb" "Gb"))
  (check-equal? (spelled "G#m") '("G#" "B" "D#"))
  (check-equal? (spelled "Eb9") '("Eb" "G" "Bb" "Db" "F"))
  (check-equal? (spelled "Sib" 'latin) '("Sib" "Re" "Fa"))
  ; double flats are written as the note that everybody knows
  (check-equal? (spelled "Cdim7") '("C" "Eb" "Gb" "A")))

(test-case "the notes of a chord never share a letter or carry two accidentals"
  (for* ([root 12] [quality (in-list QUALITIES)])
    (let* ([ch (chord root quality #f)]
           [notes (for/list ([pc (in-list (chord-pcs ch))]) (note-name pc 'american #:chord ch))])
      (check-true (andmap (lambda (s) (<= (string-length s) 2)) notes))
      (unless (memq quality '(dim7 aug)) ; double accidentals are simplified there
        (check-false (check-duplicates (map (lambda (s) (string-ref s 0)) notes))
                     (format "~a" notes))))))

(test-case "notes without a chord"
  (check-equal? (note-name 10 'american) "Bb")
  (check-equal? (note-name 6 'american) "F#")
  (check-equal? (note-name 5 'latin) "Fa")
  (check-equal? (note-name 7 'both) "G")
  (check-equal? (note-name 12 'american) "C")
  (check-equal? (note-name 5 'latin #:chord (parse-chord "C")) "Fa"))

(test-case "what each note does in the chord"
  (define (roles text)
    (let ([ch (parse-chord text)])
      (for/list ([pc (in-list (chord-pcs ch))]) (note-role pc ch))))
  (define (labels text)
    (let ([ch (parse-chord text)])
      (for/list ([pc (in-list (chord-pcs ch))]) (role-label pc ch))))
  (check-equal? (roles "C7") '(root third fifth seventh))
  (check-equal? (labels "C7") '("T" "3" "5" "b7"))
  (check-equal? (labels "Cmaj7") '("T" "3" "5" "7"))
  (check-equal? (labels "Cm7b5") '("T" "b3" "b5" "b7"))
  (check-equal? (roles "Cdim7") '(root third fifth seventh))
  (check-equal? (labels "Cdim7") '("T" "b3" "b5" "bb7"))
  (check-equal? (labels "Caug") '("T" "3" "#5"))
  (check-equal? (roles "Csus4") '(root extra fifth))
  (check-equal? (labels "Csus4") '("T" "4" "5"))
  (check-equal? (labels "Csus2") '("T" "2" "5"))
  (check-equal? (labels "Cm6") '("T" "b3" "5" "6"))
  (check-equal? (labels "C9") '("T" "3" "5" "b7" "9"))
  (check-equal? (labels "Cadd9") '("T" "3" "5" "9"))
  (check-equal? (roles "C/F#") '(root third fifth extra))
  (check-equal? (labels "C/F#") '("T" "3" "5" "B"))
  (check-equal? (labels "C/G") '("T" "3" "5"))
  (check-false (note-role 5 (parse-chord "C")))
  (check-false (role-label 5 (parse-chord "C"))))

(test-case "transposing moves the root and the bass"
  (check-equal? (transpose-chord (parse-chord "G") 2) (parse-chord "A"))
  (check-equal? (transpose-chord (parse-chord "D/F#") -2) (parse-chord "C/E"))
  (check-equal? (transpose-chord (parse-chord "Bm") 1) (parse-chord "Cm")))

(test-case "a sharp or a flat may be written apart, and the words in the feminine"
  (for ([pair (in-list '(("si b" "Bb") ("la b" "Ab") ("do # m" "C#m") ("la b m7" "Abm7")
                         ("do aumentada" "Caug") ("do disminuida" "Cdim") ("do suspendida" "Csus4")
                         ; These were already something else.
                         ("do #5" "Caug") ("Do b" "B")))])
    (check-equal? (parse-chord (car pair)) (parse-chord (cadr pair)) (car pair)))
  (check-false (parse-chord "C b9")))
