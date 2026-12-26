#lang racket/base

(require racket/list
         racket/string
         "BASE.rkt")

(provide QUALITIES
         chord-intervals
         chord-pcs
         parse-chord
         chord-name
         note-name
         note-role
         role-label
         transpose-chord)

; CHORD TABLE
;;;;;;;;;;;;;;

; Each quality: symbol, suffix shown after the root, and its notes as
; (semitones role label letter-steps), root first. The letter steps say which
; letter spells the note: the seventh of C is some kind of B, never an A#.
(define CHORD_TABLE
  (let ([root       '(0 root "T" 0)]
        [third      '(4 third "3" 2)]
        [flat-third '(3 third "b3" 2)]
        [fifth      '(7 fifth "5" 4)]
        [flat-fifth '(6 fifth "b5" 4)]
        [seventh    '(10 seventh "b7" 6)]
        [sixth      '(9 extra "6" 5)]
        [ninth      '(14 extra "9" 1)])
    (list
     (list 'maj  ""     root third fifth)
     (list 'min  "m"    root flat-third fifth)
     (list '|7|  "7"    root third fifth seventh)
     (list 'maj7 "maj7" root third fifth '(11 seventh "7" 6))
     (list 'm7   "m7"   root flat-third fifth seventh)
     (list 'sus2 "sus2" root '(2 extra "2" 1) fifth)
     (list 'sus4 "sus4" root '(5 extra "4" 3) fifth)
     (list 'dim  "dim"  root flat-third flat-fifth)
     (list 'aug  "aug"  root third '(8 fifth "#5" 4))
     (list '|6|  "6"    root third fifth sixth)
     (list 'm6   "m6"   root flat-third fifth sixth)
     (list 'add9 "add9" root third fifth ninth)
     (list '|5|  "5"    root fifth)
     (list 'm7b5 "m7b5" root flat-third flat-fifth seventh)
     (list 'dim7 "dim7" root flat-third flat-fifth '(9 seventh "bb7" 6))
     (list '|9|  "9"    root third fifth seventh ninth))))

(define QUALITIES (map first CHORD_TABLE))

(define (quality-suffix quality) (second (assq quality CHORD_TABLE)))
(define (quality-tones quality) (cddr (assq quality CHORD_TABLE)))

; Semitones above the root. The ninth is 14: it lies above the octave.
(define (chord-intervals quality)
  (map first (quality-tones quality)))

; Pitch classes of the chord, root first; a bass note from outside goes last.
(define (chord-pcs ch)
  (let ([pcs (for/list ([i (in-list (chord-intervals (chord-quality ch)))])
               (modulo (+ (chord-root ch) i) 12))]
        [bass (chord-bass ch)])
    (if (and bass (not (memv bass pcs)))
        (append pcs (list bass))
        pcs)))

(define (transpose-chord ch semitones)
  (chord (+ (chord-root ch) semitones)
         (chord-quality ch)
         (and (chord-bass ch) (+ (chord-bass ch) semitones))))

; The table entry for a pitch class, or #f when it is not part of the quality.
(define (chord-tone pc ch)
  (let ([interval (modulo (- pc (chord-root ch)) 12)])
    (for/first ([tone (in-list (quality-tones (chord-quality ch)))]
                #:when (= interval (modulo (first tone) 12)))
      tone)))

(define (foreign-bass? pc ch)
  (and (chord-bass ch) (= (modulo pc 12) (chord-bass ch))))

(define (note-role pc ch)
  (cond
    [(chord-tone pc ch) => second]
    [(foreign-bass? pc ch) 'extra]
    [else #f]))

(define (role-label pc ch)
  (cond
    [(chord-tone pc ch) => third]
    [(foreign-bass? pc ch) "B"]
    [else #f]))

; SPELLING
;;;;;;;;;;;

(define LETTER_PCS   (vector 0 2 4 5 7 9 11))
(define LETTER_NAMES (vector "C" "D" "E" "F" "G" "A" "B"))
(define LATIN_NAMES  (vector "Do" "Re" "Mi" "Fa" "Sol" "La" "Si"))

; A spelling is (cons letter-index accidental), the accidental in semitones.
; Usual spelling of each pitch class when no chord gives a context.
(define USUAL_SPELLINGS
  (vector '(0 . 0) '(0 . 1) '(1 . 0) '(2 . -1) '(2 . 0) '(3 . 0)
          '(3 . 1) '(4 . 0) '(4 . 1) '(5 . 0) '(6 . -1) '(6 . 0)))

(define (spelling->string spelling notation)
  (string-append
   (vector-ref (if (eq? notation 'latin) LATIN_NAMES LETTER_NAMES) (car spelling))
   (case (cdr spelling) [(1) "#"] [(-1) "b"] [else ""])))

; The usual name of a root depends on the chord: C#m but Db, G#m but Ab.
(define (root-spelling ch)
  (let ([quality (chord-quality ch)])
    (case (chord-root ch)
      [(1) (if (memq quality '(min m7 m6 dim m7b5 dim7 |5|)) '(0 . 1) '(1 . -1))]
      [(3) (if (memq quality '(dim m7b5 dim7)) '(1 . 1) '(2 . -1))]
      [(8) (if (memq quality '(min m7 m6 dim m7b5 dim7 |5|)) '(4 . 1) '(5 . -1))]
      [else (vector-ref USUAL_SPELLINGS (chord-root ch))])))

; Letter steps above the root for notes that are not in the chord.
(define FOREIGN_STEPS (vector 0 1 1 2 2 3 3 4 5 5 6 6))

(define (chord-spelling pc ch)
  (let* ([root   (root-spelling ch)]
         [tone   (chord-tone pc ch)]
         [steps  (if tone
                     (fourth tone)
                     (vector-ref FOREIGN_STEPS (modulo (- pc (chord-root ch)) 12)))]
         [letter (modulo (+ (car root) steps) 7)]
         [accidental (- (modulo (+ 6 (- pc (vector-ref LETTER_PCS letter))) 12) 6)]
         [usual  (vector-ref USUAL_SPELLINGS pc)])
    (cond
      ; Nobody reads Bbb or F## on a neck: show A and G.
      [(> (abs accidental) 1) usual]
      ; Cb or E# only make sense as members of the chord.
      [(and (not tone) (zero? (cdr usual))) usual]
      [else (cons letter accidental)])))

; Inside the dots there is room for one name, so 'both means the American one.
(define (note-name pc notation #:chord [ch #f])
  (let ([pc (modulo pc 12)])
    (spelling->string (if ch (chord-spelling pc ch) (vector-ref USUAL_SPELLINGS pc))
                      notation)))

; After the slash a white key keeps its plain name: Ddim7/B and not Ddim7/Cb.
(define (bass-name ch notation)
  (let ([usual (vector-ref USUAL_SPELLINGS (chord-bass ch))])
    (if (zero? (cdr usual))
        (spelling->string usual notation)
        (note-name (chord-bass ch) notation #:chord ch))))

(define (chord-name ch notation)
  (if (eq? notation 'both)
      (string-append (chord-name ch 'american) " · " (chord-name ch 'latin))
      (string-append (note-name (chord-root ch) notation #:chord ch)
                     (quality-suffix (chord-quality ch))
                     (if (chord-bass ch)
                         (string-append "/" (bass-name ch notation))
                         ""))))

; READING
;;;;;;;;;;

; Suffixes where M (major) and m (minor) are different chords.
(define EXACT_SUFFIXES
  (hash "" 'maj "M" 'maj "m" 'min "-" 'min
        "M7" 'maj7 "7M" 'maj7 "Δ" 'maj7 "Δ7" 'maj7
        "m7" 'm7 "-7" 'm7 "M6" '|6| "m6" 'm6 "-6" 'm6
        "mb5" 'dim "m7b5" 'm7b5 "m7-5" 'm7b5 "-7b5" 'm7b5 "ø" 'm7b5 "ø7" 'm7b5
        "(9)" 'add9))

; Suffixes that mean the same in any case.
(define WORD_SUFFIXES
  (hash "maj" 'maj "ma" 'maj "major" 'maj "mayor" 'maj
        "min" 'min "mi" 'min "minor" 'min "menor" 'min
        "7" '|7| "dom7" '|7| "septima" '|7|
        "septimamayor" 'maj7 "mayorseptimamayor" 'maj7 "menorsexta" 'm6
        "maj7" 'maj7 "ma7" 'maj7 "major7" 'maj7 "mayor7" 'maj7 "mayorseptima" 'maj7
        "min7" 'm7 "mi7" 'm7 "minor7" 'm7 "menor7" 'm7 "menorseptima" 'm7
        "sus2" 'sus2 "sus4" 'sus4 "sus" 'sus4 "suspendido" 'sus4 "suspendida" 'sus4
        "suspendido4" 'sus4 "suspendida4" 'sus4 "suspendido2" 'sus2 "suspendida2" 'sus2 "4" 'sus4 "2" 'sus2
        "dim" 'dim "°" 'dim "o" 'dim "diminished" 'dim "disminuido" 'dim "disminuida" 'dim
        "aug" 'aug "+" 'aug "#5" 'aug "+5" 'aug "5+" 'aug
        "augmented" 'aug "aumentado" 'aug "aumentada" 'aug
        "6" '|6| "maj6" '|6| "add6" '|6| "mayor6" '|6| "sexta" '|6| "mayorsexta" '|6|
        "min6" 'm6 "mi6" 'm6 "minor6" 'm6 "menor6" 'm6
        "add9" 'add9 "add2" 'add9
        "5" '|5| "quinta" '|5|
        "min7b5" 'm7b5 "mi7b5" 'm7b5 "menor7b5" 'm7b5 "semidisminuido" 'm7b5
        "semidisminuida" 'm7b5
        "dim7" 'dim7 "°7" 'dim7 "o7" 'dim7 "disminuido7" 'dim7 "disminuida7" 'dim7
        "disminuidoseptima" 'dim7 "disminuidaseptima" 'dim7 "septimadisminuida" 'dim7
        "9" '|9| "7/9" '|9| "79" '|9| "novena" '|9|))

(define NOTE_PCS
  (hash "c" 0 "d" 2 "e" 4 "f" 5 "g" 7 "a" 9 "b" 11
        "do" 0 "re" 2 "mi" 4 "fa" 5 "sol" 7 "la" 9 "si" 11))

; One way of writing each symbol, and no accents.
(define (clean-text str)
  (list->string
   (for*/list ([c (in-string (string-normalize-nfd str))]
               #:unless (char<=? #\u0300 c #\u036F))
     (case c
       [(#\♯) #\#]
       [(#\♭) #\b]
       [(#\º #\˚) #\°]
       [(#\Ø) #\ø]
       [(#\− #\–) #\-]
       [(#\△ #\∆) #\Δ]
       [else (if (char-whitespace? c) #\space c)]))))

(define (remove-chars str pattern) (regexp-replace* pattern str ""))

(define (suffix->quality str)
  (let ([plain (remove-chars str #rx"[()]")])
    (or (hash-ref EXACT_SUFFIXES str #f)
        (hash-ref EXACT_SUFFIXES plain #f)
        (hash-ref WORD_SUFFIXES (string-downcase plain) #f))))

; Every way of reading a note at the start of the text, longest first, as
; (cons pc rest). There may be several: "Fadd9" is not Fa followed by "dd9".
(define (note-readings str)
  (for*/list ([root-rx (in-list '(#px"^(?i:sol|do|re|mi|fa|la|si)" #px"^[a-gA-G]"))]
              [root (in-value (regexp-match root-rx str))]
              #:when root
              [after (in-value (substring str (string-length (car root))))]
              [accidental-rx (in-list '(#px"^ *(?i:sostenido|sharp|bemol|flat)" #px"^[#bB]" #px"^"
                                         ; "si b", "do # m". It goes last: "do #5" is Caug.
                                         #px"^ +[#bB](?=[ /mM]|$)"))]
              [accidental (in-value (regexp-match accidental-rx after))]
              #:when accidental)
    (let ([mark (string-downcase (string-trim (car accidental)))])
      (cons (modulo (+ (hash-ref NOTE_PCS (string-downcase (car root)))
                       (cond [(member mark '("#" "sostenido" "sharp")) 1]
                             [(member mark '("b" "bemol" "flat")) -1]
                             [else 0]))
                    12)
            (substring after (string-length (car accidental)))))))

(define (parse-note str)
  (for/first ([reading (in-list (note-readings str))]
              #:when (string=? (cdr reading) ""))
    (car reading)))

(define (parse-chord str)
  (for/or ([reading (in-list (note-readings (string-trim (clean-text str))))])
    (let* ([root (car reading)]
           [rest (cdr reading)]
           [suffix (remove-chars rest #rx" ")]
           [slash (regexp-match #rx"^(.*)/([^/]*)$" rest)])
      (cond
        [(suffix->quality suffix)
         => (lambda (quality) (chord root quality #f))]
        [slash
         (let ([quality (suffix->quality (remove-chars (second slash) #rx" "))]
               [bass (parse-note (string-trim (third slash)))])
           (and quality bass (chord root quality bass)))]
        [else #f]))))
