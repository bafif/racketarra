#lang racket/base

(require rackunit
         racket/list
         "../src/include/BASE.rkt"
         "../src/include/MODEL.rkt"
         "../src/include/NAMING.rkt"
         "../src/include/NECK.rkt"
         "../src/include/SEQUENCE.rkt"
         "../src/include/SETTINGS.rkt"
         "../src/include/THEORY.rkt"
         "../src/include/VOICINGS.rkt")

(define START (make-model (default-settings)))
(define UKULELE '(67 60 64 69))

(define (with m . changes)
  (update-settings m (apply hash-set* (model-settings m) changes)))
(define (search text [m START]) (set-search m text))
; clicks: (string fret) ...
(define (click m . clicks)
  (for/fold ([m m]) ([c (in-list clicks)]) (click-neck m (first c) (second c))))
(define (name m) (let ([ch (current-chord m)]) (and ch (chord-name ch 'american))))
(define (names m) (map (lambda (n) (chord-name (naming-chord n) 'american)) (shape-names m)))
(define (variant-count m) (length (model-variants m)))
(define (saved-names m)
  (for/list ([e (in-list (sequence-entries (model-seq m)))])
    (and (entry-chord e) (chord-name (entry-chord e) 'american))))
(define (dots m style)
  (for/list ([d (in-list (neck-markers m))] #:when (eq? (marker-style d) style))
    (list (marker-string d) (marker-fret d) (marker-label d))))

(define A-MINOR '((4 1) (3 2) (2 2) (1 0) (5 0)))
(define C-SIXTH '((1 3) (2 2) (3 2) (4 1))) ; C E A C

; SEARCHING

(test-case "the search box decides what a click does"
  (check-eq? (model-mode START) 'build)
  (check-eq? (model-mode (search "  ")) 'build)
  (check-eq? (model-mode (search "Am")) 'search)
  (check-eq? (model-mode (search "xyz")) 'unknown)
  (check-equal? (model-message START) '(build))
  (check-equal? (model-message (search "Am")) '(pin))
  (check-equal? (model-message (search " xyz ")) '(unknown "xyz"))
  (check-equal? (search "xyz") (click (search "xyz") '(0 3))))

(test-case "searching shows the first variant and the arrows move along the list"
  (define m (search "Am"))
  (check-equal? (current-shape m) '(x 0 2 2 1 0))
  (check-equal? (model-index m) 0)
  (check-equal? (step-variant m -1) m)
  (check-equal? (model-index (step-variant m 1)) 1)
  (define last-one (select-variant m 9999))
  (check-equal? (model-index last-one) (sub1 (variant-count m)))
  (check-equal? (step-variant last-one 1) last-one)
  (check-equal? (select-variant last-one 0) m)
  (check-equal? (step-variant START 1) START))

(test-case "another way of writing the same chord does not move the neck"
  (define m (step-variant (search "Am") 3))
  (check-equal? (current-shape (search "la menor" m)) (current-shape m))
  (check-equal? (model-index (search "Em" m)) 0))

(test-case "an inversion is named after its bass"
  (define m (search "C"))
  (define inverted (select-variant m (index-where (model-variants m) voicing-inversion?)))
  (check-equal? (name m) "C")
  (check-regexp-match #rx"^C/[EG]$" (name inverted))
  (check-false (ormap voicing-inversion? (model-variants (with m 'inversions? #f)))))

(test-case "the easy order starts with the easy F"
  (check-equal? (current-shape (search "F")) '(1 3 3 2 1 1))
  (check-equal? (current-shape (search "F" (with START 'variant-mode 'ease))) '(x x 3 2 1 1)))

; PINS

(test-case "pins leave the variants that go through them"
  (define m (search "Am"))
  (define one (click m '(4 1)))
  (define two (click one '(5 0)))
  (check-true (<= 1 (variant-count two) (variant-count one)))
  (check-true (< (variant-count one) (variant-count m)))
  (for ([v (in-list (model-variants two))])
    (check-equal? (drop (voicing-frets v) 4) '(1 0)))
  (check-equal? (model-message two) '(pinned))
  (check-equal? (dots two 'pinned) '((4 1 "C") (5 0 "E")))
  (check-equal? (click two '(5 0)) one)
  (check-equal? (variant-count (release-all two)) (variant-count m))
  (check-false (anything-marked? (release-all two))))

(test-case "a pin on another fret of the same string moves the finger"
  (check-equal? (model-pins (click (search "Am") '(4 1) '(4 5))) '(#f #f #f #f 5 #f)))

(test-case "the variant on show stays when the new pin allows it"
  (define m (select-variant (search "Am") 5))
  (define shape (current-shape m))
  (define string (index-where shape number?))
  (check-equal? (current-shape (click m (list string (list-ref shape string)))) shape))

(test-case "a string can be pinned as silent"
  (define m (click (search "G") '(0 x)))
  (check-equal? (neck-pinned-mutes m) '(0))
  (check-false (memv 0 (neck-mutes m)))
  (check-true (andmap (lambda (v) (eq? (first (voicing-frets v)) 'x)) (model-variants m))))

(test-case "pins stay from one chord to the next, even through an empty box"
  ; C and Am share two fingers: with them held, Am moves only one.
  (define m (search "Am" (search "" (click (search "C") '(4 1) '(2 2) '(1 0)))))
  (check-equal? (current-shape m) '(x 0 2 2 1 0)))

(test-case "a pin outside the chord is explained and another chord is offered"
  (define m (click (search "C") '(5 1)))
  (check-equal? (variant-count m) 0)
  (check-false (current-shape m))
  (check-equal? (model-message m)
                (list 'foreign 5 (parse-chord "C") (parse-chord "Csus4")))
  (check-equal? (dots m 'foreign) '((5 1 "F")))
  (check-false (can-save-chord? m))
  ; Taking the offer keeps the finger where it was.
  (define taken (search "Csus4" m))
  (check-true (positive? (variant-count taken)))
  (check-equal? (last (current-shape taken)) 1))

(test-case "pins that no hand can hold together leave an empty list with its reason"
  (define m (click (search "C") '(0 3) '(5 12)))
  (check-equal? (variant-count m) 0)
  (check-equal? (model-message m) '(none-pinned)))

; BUILDING

(test-case "the name shows up while the position is being marked"
  (check-false (current-shape START))
  (define one (click START (first A-MINOR)))
  (check-equal? (names one) '())
  (check-equal? (sounding-midis one) '(60))
  (check-equal? (name (click START '(2 2) '(3 2) '(4 1))) "Am/E")
  (define m (apply click START A-MINOR))
  (check-equal? (name m) "Am")
  (check-equal? (current-shape m) '(x 0 2 2 1 0))
  (check-equal? (sounding-midis m) '(45 52 57 60 64)))

(test-case "a second click takes the finger off"
  (check-equal? (click START '(2 2) '(2 2)) START))

(test-case "a string crossed out is silent, and is not enough to have a position"
  (define crossed (click START '(0 x)))
  (check-equal? (neck-mutes crossed) '(0))
  (check-true (anything-marked? crossed))
  (check-false (can-save-chord? crossed))
  (check-equal? (current-shape (click crossed '(1 3))) '(x 3 x x x x))
  (check-equal? (neck-mutes (click crossed '(1 3))) '(0)))

(test-case "the root in the bass goes first and another name can be promoted"
  (define m (apply click START (append C-SIXTH '((5 3))))) ; C E A C G
  (check-equal? (names m) '("C6" "Am7/C"))
  (define promoted (promote-name m (parse-chord "Am7/C")))
  (check-equal? (names promoted) '("Am7/C" "C6"))
  (check-equal? (saved-names (save-chord promoted)) '("Am7/C"))
  (check-equal? (names (click promoted '(5 3) '(5 3))) '("C6" "Am7/C")))

(test-case "a name goes to the search box and the position stays on the neck"
  (define m (search-chord (apply click START A-MINOR) (parse-chord "Am")))
  (check-eq? (model-mode m) 'search)
  (check-equal? (model-text m) "Am")
  (check-equal? (current-shape m) '(x 0 2 2 1 0))
  ; And emptying the box brings the built position back.
  (check-equal? (current-shape (search "" m)) '(x 0 2 2 1 0))
  (check-equal? (model-text (search-chord (with START 'notation 'latin) (parse-chord "Am"))) "Lam"))

; DOTS

(test-case "a small position is not swapped for the big one that has it"
  (define G5 (click START '(0 3) '(1 5) '(2 5)))
  (check-equal? (name G5) "G5")
  (check-equal? (current-shape (search-chord G5 (current-chord G5))) '(3 5 5 x x x))
  (define small (click START '(1 3) '(2 2) '(3 0) '(4 1)))
  (define searched (search-chord small (current-chord small)))
  (check-equal? (current-shape searched) '(x 3 2 0 1 x))
  (check-equal? (variant-count searched) (add1 (variant-count (search "C")))))

(test-case "a ukulele chord goes to the search box and back"
  (define uke (with START 'tuning UKULELE))
  (define f (click uke '(0 2) '(1 0) '(2 1) '(3 0)))
  (check-equal? (names f) '("F"))
  (check-equal? (current-shape (search-chord f (current-chord f))) '(2 0 1 0))
  (check-equal? (current-shape (search "Am" (with uke 'inversions? #f))) '(2 0 0 0))
  (check-equal? (name (search "Am" uke)) "Am"))

(test-case "the map shows every note of the chord once"
  (define m (search "C"))
  (define places (map (lambda (d) (cons (marker-string d) (marker-fret d))) (neck-markers m)))
  (check-false (check-duplicates places))
  (define all
    (for*/list ([(open string) (in-indexed '(40 45 50 55 59 64))] [fret (in-range 25)]
                #:when (memv (modulo (+ open fret) 12) '(0 4 7)))
      (cons string fret)))
  (check-equal? (sort places < #:key (lambda (p) (+ (* 100 (car p)) (cdr p)))) all)
  (check-equal? (dots m 'voicing) '((1 3 "C") (2 2 "E") (3 0 "G") (4 1 "C") (5 0 "E")))
  (check-equal? (neck-mutes m) '(0)))

(test-case "dots can say the role of the note"
  (check-equal? (map third (dots (search "Am" (with START 'dot-label 'function)) 'voicing))
                '("T" "5" "T" "b3" "5"))
  ; There is no role without a chord, so the note is written.
  (check-equal? (dots (click (with START 'dot-label 'function) '(2 2)) 'voicing) '((2 2 "E")))
  (check-equal? (shape-roles '(x 3 2 0 1 0) '(40 45 50 55 59 64) (parse-chord "C"))
                '(#f root third fifth root third)))

(test-case "the barre of a variant reaches the neck"
  (check-equal? (neck-barre (search "F")) '(1 0 5))
  (check-false (neck-barre START)))

; CAPO AND TUNING

(test-case "with a capo the shape keeps its name and sounds higher"
  (define m (search "G" (with START 'capo 2)))
  (check-equal? (current-shape m) '(3 2 0 0 0 3))
  (check-equal? (chord-name (sounding-chord m) 'american) "A")
  (check-equal? (first (sounding-midis m)) 45)
  (check-false (sounding-chord (search "G")))
  (check-true (for/and ([d (in-list (neck-markers m))]) (<= (marker-fret d) 22))))

(test-case "a capo takes off the marks that no longer fit"
  (define built (click START '(0 24) '(1 12) '(2 x)))
  (check-equal? (model-shape (with built 'capo 5)) '(#f 12 x #f #f #f))
  (define pinned (click (search "E") '(0 24)))
  (check-equal? (model-pins (with pinned 'capo 1)) '(#f #f #f #f #f #f)))

(test-case "another tuning renames the position; another string count clears it"
  (define m (apply click START A-MINOR))
  (check-equal? (model-shape (with m 'tuning '(38 45 50 55 59 64))) (model-shape m))
  (check-equal? (name (with m 'tuning '(38 43 48 53 57 62))) "Gm")
  (define uke (with (click (search "C" m) '(4 1)) 'tuning UKULELE))
  (check-equal? (model-pins uke) '(#f #f #f #f))
  (check-equal? (model-shape uke) '(#f #f #f #f))
  (check-equal? (length (current-shape uke)) 4)
  (check-true (positive? (variant-count uke))))

(test-case "settings that do not change the list keep the variant"
  (define m (step-variant (search "Am") 4))
  (check-equal? (current-shape (with m 'theme 'dark)) (current-shape m))
  (check-equal? (current-shape (with m 'variant-mode 'ease)) (current-shape m)))

; SEQUENCE

(define SONG
  (for/fold ([m START]) ([text (in-list '("G" "D" "Em" "C"))])
    (save-chord (search text m))))

(test-case "chords are saved one after the other"
  (check-equal? (saved-names SONG) '("G" "D" "Em" "C"))
  (check-true (model-dirty? SONG))
  (check-equal? (save-chord START) START)
  ; Two notes have no name, but they can be saved.
  (check-equal? (saved-names (save-chord (click START '(0 3) '(1 5)))) '(#f)))

(test-case "a sequence is dirty only while it differs from its file"
  (define saved (sequence-saved SONG "song.txt"))
  (check-false (model-dirty? saved))
  (check-equal? (model-path saved) "song.txt")
  (define titled (set-title saved "Song"))
  (check-true (model-dirty? titled))
  (check-false (model-dirty? (set-title titled "")))
  (define fresh (new-sequence titled))
  (check-false (model-dirty? fresh))
  (check-false (model-path fresh))
  (check-equal? (saved-names fresh) '()))

(test-case "a saved chord comes back as a variant of its chord"
  (define m (load-entry (search "xyz" SONG) 2))
  (check-equal? (model-text m) "Em")
  (check-equal? (current-shape m) '(0 2 2 0 0 0))
  (check-false (model-dirty? (sequence-saved m "song.txt"))))

(test-case "a saved chord can be changed for another variant in its place"
  (define m (replace-loaded (step-variant (load-entry SONG 1) 1)))
  (check-equal? (saved-names m) '("G" "D" "Em" "C"))
  (check-equal? (entry-shape (second (sequence-entries (model-seq m)))) (current-shape m))
  (check-equal? (model-loaded m) 1)
  ; After another order, or another search, there is nothing to replace.
  (check-false (model-loaded (edit-sequence m (lambda (s) (sequence-move s 1 1)))))
  (check-false (model-loaded (search "A" m)))
  (check-equal? (model-loaded (set-title m "Song")) 1)
  (check-equal? (replace-loaded SONG) SONG))

(test-case "the tuning and the capo of a song leave with it"
  (define DADGAD '(38 45 50 55 57 62))
  (define song (model-seq (save-chord (search "D" (with START 'tuning DADGAD 'capo 3)))))
  (define mine (with START 'capo 1))
  (define (instrument m) (list (setting m 'tuning) (setting m 'capo)))
  (define opened (sequence-opened mine song #f))
  (check-equal? (instrument opened) (list DADGAD 3))
  (check-true (borrowed? opened))
  (check-equal? (hash-ref (lasting-settings opened) 'capo) 1)
  (check-equal? (instrument (new-sequence opened)) (instrument mine))
  (check-false (borrowed? (new-sequence opened)))
  (check-equal? (instrument (sequence-opened opened empty-sequence #f)) (instrument mine))
  ; Also when it was put together here and a chord is touched again.
  (define touched (load-entry (with (save-chord (search "G" (with START 'capo 3))) 'capo 0) 0))
  (check-equal? (setting touched 'capo) 3)
  (check-equal? (setting (new-sequence touched) 'capo) 0)
  ; What is changed by hand stays, and the rest comes back.
  (define changed (with opened 'capo 5))
  (check-equal? (hash-ref (lasting-settings changed) 'capo) 5)
  (check-equal? (instrument (new-sequence changed)) (list (setting mine 'tuning) 5))
  (check-equal? (setting (new-sequence (restore-settings opened (model-settings START))) 'capo) 0))

(test-case "a saved chord brings its tuning and capo"
  (define uke (save-chord (search "F" (with START 'tuning UKULELE 'capo 3))))
  (define back (load-entry (with uke 'tuning '(40 45 50 55 59 64) 'capo 0) 0))
  (check-equal? (setting back 'tuning) UKULELE)
  (check-equal? (setting back 'capo) 3)
  (check-equal? (current-shape back) (current-shape uke)))

(test-case "what the search would not find comes back as a built position"
  (define s
    (string->sequence "C7 x32310\n? x3xxx5\nCadd9 x3203x\nAm7/C x3221x\nD 0-0-0-2-3-2\n"))
  (define m (sequence-opened START s "odd.txt"))
  (for ([e (in-list (sequence-entries s))] [i (in-naturals)])
    (define back (load-entry m i))
    (check-equal? (current-shape back) (entry-shape e))
    (check-equal? (current-chord back) (entry-chord e)))
  (check-eq? (model-mode (load-entry m 0)) 'build)
  (check-true (naming-no-fifth? (first (shape-names (load-entry m 0))))))

(test-case "everything that can be on the neck can be saved and read back"
  (for* ([capo '(0 7 12)] [text '("Am" "C/D" "Bb7" "G#dim7")])
    (define m (select-variant (search text (with START 'capo capo)) 9999))
    (define saved (model-seq (save-chord m)))
    (check-equal? (string->sequence (sequence->string saved)) saved)))

(test-case "changes to the chords are undone and redone, one by one"
  (define (delete m index) (edit-sequence m (lambda (s) (sequence-remove s index))))
  (define m (delete SONG 1))
  (check-equal? (saved-names (undo-edit m)) (saved-names SONG))
  (check-equal? (saved-names (redo-edit (undo-edit m))) (saved-names m))
  (check-equal? (saved-names (undo-edit (undo-edit (delete m 0)))) (saved-names SONG))
  (check-equal? (saved-names (undo-edit (edit-sequence SONG sequence-clear))) (saved-names SONG))
  ; Replacing a chord is a change too, and it can be done twice in a row.
  (define replaced (replace-loaded (step-variant (load-entry SONG 1) 1)))
  (check-equal? (model-seq (undo-edit replaced)) (model-seq SONG))
  (check-equal? (model-loaded replaced) 1)
  ; What was undone is lost when something else is done.
  (check-false (can-redo? (delete (undo-edit m) 0)))
  ; A move that goes nowhere is not a step.
  (check-equal? (edit-sequence SONG (lambda (s) (sequence-move s 0 -1))) SONG))

(test-case "undoing leaves the title, and never reaches another song"
  (define m (set-title (edit-sequence SONG sequence-clear) "Later"))
  (check-equal? (sequence-title (model-seq (undo-edit m))) "Later")
  (check-equal? (saved-names (undo-edit m)) (saved-names SONG))
  (check-false (can-undo? (new-sequence m)))
  (check-equal? (undo-edit START) START)
  (check-equal? (redo-edit START) START)
  (define saved (sequence-saved SONG "song.txt"))
  (check-false (model-dirty? (undo-edit (edit-sequence saved sequence-clear)))))
