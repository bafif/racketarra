#lang racket/base

(require rackunit
         racket/file
         racket/list
         racket/string
         "../src/include/BASE.rkt"
         "../src/include/I18N.rkt"
         "../src/include/SEQUENCE.rkt"
         "../src/include/THEORY.rkt"
         "../src/include/TUNINGS.rkt")

(define STANDARD '(40 45 50 55 59 64))
(define UKULELE '(67 60 64 69))

(define (song title . entries) (sequence title entries))
(define (guitar name shape [capo 0])
  (entry (and name (parse-chord name)) shape STANDARD capo))

(define AM (guitar "Am" '(x 0 2 2 1 0)))
(define C (guitar "C" '(x 3 2 0 1 0)))
(define G (guitar "G" '(3 2 0 0 0 3)))
(define NAMELESS (guitar #f '(x x 0 1 2 x)))

(define (check-round-trip s)
  (check-equal? (string->sequence (sequence->string s)) s))

(define (lines . strs) (string-join strs "\n"))
(define (entries-of . strs) (sequence-entries (string->sequence (apply lines strs))))
(define (shapes-of . strs) (map entry-shape (apply entries-of strs)))

(define (check-fails-at line-number text [detail #rx""])
  (with-check-info (['text text])
    (check-exn (lambda (e)
                 (and (exn:fail:user? e)
                      (regexp-match? (format "^Línea ~a: " line-number) (exn-message e))
                      (regexp-match? detail (exn-message e))))
               (lambda () (string->sequence text)))))

; EDITING

(test-case "adding, repeating and removing chords"
  (define s (sequence-add (sequence-add (sequence-add empty-sequence AM) C) AM))
  (check-equal? (sequence-entries s) (list AM C AM))
  (check-equal? (sequence-entries (sequence-duplicate s 1)) (list AM C AM C))
  (check-equal? (sequence-entries (sequence-remove s 0)) (list C AM))
  (check-equal? (sequence-entries (sequence-remove s 2)) (list AM C)))

(test-case "moving swaps neighbours and stops at the ends"
  (define s (song "" AM C G))
  (check-equal? (sequence-entries (sequence-move s 0 +1)) (list C AM G))
  (check-equal? (sequence-entries (sequence-move s 2 -1)) (list AM G C))
  (check-equal? (sequence-move s 0 -1) s)
  (check-equal? (sequence-move s 2 +1) s))

(test-case "an index that is no longer there changes nothing"
  (define s (song "" AM))
  (for ([index '(-1 1 9)])
    (check-equal? (sequence-remove s index) s)
    (check-equal? (sequence-duplicate s index) s)
    (check-equal? (sequence-move s index -1) s))
  (check-equal? (sequence-remove empty-sequence 0) empty-sequence))

(test-case "editing keeps the title"
  (define s (song "Zamba" AM C))
  (for ([edited (list (sequence-add s G) (sequence-remove s 0) (sequence-move s 0 1)
                      (sequence-duplicate s 0) (sequence-clear s))])
    (check-equal? (sequence-title edited) "Zamba"))
  (check-equal? (sequence-entries (sequence-clear s)) '())
  (check-equal? (sequence #f '()) empty-sequence))

(test-case "a shape that does not fit its instrument is rejected at once"
  (check-exn exn:fail:contract? (lambda () (entry #f '(0 0 0) STANDARD 0)))
  (check-exn exn:fail:contract? (lambda () (entry #f '(25 0 0 0 0 0) STANDARD 0)))
  (check-exn exn:fail:contract? (lambda () (entry #f '(23 0 0 0 0 0) STANDARD 2)))
  (check-exn exn:fail:contract? (lambda () (entry #f '(#f 0 0 0 0 0) STANDARD 0)))
  (check-exn exn:fail:contract? (lambda () (entry "Am" '(x 0 2 2 1 0) STANDARD 0))))

; WRITING

(test-case "the file is the one a person would write"
  (check-equal? (sequence->string (song "Zamba" AM NAMELESS (guitar "D" '(x x 12 14 15 14))))
                "title: Zamba\nAm x02210\n? xx012x\nD x-x-12-14-15-14\n")
  (check-equal? (sequence->string empty-sequence) ""))

(test-case "tuning and capo are written only when they change"
  (define uke (entry (parse-chord "C") '(0 0 0 3) UKULELE 0))
  (define capo-2 (guitar "G" '(3 2 0 0 0 3) 2))
  (define s (song "" AM capo-2 capo-2 uke uke C))
  (check-equal? (sequence->string s)
                (string-append "Am x02210\ncapo: 2\nG 320003\nG 320003\n"
                               "tuning: 67 60 64 69\ncapo: 0\nC 0003\nC 0003\n"
                               "tuning: 40 45 50 55 59 64\nC x32010\n"))
  (check-round-trip s))

; ROUND TRIPS

(test-case "every chord survives the trip"
  (for ([quality (in-list QUALITIES)])
    (check-round-trip
     (apply song "" (for*/list ([root 12] [bass (cons #f (range 12))])
                      (entry (chord root quality bass) '(x 0 2 2 1 0) STANDARD 0))))))

(test-case "every instrument and every fret survive the trip"
  (check-round-trip
   (apply song "¿Qué? Ñandú; ♭ «1: 2»"
          (append
           (for/list ([preset (in-list TUNING_PRESETS)])
             (entry #f (map (lambda (s) 'x) (cdr preset)) (cdr preset) 0))
           (for/list ([fret (in-range 25)])
             (guitar "E" (list fret 'x 0 9 10 'x)))
           (list (entry #f '(22 0 x) '(40 45 50) 2)
                 (entry #f (range 10) (range 40 90 5) 12))))))

(test-case "a title is one line"
  (check-equal? (sequence-title (string->sequence (sequence->string (song "  Dos\nlíneas\t "))))
                "Dos líneas"))

; HAND EDITS

; What the program reads in the lines, with no comments.
(define (without-comments s)
  (sequence (sequence-title s)
            (for/list ([e (sequence-entries s)])
              (entry (entry-chord e) (entry-shape e) (entry-tuning e) (entry-capo e)))))

(test-case "spaces, tabs, blank lines and comments do not matter"
  (check-equal?
   (without-comments (string->sequence
    (string-append "\uFEFF; mi canción: borrador\r\n\r\n  TITLE :  Zamba  de   mi ; esperanza \r\n"
                   "\t Am\t \tx02210  \r\n   \r\n;C x32010\r\nC X32010 ; el del estribillo: ojo\r\n"
                   "Capo:2;arriba\r\n G 3 2 0 0 0 3\r\n")))
   (song "Zamba de mi ; esperanza" AM C (guitar "G" '(3 2 0 0 0 3) 2))))

(test-case "comments are still there after saving, each with its chord"
  (define text
    (string-append "; de la carpeta azul\ntitle: Z\n; lento\nAm x02210 ; bajando\n"
                   "; estribillo\n; dos veces\ncapo: 2\nC x32010\n; fin\n"))
  (define s (string->sequence text))
  (check-equal? (sequence->string s) text)
  (check-equal? (string->sequence (sequence->string s)) s)
  ; a copy at the end is another chord; a replacement is not
  (check-equal? (sequence->string (sequence-duplicate (string->sequence "Am x02210 ; bajando") 0))
                "Am x02210 ; bajando\nAm x02210\n")
  (check-equal? (sequence->string (sequence-replace (string->sequence "Am x02210 ; bajando") 0 C))
                "C x32010 ; bajando\n")
  (check-equal? (sequence->string (sequence-move (string->sequence "; uno\nAm x02210\nC x32010") 0 1))
                "C x32010\n; uno\nAm x02210\n")
  ; the ones next to a setting go above its chord
  (check-equal? (sequence->string (string->sequence "capo: 2 ; arriba\nAm x02210"))
                "; arriba\ncapo: 2\nAm x02210\n"))

(test-case "names can be written in any way the search box takes"
  (define ams (entries-of "lam x02210" "la menor x02210" "LAm x02210" "la menor x 0 2 2 1 0"))
  (check-equal? ams (list AM AM AM AM))
  (check-equal? (map entry-chord (entries-of "sib x13331" "do/sol 332010" "C 7 x32310"))
                (map parse-chord '("Bb" "C/G" "C7"))))

(test-case "frets of one and two digits"
  (check-equal? (shapes-of "Am 5-7-7-5-5-5" "D x-x-12-14-15-14" "D x x 12 14 15 14" "? 000000")
                '((5 7 7 5 5 5) (x x 12 14 15 14) (x x 12 14 15 14) (0 0 0 0 0 0))))

(test-case "tuning and capo apply to the lines below them"
  (define es (entries-of "C x32010" "tuning: 67 60 64 69" "C 0003" "capo: 3" "C 0003"
                         "tuning: 40 45 50 55 59 64" "C x32010"))
  (check-equal? (map entry-tuning es) (list STANDARD UKULELE UKULELE STANDARD))
  (check-equal? (map entry-capo es) '(0 0 3 3)))

(test-case "an empty text is an empty sequence"
  (for ([text '("" "\n\n" "\uFEFF")])
    (check-equal? (string->sequence text) empty-sequence)))

; ERRORS

(test-case "errors say which line is wrong and why"
  (check-fails-at 1 "hola" #rx"«hola»")
  (check-fails-at 3 "title: A\n\nXyz x02210" #rx"«Xyz»")
  (check-fails-at 2 "; c\r\nAm x0221" #rx"5 cuerdas.* 6")
  (check-fails-at 1 "Am x02210x" #rx"7 cuerdas")
  (check-fails-at 2 "Am x02210\nAm" #rx"«Am»")
  (check-fails-at 1 "x02210")
  (check-fails-at 1 "Am x-0--2-1-0")
  (check-fails-at 1 "Am x-0-2-2-1-25" #rx"traste 25.*24")
  (check-fails-at 2 "capo: 2\nAm x-0-2-2-1-23" #rx"traste 23.*22")
  (check-fails-at 1 "capo: dos" #rx"«dos»")
  (check-fails-at 1 "capo: 13")
  (check-fails-at 1 "capo:")
  (check-fails-at 1 "tuning: 40 45" #rx"«40 45»")
  (check-fails-at 1 "tuning: E A D G B E")
  (check-fails-at 2 "tuning: 67 60 64 69\nC x32010" #rx"6 cuerdas.* 4")
  (check-fails-at 1 "tempo: 120" #rx"«tempo»"))

(test-case "errors follow the language"
  (dynamic-wind
   (lambda () (set-language! 'en))
   (lambda () (check-exn #rx"^Line 2: " (lambda () (string->sequence "\nhola"))))
   (lambda () (set-language! 'es))))

(test-case "text with format directives in it is only text"
  (check-fails-at 1 "~a~s x02210" #rx"«~a~s»"))

; FILES

(test-case "files are UTF-8 and are read back"
  (define dir (make-temporary-file "racketarra-~a" 'directory))
  (define path (build-path dir "canción.txt"))
  (define s (song "Canción del jardín" AM C NAMELESS))
  (dynamic-wind
   void
   (lambda ()
     (save-sequence! s path)
     (check-equal? (load-sequence path) s)
     (check-equal? (bytes->string/utf-8 (file->bytes path)) (sequence->string s))
     (save-sequence! (song "" AM) path)
     (check-equal? (load-sequence path) (song "" AM))
     (check-equal? (length (directory-list dir)) 1)
     ; from an old editor
     (call-with-output-file path #:exists 'truncate
       (lambda (out) (write-bytes #"title: Canci\363n\r\nAm x02210\r\n" out)))
     (check-equal? (load-sequence path) (song "Canción" AM))
     (check-exn exn:fail:filesystem? (lambda () (load-sequence (build-path dir "no.txt"))))
     (check-exn exn:fail:filesystem?
                (lambda () (save-sequence! s (build-path dir "no" "hay.txt")))))
   (lambda () (delete-directory/files dir))))
