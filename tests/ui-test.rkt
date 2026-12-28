#lang racket/base

; Opens the real window, uses it with the mouse and the keyboard as a person
; would, and closes it. It needs a display: without one it does nothing.

(require racket/runtime-path)

(define-runtime-path THIS_FILE "ui-test.rkt")

; The library of windows fails to start when there is nowhere to open them.
(define (display?)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (dynamic-require 'racket/gui/base #f)
    #t))

(module+ test
  (if (display?)
      (dynamic-require (list 'submod THIS_FILE 'windows) #f)
      (displayln "ui-test: no display, skipped")))

(module windows racket/base
  (require rackunit
           racket/class
           racket/file
           racket/gui/base
           racket/list
           "../src/include/CARDS.rkt"
           "../src/include/DIALOGS.rkt"
           "../src/include/I18N.rkt"
           "../src/include/MODEL.rkt"
           "../src/include/NECK.rkt"
           "../src/include/SEQUENCE.rkt"
           "../src/include/SETTINGS.rkt"
           "../src/include/SETTINGS-WINDOW.rkt"
           "../src/include/SHEET-WINDOW.rkt"
           "../src/include/THEORY.rkt"
           "../src/include/UI.rkt")

  (define dir (make-temporary-file "racketarra-~a" 'directory))
  (current-config-dir dir)
  ; Nobody wants to hear a test.
  (save-settings! (hash-set (default-settings) 'sound? #f))

  ; What the dialogs answer, and what they were asked.
  (define next-file #f)
  (define next-answer 'cancel)
  (define asked '())
  (define errors '())
  (current-ask-file (lambda (mode . _) next-file))
  (current-ask-save (lambda (parent name) (set! asked (cons name asked)) next-answer))
  (current-ask-yes-no (lambda _ #t))
  (current-show-error (lambda (parent text) (set! errors (cons text errors))))

  (define window (start-app))

  ; Lets the window paint: a control exists only once it was drawn.
  (define (settle) (for ([_ 3]) (sleep/yield 0.02)))
  (define (view name) (send window get-view name))
  (define (model) (send window get-model))

  (define (click v x y)
    (for ([type '(motion left-down left-up)])
      (send v on-event (new mouse-event% [event-type type] [left-down (eq? type 'left-down)]
                            [x (inexact->exact (round x))] [y (inexact->exact (round y))])))
    (settle))
  (define (press v id)
    (send v paint-on (send v get-dc))
    (define center (send v region-center id))
    (unless center (error 'press "there is no ~s among ~s" id (send v region-ids)))
    (click v (car center) (cdr center)))
  (define (click-neck-at string fret)
    (define v (view 'neck))
    (define-values (w h) (send v get-client-size))
    (define-values (x y)
      (neck-point (- w 12) h string fret
                  #:strings (length (setting (model) 'tuning))
                  #:capo (setting (model) 'capo) #:left? (setting (model) 'left-handed?)))
    (click v (+ x 6) y))
  (define (type text)
    (define editor (send (view 'search) get-editor))
    (send editor erase)
    (for ([c (in-string text)]) (send editor insert (string c)))
    (settle))
  (define (key code [receiver (view 'neck)] #:shift? [shift? #f])
    (begin0 (send window on-subwindow-char receiver
                  (new key-event% [key-code code] [shift-down shift?]))
            (settle)))
  (define (change . pairs)
    (send window update!
          (lambda (m) (update-settings m (apply hash-set* (model-settings m) pairs))))
    (settle))
  (define (saved-names)
    (for/list ([e (in-list (sequence-entries (model-seq (model))))])
      (and (entry-chord e) (chord-name (entry-chord e) 'american))))
  (define (menu-labels)
    (map (lambda (m) (send m get-label)) (send (send window get-menu-bar) get-items)))

  (settle)

  (test-case "typing a chord shows its variants and the keys go through them"
    (type "lam")
    (check-equal? (current-shape (model)) '(x 0 2 2 1 0))
    (check-true (key 'right))
    (check-equal? (model-index (model)) 1)
    (key 'end)
    (check-equal? (model-index (model)) (sub1 (length (model-variants (model)))))
    (key 'home)
    (check-equal? (model-index (model)) 0)
    (press (view 'name) 'next)
    (check-equal? (model-index (model)) 1))

  (test-case "the search box keeps its own arrows"
    (define canvas (send (view 'search) get-canvas))
    (define before (model-index (model)))
    (key 'left canvas)
    (key 'home canvas)
    (check-equal? (model-index (model)) before))

  (test-case "at the end of the text the arrows of the search box go through the variants"
    (define canvas (send (view 'search) get-canvas))
    (define editor (send (view 'search) get-editor))
    (define (press-in-box code #:shift? [shift? #f])
      (send canvas on-char (new key-event% [key-code code] [shift-down shift?]))
      (settle)
      (model-index (model)))
    (type "D")
    (check-equal? (press-in-box 'right) 1)
    (check-equal? (press-in-box 'right) 2)
    (check-equal? (press-in-box 'left) 1)
    (check-equal? (press-in-box 'end) (sub1 (length (model-variants (model)))))
    (check-equal? (press-in-box 'home) 0)
    ; With nowhere to go back to, or in the middle of the text, they edit.
    (check-equal? (press-in-box 'left) 0)
    (check-equal? (send editor get-start-position) 0)
    (check-equal? (press-in-box 'right) 0)
    (check-equal? (send editor get-start-position) 1)
    (check-equal? (press-in-box 'right) 1)
    (check-equal? (press-in-box 'left #:shift? #t) 1)
    (check-equal? (send editor get-start-position) 0))

  (test-case "a click pins, another releases, and Escape empties the box"
    (type "C")
    (define all (length (model-variants (model))))
    (click-neck-at 5 1)
    (check-equal? (model-variants (model)) '())
    (check-equal? (first (model-message (model))) 'foreign)
    ; The suggestion keeps the finger where it is.
    (press (view 'info) 'suggestion)
    (check-equal? (send (view 'search) get-text) "Csus4")
    (check-equal? (last (current-shape (model))) 1)
    (type "C")
    (press (view 'name) 'release)
    (check-equal? (length (model-variants (model))) all)
    (click-neck-at 0 'x)
    (check-equal? (first (model-pins (model))) 'x)
    (click-neck-at 0 'x)
    (key 'escape)
    (check-equal? (send (view 'search) get-text) ""))

  (test-case "a position gets its names, and they can be promoted and searched"
    (for ([place '((1 3) (2 2) (3 2) (4 1) (5 3))]) (click-neck-at (first place) (second place)))
    (check-equal? (current-chord (model)) (parse-chord "C6"))
    (press (view 'name) (list 'also (parse-chord "Am7/C")))
    (check-equal? (current-chord (model)) (parse-chord "Am7/C"))
    (press (view 'name) 'name)
    (check-equal? (send (view 'search) get-text) "Am7/C")
    (type "")
    (press (view 'name) 'release)
    (check-false (current-shape (model))))

  (test-case "the sequence can be put together, reordered and corrected"
    (for ([text '("G" "D" "Em")])
      (type text)
      (press (view 'name) 'save))
    (check-equal? (saved-names) '("G" "D" "Em"))
    (define v (view 'sequence))
    ; The buttons of a chord show up when the mouse is over it.
    (define (use-button id index)
      (send v paint-on (send v get-dc))
      (define center (send v region-center (list 'card index)))
      (send v on-event (new mouse-event% [event-type 'motion]
                            [x (inexact->exact (round (car center)))]
                            [y (inexact->exact (round (cdr center)))]))
      (settle)
      (press v (list id index)))
    (use-button 'move-left 2)
    (check-equal? (saved-names) '("G" "Em" "D"))
    (use-button 'duplicate 0)
    (use-button 'delete 1)
    (check-equal? (saved-names) '("G" "D" "G"))
    (press v '(card 1))
    (check-equal? (send (view 'search) get-text) "D")
    (key 'right)
    (press (view 'name) 'replace)
    (check-equal? (saved-names) '("G" "D" "G"))
    (check-equal? (entry-shape (second (sequence-entries (model-seq (model)))))
                  (current-shape (model))))

  (test-case "undo takes back a deleted chord, or what was typed after it"
    (send (view 'search) focus)
    (settle)
    (define v (view 'sequence))
    (define (use-delete!)
      (send v paint-on (send v get-dc))
      (define center (send v region-center '(card 1)))
      (send v on-event (new mouse-event% [event-type 'motion]
                            [x (inexact->exact (round (car center)))]
                            [y (inexact->exact (round (cdr center)))]))
      (settle)
      (press v '(delete 1)))
    (use-delete!)
    (check-equal? (saved-names) '("G" "G"))
    (send window undo!)
    (check-equal? (saved-names) '("G" "D" "G"))
    (send window redo!)
    (check-equal? (saved-names) '("G" "G"))
    (send window undo!)
    (use-delete!)
    ; Not every display gives the focus to a window that asks for it.
    (send (send (view 'search) get-canvas) on-focus #t)
    (type "Am")
    (send window undo!)
    (check-equal? (saved-names) '("G" "G"))
    (check-not-equal? (send (view 'search) get-text) "Am")
    ; Once there is no more text to undo, it is the turn of the chords.
    (for ([_ 200] #:unless (= (length (saved-names)) 3)) (send window undo!))
    (check-equal? (saved-names) '("G" "D" "G"))
    (type "D"))

  (test-case "files are saved, opened again and never lost without asking"
    (define path (build-path dir "canción"))
    (define file (build-path dir "canción.txt"))
    (set! next-file path)
    (check-regexp-match #rx"sin guardar" (send window get-label))
    (check-true (send window save!))
    ; The extension was added.
    (check-equal? (load-sequence file) (model-seq (model)))
    (check-false (regexp-match? #rx"sin guardar" (send window get-label)))
    (type "A")
    (press (view 'name) 'save)
    (send window new!) ; answered: cancel
    (check-equal? asked '("canción"))
    (check-equal? (length (saved-names)) 4)
    (set! next-answer 'discard)
    (send window new!)
    (check-equal? (saved-names) '())
    (set! next-file file)
    (send window open!)
    (check-equal? (saved-names) '("G" "D" "G"))
    (define broken (build-path dir "broken.txt"))
    (call-with-output-file broken (lambda (out) (write-string "Am x0221\n" out)))
    (set! next-file broken)
    (send window open!)
    (check-equal? (saved-names) '("G" "D" "G"))
    (check-regexp-match #rx"Línea 1" (first errors)))

  (test-case "what somebody else wrote in the file is not lost without asking"
    (define file (build-path dir "canción.txt"))
    (define (add-by-hand)
      (call-with-output-file file #:exists 'append (lambda (out) (write-string "Am x02210\n" out))))
    (define questions 0)
    (define (answer yes?)
      (current-ask-yes-no (lambda _ (set! questions (add1 questions)) yes?)))
    (answer #f)
    (check-true (send window save!))
    (check-equal? questions 0)
    (add-by-hand)
    (define by-hand (file->string file))
    (check-false (send window save!))
    (check-equal? questions 1)
    (check-equal? (file->string file) by-hand)
    (answer #t)
    (check-true (send window save!))
    (check-equal? (load-sequence file) (model-seq (model)))
    (check-true (send window save!))
    (check-equal? questions 2)
    (current-ask-yes-no (lambda _ #t)))

  (test-case "a chord that starts a row can be seen"
    (define v (view 'sequence))
    (define-values (w h) (send v get-client-size))
    (define before (model-seq (model)))
    (type "Am")
    (for ([i (in-range 24)])
      (press (view 'name) 'save)
      (define last-one (list 'card (sub1 (length (saved-names)))))
      (send v paint-on (send v get-dc))
      ; Down to its foot, and not only its upper half.
      (check <= (+ (cdr (send v region-center last-one)) 70) h (format "~a" last-one)))
    (for ([_ 24]) (send window undo!))
    (check-equal? (model-seq (model)) before)
    (type ""))

  (test-case "every setting is painted at once in every window"
    (send window show-settings!)
    (press (view 'tools) 'see)
    (type "F")
    (define settings-view (send (view 'settings) get-view))
    (press settings-view '(language en))
    (check-equal? (menu-labels) '("File" "Chord" "Sequence" "Help"))
    (check-equal? (send (view 'settings) get-label) "Settings")
    (press settings-view '(language es))
    (check-equal? (menu-labels) '("Archivo" "Acorde" "Secuencia" "Ayuda"))
    (for* ([theme '(dark light)] [mode '(ease grid position)] [style '(horizontal classic)])
      (change 'theme theme 'variant-mode mode 'diagram-style style
              'left-handed? (eq? theme 'dark) 'dot-label (if (eq? mode 'grid) 'function 'note)))
    (change 'variant-mode 'grid)
    (press (view 'side) '(card 3))
    (check-equal? (model-index (model)) 3)
    (send settings-view scroll-to! 10000)
    (settle)
    (click-neck-at 5 1)
    (press settings-view '(strings more))
    (check-equal? (setting (model) 'tuning) '(35 40 45 50 55 59 64))
    (check-equal? (model-pins (model)) (make-list 7 #f))
    (press settings-view '(lower 0))
    (check-equal? (first (setting (model) 'tuning)) 34)
    (press settings-view '(preset ukulele))
    (check-equal? (length (current-shape (model))) 4)
    (press settings-view '(capo more))
    (check-equal? (setting (model) 'capo) 1)
    (change 'notation 'latin)
    (press settings-view 'reset)
    (check-equal? (model-settings (model))
                  (hash-set (default-settings) 'last-sequence
                            (path->string (build-path dir "canción.txt")))))

  (test-case "Tab reaches the controls and Enter presses them"
    (change 'sound? #f)
    (type "Am")
    (send (view 'neck) focus)
    (settle)
    (define v (view 'name))
    (let loop ([left 40])
      (key #\tab)
      (unless (or (send v focused? 'next) (zero? left)) (loop (sub1 left))))
    (check-true (send v focused? 'next))
    (key #\return)
    (check-equal? (model-index (model)) 1)
    (key #\tab #:shift? #t)
    (check-true (send v focused? 'previous))
    (click-neck-at 0 'x)
    (check-false (send v focused? 'previous)))

  (test-case "the sheet changes with the title and goes out as PNG and PDF"
    (define sheet (view 'sheet))
    (define foot (second (send sheet get-views)))
    (define editor (send (send sheet get-title-field) get-editor))
    (send editor insert "Mi")
    ; What is pasted may have several lines.
    (send editor insert "\ntema")
    (settle)
    (check-equal? (sequence-title (model-seq (model))) "Mi tema")
    (check-equal? (send (view 'title) get-text) "Mi tema")
    (define (starts-with path) (call-with-input-file path (lambda (in) (read-bytes 4 in))))
    (set! next-file (build-path dir "sheet"))
    (press foot 'png)
    (press foot 'pdf)
    (check-equal? (starts-with (build-path dir "sheet.png")) #"\211PNG")
    (check-equal? (starts-with (build-path dir "sheet.pdf")) #"%PDF")
    ; A folder in the place of the file: it is said, and nothing breaks.
    (define before (length errors))
    (make-directory (build-path dir "taken.pdf"))
    (set! next-file (build-path dir "taken.pdf"))
    (press foot 'pdf)
    (check-equal? (length errors) (add1 before))
    (check-true (directory-exists? (build-path dir "taken.pdf"))))

  (test-case "closing asks once, and the settings and the last sequence stay"
    (set! next-answer 'cancel)
    (send window quit!)
    (check-true (send window is-shown?))
    (set! next-answer 'save)
    (send window quit!)
    (settle)
    (check-false (send window is-shown?))
    (check-false (send (view 'sheet) is-shown?))
    (check-equal? (load-settings) (model-settings (model)))
    (define again (start-app))
    (settle)
    (check-equal? (sequence-title (model-seq (send again get-model))) "Mi tema")
    (send again quit!)
    (settle)
    (check-false (send again is-shown?)))

  (test-case "a position of one or two strings is called by its notes"
    (define both (default-settings))
    (define (called shape [settings both])
      (card-name (entry->card (entry #f shape '(40 45 50 55 59 64) 0) settings)))
    (check-equal? (called '(x 3 x x x x)) "C · Do")
    (check-equal? (called '(0 0 x x x x) (hash-set both 'notation 'latin)) "Mi, La")
    (check-equal? (called '(0 1 2 3 x x)) (tr 'shape-nameless)))

  (test-case "strings come and go on the low side"
    (check-equal? (with-string-count '(40 45 50 55 59 64) 7) '(35 40 45 50 55 59 64))
    (check-equal? (with-string-count '(28 33 38 43) 5) '(23 28 33 38 43))
    (check-equal? (with-string-count '(40 45 50 55 59 64) 4) '(50 55 59 64))
    (check-equal? (with-string-count '(12 17 22) 4) '(12 17 22 27))
    (check-false (with-string-count '(40 45 50) 2))
    (check-false (with-string-count (make-list 10 60) 11))
    (check-equal? (move-string '(40 45 50) 1 -1) '(40 44 50))
    (check-false (move-string '(12 45 50) 0 -1)))

  (test-case "a title becomes a name that every system accepts"
    (check-equal? (file-name-for "AC/DC: \"T.N.T.\"") "AC DC T.N.T.")
    (check-equal? (file-name-for " ") (tr 'default-file-name))
    (check-equal? (file-name-for "..") (tr 'default-file-name)))

  (delete-directory/files dir))
