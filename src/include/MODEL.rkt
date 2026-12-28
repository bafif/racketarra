#lang racket/base

; The state of the main window, without the window. Every function takes a
; model and returns another one, so what a click or a key does can be tested
; with no display.

(require racket/list
         racket/string
         "BASE.rkt"
         "I18N.rkt"
         "NAMING.rkt"
         "NECK.rkt"
         "SEQUENCE.rkt"
         "THEORY.rkt"
         "VOICINGS.rkt")

(provide (except-out (struct-out model) model)
         make-model
         setting
         ; searching
         model-mode set-search search-chord
         select-variant step-variant current-voicing voicing-chord
         ; clicking on the neck
         click-neck release-all anything-marked?
         ; what is on the neck
         current-shape current-chord shape-names promote-name
         sounding-midis sounding-chord
         neck-markers neck-mutes neck-pinned-mutes neck-barre
         model-message
         shape-roles shape-labels
         ; settings
         update-settings restore-settings lasting-settings borrowed?
         ; sequence
         model-dirty? can-save-chord? save-chord replace-loaded load-entry
         edit-sequence undo-edit redo-edit can-undo? can-redo?
         set-title new-sequence sequence-opened sequence-saved)

; settings  : hash of SETTINGS.rkt; the tuning and the capo are in there
; text      : what is written in the search box
; chord     : the chord that text means, or #f
; pins      : per string, a fret, 'x or #f when it is free
; shape     : the position being built, with the same values as pins
; preferred : name chosen for that position, or #f for the first one
; variants  : voicings of the chord that respect the pins
; index     : the one on show, or #f when there are none
; seq saved : the sequence and how it was when it was last saved
; path      : its file, or #f
; loaded    : index of the saved chord that is back on the neck, or #f
; past      : sequences before each change of its chords, the last one first
; future    : the ones that were undone, the next one first
; own       : #f, or the tuning and the capo of the user, as a hash, while
;             those of a saved chord are in their place
(struct model (settings text chord pins shape preferred variants index seq saved path loaded
                past future own)
  #:transparent)

(define (free-strings settings)
  (map (lambda (_) #f) (hash-ref settings 'tuning)))

(define (make-model settings)
  (model settings "" #f (free-strings settings) (free-strings settings) #f '() #f
         empty-sequence empty-sequence #f #f '() '() #f))

(define (setting m key) (hash-ref (model-settings m) key))
(define (max-fret settings) (- NECK_FRETS (hash-ref settings 'capo)))

; SEARCHING
;;;;;;;;;;;

; 'build: the box is empty and clicks build a position. 'search: there is a
; chord and clicks pin strings. 'unknown: the text is not a chord (yet).
(define (model-mode m)
  (cond
    [(model-chord m) 'search]
    [(string=? (string-trim (model-text m)) "") 'build]
    [else 'unknown]))

(define (current-voicing m)
  (and (model-index m) (list-ref (model-variants m) (model-index m))))

; Looks for the variants again. The shape in `keep` stays selected if it can
; still be one of them, even as a piece of another.
(define (find-again m [keep (let ([v (current-voicing m)]) (and v (voicing-frets v)))])
  (define settings (model-settings m))
  (define variants
    (if (model-chord m)
        (find-voicings (model-chord m) (hash-ref settings 'tuning)
                       #:pins (model-pins m)
                       #:max-fret (max-fret settings)
                       #:inversions? (hash-ref settings 'inversions?)
                       #:order (if (eq? (hash-ref settings 'variant-mode) 'ease) 'ease 'position)
                       #:keep keep)
        '()))
  (struct-copy model m
               [variants variants]
               [index (and (pair? variants)
                           (or (and keep (index-where variants
                                                      (lambda (v) (equal? (voicing-frets v) keep))))
                               0))]))

; The pins stay: going from C to Am with two fingers held is what they are for.
(define (set-search m text)
  (define ch (parse-chord text))
  (cond
    [(string=? text (model-text m)) m]
    ; "Am" and "la menor" are the same search: nothing on the neck moves.
    [(and ch (equal? ch (model-chord m))) (struct-copy model m [text text])]
    [else (find-again (struct-copy model m [text text] [chord ch] [loaded #f]) #f)]))

(define (search-text ch m)
  (chord-name ch (if (eq? (setting m 'notation) 'latin) 'latin 'american)))

; A name that was clicked goes to the search box, with the position it was
; naming still on the neck when it is one of the variants.
(define (search-chord m ch)
  (define keep (current-shape m))
  (find-again (struct-copy model m
                           [text (search-text ch m)]
                           [chord ch]
                           [pins (free-strings (model-settings m))]
                           [loaded #f])
              keep))

(define (select-variant m index)
  (define count (length (model-variants m)))
  (if (zero? count)
      m
      (struct-copy model m [index (max 0 (min index (sub1 count)))])))

(define (step-variant m step)
  (if (model-index m) (select-variant m (+ (model-index m) step)) m))

; CLICKS
;;;;;;;;

; fret may be 'x. A second click in the same place undoes the first.
(define (toggle places string fret)
  (list-set places string (if (eqv? (list-ref places string) fret) #f fret)))

(define (click-neck m string fret)
  (case (model-mode m)
    [(build) (struct-copy model m
                          [shape (toggle (model-shape m) string fret)]
                          [preferred #f])]
    [(search) (find-again (struct-copy model m [pins (toggle (model-pins m) string fret)]))]
    [else m]))

(define (anything-marked? m)
  (and (ormap values (if (eq? (model-mode m) 'build) (model-shape m) (model-pins m))) #t))

; Releases the pins or, when building, leaves the neck empty.
(define (release-all m)
  (define free (free-strings (model-settings m)))
  (if (eq? (model-mode m) 'build)
      (struct-copy model m [shape free] [preferred #f] [loaded #f])
      (find-again (struct-copy model m [pins free]))))

; WHAT IS ON THE NECK
;;;;;;;;;;;;;;;;;;;;;

; The position on show as it would be saved, or #f when no string sounds.
; A string without a mark is a silent one.
(define (current-shape m)
  (define shape
    (case (model-mode m)
      [(build) (map (lambda (fret) (or fret 'x)) (model-shape m))]
      [else (let ([v (current-voicing m)]) (and v (voicing-frets v)))]))
  (and shape (ormap number? shape) shape))

; Names of the position being built, or of the variant on show, best first.
(define (shape-names m)
  (define shape (current-shape m))
  (define found (if shape (identify-shape shape (setting m 'tuning)) '()))
  (define first-name
    (if (eq? (model-mode m) 'build) (model-preferred m) (variant-chord m)))
  (cond
    [(or (not shape) (not first-name)) found]
    [else
     (define-values (same others)
       (partition (lambda (n) (equal? (naming-chord n) first-name)) found))
     ; A file may give a position a name that it would not have got here.
     (append (if (pair? same) same (list (naming first-name #f))) others)]))

; A chord with the bass of one of its variants: C becomes C/E.
(define (voicing-chord v ch)
  (if (voicing-inversion? v)
      (chord (chord-root ch) (chord-quality ch) (voicing-bass v))
      ch))

(define (variant-chord m)
  (define v (current-voicing m))
  (if v (voicing-chord v (model-chord m)) (model-chord m)))

; The name that goes in big letters and in the saved diagram, or #f.
(define (current-chord m)
  (case (model-mode m)
    [(search) (variant-chord m)]
    [(build) (let ([names (shape-names m)]) (and (pair? names) (naming-chord (first names))))]
    [else #f]))

(define (promote-name m ch) (struct-copy model m [preferred ch]))

; With the capo on, everything sounds higher than its name says.
(define (sounding-chord m)
  (define ch (current-chord m))
  (and ch (positive? (setting m 'capo)) (transpose-chord ch (setting m 'capo))))

(define (sounding-midis m)
  (define shape (current-shape m))
  (if shape
      (map (lambda (midi) (+ midi (setting m 'capo))) (shape-midis shape (setting m 'tuning)))
      '()))

; DOTS
;;;;;;

(define (note-at tuning string fret) (modulo (+ (list-ref tuning string) fret) 12))

; Per string, the role of its note in the chord: #f on silent strings, and
; 'foreign when it is not in the chord or there is no chord.
(define (shape-roles shape tuning ch)
  (for/list ([fret (in-list shape)] [open (in-list tuning)])
    (and (number? fret)
         (or (and ch (note-role (+ open fret) ch)) 'foreign))))

(define (dot-text pc ch settings)
  (if (and ch (eq? (hash-ref settings 'dot-label) 'function))
      (if (eq? (note-role pc ch) 'root) (tr 'root-letter) (role-label pc ch))
      (note-name pc (hash-ref settings 'notation) #:chord ch)))

(define (shape-labels shape tuning ch settings)
  (for/list ([fret (in-list shape)] [open (in-list tuning)])
    (and (number? fret) (dot-text (+ open fret) ch settings))))

; Every dot of the neck: the faint map of the searched chord and, over it,
; the position on show and the pins.
(define (neck-markers m)
  (define settings (model-settings m))
  (define tuning (setting m 'tuning))
  (define ch (current-chord m))
  (define build? (eq? (model-mode m) 'build))
  (define shape (or (current-shape m) (map (lambda (_) 'x) tuning)))
  (define pins (if build? (free-strings settings) (model-pins m)))
  (define (dot string fret style)
    (define pc (note-at tuning string fret))
    (define role (and ch (note-role pc ch)))
    (marker string fret (dot-text pc ch settings) role
            (if (and (eq? style 'pinned) (not role)) 'foreign style)))
  (define strong
    (for/list ([fret (in-list shape)] [pin (in-list pins)] [string (in-naturals)]
               #:when (or (number? pin) (number? fret)))
      (if (number? pin) (dot string pin 'pinned) (dot string fret 'voicing))))
  (define taken (map (lambda (d) (cons (marker-string d) (marker-fret d))) strong))
  (append
   (if (and ch (not build?))
       (for*/list ([string (in-range (length tuning))]
                   [fret (in-range (add1 (max-fret settings)))]
                   #:when (and (note-role (note-at tuning string fret) ch)
                               (not (member (cons string fret) taken))))
         (dot string fret 'map))
       '())
   strong))

(define (strings-with value places)
  (for/list ([place (in-list places)] [string (in-naturals)] #:when (eq? place value)) string))

; Silent strings of the variant, or the ones crossed out while building.
(define (neck-mutes m)
  (case (model-mode m)
    [(build) (strings-with 'x (model-shape m))]
    [else (remove* (neck-pinned-mutes m) (strings-with 'x (or (current-shape m) '())))]))

(define (neck-pinned-mutes m)
  (if (eq? (model-mode m) 'search) (strings-with 'x (model-pins m)) '()))

(define (neck-barre m)
  (define v (and (eq? (model-mode m) 'search) (current-voicing m)))
  (and v (voicing-barre v)))

; HELP LINE
;;;;;;;;;;;

; What the line under the neck has to say, as data:
;   (build) (pin) (pinned) (grid) (none) (none-pinned) (unknown text)
;   (foreign pc chord suggestion), where the suggestion is a chord or #f
(define (model-message m)
  (define ch (model-chord m))
  (define strange
    (and ch
         (for/first ([pin (in-list (model-pins m))] [open (in-list (setting m 'tuning))]
                     #:when (and (number? pin) (not (note-role (+ open pin) ch))))
           (modulo (+ open pin) 12))))
  (case (model-mode m)
    [(build) '(build)]
    [(unknown) (list 'unknown (string-trim (model-text m)))]
    [else
     (cond
       [strange (list 'foreign strange ch (suggest-with-note ch strange))]
       [(null? (model-variants m)) (if (anything-marked? m) '(none-pinned) '(none))]
       [(anything-marked? m) '(pinned)]
       [(eq? (setting m 'variant-mode) 'grid) '(grid)]
       [else '(pin)])]))

; SETTINGS
;;;;;;;;;;

; Marks belong to a string and a fret. With another number of strings they
; mean nothing; with the same one they stay, except where the capo leaves no fret.
(define (fit-marks marks settings)
  (define tuning (hash-ref settings 'tuning))
  (if (= (length marks) (length tuning))
      (map (lambda (fret) (and (or (symbol? fret) (and fret (<= fret (max-fret settings)))) fret))
           marks)
      (free-strings settings)))

; What the user changes by hand is theirs, also with a song open.
(define (update-settings m settings)
  (define own
    (and (model-own m)
         (for/hash ([(key value) (in-hash (model-own m))])
           (values key (if (equal? (hash-ref settings key) (setting m key))
                           value
                           (hash-ref settings key))))))
  (apply-settings (struct-copy model m [own own]) settings))

; All of them at once, with nothing left for later.
(define (restore-settings m settings)
  (apply-settings (struct-copy model m [own #f]) settings))

; The tuning and the capo of a song are only for as long as it is open.
(define (borrowed? m)
  (and (model-own m)
       (for/or ([(key value) (in-hash (model-own m))]) (not (equal? value (setting m key))))))
(define (lasting-settings m)
  (for/fold ([settings (model-settings m)]) ([(key value) (in-hash (or (model-own m) (hash)))])
    (hash-set settings key value)))
(define (borrow m)
  (or (model-own m) (hash 'tuning (setting m 'tuning) 'capo (setting m 'capo))))
(define (settings-of-entry m e)
  (hash-set* (model-settings m) 'tuning (entry-tuning e) 'capo (entry-capo e)))

(define (apply-settings m settings)
  (define shape (fit-marks (model-shape m) settings))
  (define same-notes?
    (and (equal? (hash-ref settings 'tuning) (setting m 'tuning)) (equal? shape (model-shape m))))
  (define same-strings? (= (length (hash-ref settings 'tuning)) (length (setting m 'tuning))))
  (find-again (struct-copy model m
                           [settings settings]
                           [pins (fit-marks (model-pins m) settings)]
                           [shape shape]
                           [preferred (and same-notes? (model-preferred m))]
                           [loaded (and same-strings? (model-loaded m))])))

; SEQUENCE
;;;;;;;;;;

(define (model-dirty? m) (not (equal? (model-seq m) (model-saved m))))

(define (can-save-chord? m) (and (current-shape m) #t))

(define (current-entry m)
  (entry (current-chord m) (current-shape m) (setting m 'tuning) (setting m 'capo)))

(define (save-chord m)
  (if (can-save-chord? m)
      (edit-sequence m (lambda (s) (sequence-add s (current-entry m))))
      m))

; Puts what is on the neck in the place of the saved chord it came from.
(define (replace-loaded m)
  (define index (model-loaded m))
  (if (and index (can-save-chord? m))
      (struct-copy model (change-sequence m (sequence-replace (model-seq m) index (current-entry m)))
                   [loaded index])
      m))

(define (edit-sequence m change)
  (change-sequence m (change (model-seq m))))

; Any change of order makes the loaded index point to another chord. The title
; is not a step to undo: its box has an undo of its own.
(define (change-sequence m changed)
  (if (equal? (sequence-entries changed) (sequence-entries (model-seq m)))
      (struct-copy model m [seq changed])
      (struct-copy model m
                   [seq changed]
                   [loaded #f]
                   [past (cons (model-seq m) (model-past m))]
                   [future '()])))

(define (can-undo? m) (pair? (model-past m)))
(define (can-redo? m) (pair? (model-future m)))

; The chords as they were, under the title of now.
(define (chords-of s m) (sequence-retitle s (sequence-title (model-seq m))))

(define (undo-edit m)
  (if (can-undo? m)
      (struct-copy model m
                   [seq (chords-of (car (model-past m)) m)]
                   [loaded #f]
                   [past (cdr (model-past m))]
                   [future (cons (model-seq m) (model-future m))])
      m))

(define (redo-edit m)
  (if (can-redo? m)
      (struct-copy model m
                   [seq (chords-of (car (model-future m)) m)]
                   [loaded #f]
                   [past (cons (model-seq m) (model-past m))]
                   [future (cdr (model-future m))])
      m))

(define (set-title m title)
  (edit-sequence m (lambda (s) (sequence-retitle s title))))

; Back to the neck, with its tuning and capo. It is shown as one of the
; variants of its chord, to move on to another one; a position that is not
; among them is shown as a built one.
(define (load-entry m index)
  (define e (list-ref (sequence-entries (model-seq m)) index))
  (define settings (settings-of-entry m e))
  (define ch (entry-chord e))
  (define ready
    (struct-copy model m
                 [settings settings]
                 [own (borrow m)]
                 [pins (free-strings settings)]
                 [shape (fit-marks (model-shape m) settings)]
                 [loaded index]))
  (define searched
    (and ch
         (find-again (struct-copy model ready [text (search-text ch ready)] [chord ch])
                     (entry-shape e))))
  (if (and searched (equal? (current-shape searched) (entry-shape e)))
      searched
      (find-again (struct-copy model ready
                               [text ""] [chord #f] [shape (entry-shape e)] [preferred ch]))))

; The song that leaves takes its tuning and capo with it.
(define (with-sequence m s path)
  (define back
    (if (equal? (lasting-settings m) (model-settings m))
        m
        (apply-settings m (lasting-settings m))))
  (struct-copy model back [own #f] [seq s] [saved s] [path path] [loaded #f] [past '()] [future '()]))

(define (new-sequence m) (with-sequence m empty-sequence #f))
; The one that comes brings those of its last chord, the one to go on from.
(define (sequence-opened m s path)
  (define opened (with-sequence m s path))
  (define entries (sequence-entries s))
  (define settings (if (pair? entries) (settings-of-entry opened (last entries)) (model-settings opened)))
  (if (equal? settings (model-settings opened))
      opened
      (apply-settings (struct-copy model opened [own (borrow opened)]) settings)))
(define (sequence-saved m path) (struct-copy model m [saved (model-seq m)] [path path]))
