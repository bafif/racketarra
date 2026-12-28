#lang racket/base

; The main window: it shows the state of MODEL.rkt and turns what the user
; does into changes of that state.

(require racket/class
         racket/file
         racket/gui/base
         racket/list
         racket/path
         racket/string
         "AUDIO.rkt"
         "CARDS.rkt"
         "COLORS.rkt"
         "DIAGRAM.rkt"
         "DIALOGS.rkt"
         "I18N.rkt"
         "MODEL.rkt"
         "NAMING.rkt"
         "NECK.rkt"
         "SEQUENCE.rkt"
         "SETTINGS.rkt"
         "SETTINGS-WINDOW.rkt"
         "SHEET-WINDOW.rkt"
         "THEORY.rkt"
         "TUNINGS.rkt"
         "VOICINGS.rkt"
         "WIDGETS.rkt")

(provide main-window%
         start-app)

; MEASURES
;;;;;;;;;;

(define START_WIDTH 1240)
(define START_HEIGHT 820)
(define MIN_WIDTH 960)
(define MIN_HEIGHT 600)

(define MARGIN 20)
(define HEADER_HEIGHT 56)
(define NAME_HEIGHT 92)
(define INFO_HEIGHT 60)
(define BOTTOM_MIN 214)
(define NECK_MARGIN 6)

(define BIG_NAME 34)
(define SMALLEST_NAME 18)
(define SEQUENCE_FILTER "*.txt")

; TEXTS OF THE MUSIC
;;;;;;;;;;;;;;;;;;;;

; In running text there is room for one name per note. With both notations on
; show, each language reads the one its speakers sing.
(define (prose-notation notation)
  (if (eq? notation 'both)
      (if (eq? (current-language) 'es) 'latin 'american)
      notation))

; WINDOW
;;;;;;;;

(define main-window%
  (class (keyboard-mixin frame%)
    (define model (make-model (load-settings)))
    (define/public (get-model) model)

    (super-new [label (tr 'app-name)] [width START_WIDTH] [height START_HEIGHT]
               [stops (lambda ()
                        (list search-field header-view name-view info-view
                              title-field sequence-tools sequence-view side-view))]
               [key-holder (lambda () neck-view)]
               [other-key (lambda (event typing?) (and (not typing?) (use-key event)))])

    ; STATE

    (define (sound?) (setting model 'sound?))

    (define (play!)
      (when (sound?)
        (play-midis (sounding-midis model) #:volume (setting model 'volume))))
    (define (ring midis)
      (when (sound?) (play-midis midis #:volume (setting model 'volume))))

    ; Every change goes through here. change: model -> model.
    (define/public (update! change #:play? [play? #f])
      (define old model)
      (set! model (change old))
      (unless (equal? (model-settings model) (model-settings old))
        (settings-changed! (model-settings old)))
      (send search-field set-text! (model-text model))
      (send title-field set-text! (sequence-title (model-seq model)))
      (show-title!)
      (refresh-views! (or (not (eq? (model-seq old) (model-seq model)))
                          (not (eq? (model-settings old) (model-settings model)))
                          (not (eqv? (model-loaded old) (model-loaded model)))))
      (define before (sequence-entries (model-seq old)))
      (define now (sequence-entries (model-seq model)))
      (unless (equal? before now) (set! typed-last? #f))
      (when (and (> (length now) (length before)) (pair? before))
        (reveal-in! sequence-view (sub1 (length now))))
      (when (and (grid?) (model-index model))
        (reveal-in! side-view (model-index model)))
      (when (and sheet-window (not (and (eq? (model-seq old) (model-seq model))
                                        (eq? (model-settings old) (model-settings model)))))
        (send sheet-window refresh-all!))
      (when play? (play!)))

    ; Ctrl+Z is for whatever was done last: in the menu it would otherwise
    ; take the key away from the boxes of text.
    (define typed-last? #f)
    (define (typed! text current)
      (unless (string=? text current) (set! typed-last? #t)))
    (define (undo-or-redo! operation change)
      (define field
        (and typed-last?
             (for/first ([f (in-list (list search-field title-field))]
                         #:when (and (send f has-caret?)
                                     (send (send f get-editor) can-do-edit-operation? operation)))
               f)))
      (if field
          (send (send field get-editor) do-edit-operation operation)
          (update! change)))
    (define/public (undo!) (undo-or-redo! 'undo undo-edit))
    (define/public (redo!) (undo-or-redo! 'redo redo-edit))

    (define (change-settings! settings)
      (update! (lambda (m) (update-settings m settings))))

    (define (settings-changed! old)
      (define new (model-settings model))
      (define (changed? key) (not (equal? (hash-ref old key) (hash-ref new key))))
      (when (changed? 'theme) (set-ui-theme! (get-theme (hash-ref new 'theme))))
      (when (changed? 'language)
        (set-language! (hash-ref new 'language))
        (build-menus!))
      (when (or (changed? 'theme) (changed? 'language))
        (send search-field restyle)
        (send title-field restyle))
      (when (changed? 'variant-mode) (send bottom container-flow-modified))
      (when (changed? 'tuning) (send root container-flow-modified))
      (when (and (changed? 'sound?) (not (sound?))) (stop-audio))
      (send settings-timer start 400 #t)
      (when settings-window (send settings-window refresh-texts!)))

    ; Dragging the volume changes the settings many times in a second: the
    ; file is written when they stop changing.
    (define settings-timer
      (new timer% [notify-callback (lambda () (store-settings!))]))
    (define settings-error-shown? #f)
    (define (store-settings!)
      (send settings-timer stop)
      (with-handlers ([exn:fail?
                       (lambda (e)
                         (unless settings-error-shown?
                           (set! settings-error-shown? #t)
                           ((current-show-error) this (tr 'error-settings))))])
        (save-settings! (lasting-settings model))))

    ; Moving from one variant to the next leaves the sequence as it was.
    (define (refresh-views! sequence?)
      (for ([v (in-list views)] #:when (or sequence? (not (eq? v sequence-view))))
        (send v refresh)))

    ; A view that was never painted does not know yet how far it can scroll.
    (define (reveal-in! view index)
      (define-values (w h) (send view get-client-size))
      (reveal-card! view index w h (setting model 'diagram-style)
                    (if (eq? view sequence-view) (sequence-strings) (length (setting model 'tuning)))))

    ; The most strings that a saved chord has.
    (define (sequence-strings)
      (apply max 1 (map (lambda (e) (length (entry-tuning e)))
                        (sequence-entries (model-seq model)))))

    ; LAYOUT

    (define root
      (new layout-panel% [parent this]
           [minimum (lambda () (list MIN_WIDTH MIN_HEIGHT))]
           [arrange
            (lambda (w h)
              (define others (+ HEADER_HEIGHT NAME_HEIGHT INFO_HEIGHT))
              (define neck
                (min (neck-natural-height (- w (* 2 NECK_MARGIN)) (length (setting model 'tuning)))
                     (- h others BOTTOM_MIN)))
              (define tops (list 0 HEADER_HEIGHT (+ HEADER_HEIGHT NAME_HEIGHT)
                                 (+ HEADER_HEIGHT NAME_HEIGHT neck) (+ others neck)))
              (for/list ([y (in-list tops)]
                         [height (in-list (list HEADER_HEIGHT NAME_HEIGHT neck INFO_HEIGHT
                                                (- h others neck)))])
                (list 0 y w height)))]))

    (define (make-view parent paint [background theme-background])
      (new view% [parent parent] [style '(no-focus)] [background background]
           [paint (lambda (view dc w h) (paint view dc w h))]))

    (define header
      (new layout-panel% [parent root]
           [minimum (lambda () (list MIN_WIDTH HEADER_HEIGHT))]
           [arrange (lambda (w h)
                      (define logo-w 184)
                      (define tools-w (min 540 (quotient (* w 46) 100)))
                      (list (list 0 0 logo-w h)
                            (list logo-w 0 (- w logo-w tools-w) h)
                            (list (- w tools-w) 0 tools-w h)))]))
    (define logo-view (make-view header (lambda args (apply paint-logo args))))
    (define search-field
      (new field% [parent header]
           [placeholder (lambda () (tr 'search-placeholder))]
           [changed (lambda (text)
                      (typed! text (model-text model))
                      (update! (lambda (m) (set-search m text))))]
           [special
            (lambda (key)
              (case key
                [(escape) (update! (lambda (m) (set-search m ""))) #t]
                [(#\return numpad-enter)
                 (send neck-view focus)
                 (play!)
                 #t]
                ; In one line of text these two have nothing else to do.
                [(up) (step! -1) #t]
                [(down) (step! 1) #t]
                ; At the end of the text neither do these, once the variants
                ; are being gone through.
                [(right) (and (past-text?) (begin (step! 1) #t))]
                [(end) (and (past-text?) (begin (go-to-last!) #t))]
                [(left) (and (past-text?) (> (model-index model) 0) (begin (step! -1) #t))]
                [(home) (and (past-text?) (> (model-index model) 0) (begin (go-to! 0) #t))]
                [else #f]))]))
    (define (past-text?)
      (and (model-index model) (send search-field caret-at-end?)))
    (define header-view (make-view header (lambda args (apply paint-header args))))

    (define name-view (make-view root (lambda args (apply paint-name args))))

    (define neck-hover #f) ; what neck-hit returned

    (define neck-view
      (new (class view%
             (super-new)
             (inherit get-client-size refresh set-cursor)
             (define/override (on-event event)
               (define-values (w h) (get-client-size))
               (define type (send event get-event-type))
               (define hit
                 (and (not (eq? type 'leave))
                      (not (eq? (model-mode model) 'unknown))
                      (neck-hit (- w (* 2 NECK_MARGIN)) h
                                (- (send event get-x) NECK_MARGIN) (send event get-y)
                                #:strings (length (setting model 'tuning))
                                #:capo (setting model 'capo)
                                #:left? (setting model 'left-handed?))))
               (when (eq? type 'left-down)
                 (forget-focus! this)
                 (send this focus)
                 (when hit (press-neck! (car hit) (cdr hit))))
               (unless (equal? hit neck-hover)
                 (set! neck-hover hit)
                 (set-cursor (and hit HAND))
                 (refresh))))
           [parent root]
           [paint (lambda (view dc w h) (paint-neck view dc w h))]))

    (define info-view (make-view root (lambda args (apply paint-info args))))

    (define bottom
      (new layout-panel% [parent root]
           [minimum (lambda () (list MIN_WIDTH BOTTOM_MIN))]
           [arrange (lambda (w h)
                      (define side-w
                        (if (eq? (setting model 'variant-mode) 'grid)
                            (quotient (* w 46) 100)
                            (max 230 (quotient (* w 22) 100))))
                      (list (list 0 0 (- w side-w) h)
                            (list (- w side-w) 0 side-w h)))]))

    (define SEQUENCE_HEAD 50)
    (define sequence-box
      (new layout-panel% [parent bottom]
           [minimum (lambda () (list 400 BOTTOM_MIN))]
           [arrange (lambda (w h)
                      (define tools-w (min (- w 180) 340))
                      (list (list 0 0 12 SEQUENCE_HEAD)
                            (list 12 0 (- w tools-w 12) SEQUENCE_HEAD)
                            (list (- w tools-w) 0 tools-w SEQUENCE_HEAD)
                            (list 0 SEQUENCE_HEAD w (- h SEQUENCE_HEAD))))]))
    (define sequence-corner (make-view sequence-box void theme-panel))
    (define title-field
      (new field% [parent sequence-box] [behind theme-panel] [margin 8]
           [placeholder (lambda () (tr 'sheet-title-placeholder))]
           [changed (lambda (text)
                      (typed! text (sequence-title (model-seq model)))
                      (update! (lambda (m) (set-title m text))))]
           [special (lambda (key)
                      (and (memv key '(escape #\return numpad-enter))
                           (begin (send neck-view focus) #t)))]))
    (define sequence-tools
      (make-view sequence-box (lambda args (apply paint-sequence-tools args)) theme-panel))
    (define sequence-view
      (make-view sequence-box (lambda args (apply paint-sequence args)) theme-panel))

    (define side-view (make-view bottom (lambda args (apply paint-side args))))

    (define views (list logo-view header-view name-view neck-view info-view
                        sequence-corner sequence-tools sequence-view side-view))

    ; For the tests.
    (define/public (get-view name)
      (case name
        [(search) search-field]
        [(header) header-view]
        [(name) name-view]
        [(neck) neck-view]
        [(info) info-view]
        [(title) title-field]
        [(tools) sequence-tools]
        [(sequence) sequence-view]
        [(side) side-view]
        [(settings) settings-window]
        [(sheet) sheet-window]))

    ; NAMES

    (define (name-of ch) (chord-name ch (setting model 'notation)))
    (define (grid?)
      (and (eq? (setting model 'variant-mode) 'grid) (eq? (model-mode model) 'search)))

    ; ACTIONS

    (define (step! step) (update! (lambda (m) (step-variant m step)) #:play? #t))
    (define (go-to! index) (update! (lambda (m) (select-variant m index)) #:play? #t))
    (define (go-to-last!) (go-to! (sub1 (length (model-variants model)))))
    (define (release!) (update! release-all))
    (define (save-chord!)
      (update! save-chord)
      ; Whoever is typing one chord after another writes over the last one.
      (when (send search-field has-caret?) (send search-field focus)))
    (define (search! ch) (update! (lambda (m) (search-chord m ch))))

    (define (press-neck! string fret)
      (update! (lambda (m) (click-neck m string fret)))
      ; While a position is being built, each finger is heard on its own.
      (when (and (eq? (model-mode model) 'build)
                 (number? fret)
                 (eqv? fret (list-ref (model-shape model) string)))
        (ring (list (+ (list-ref (setting model 'tuning) string) fret (setting model 'capo))))))

    (define (use-key event)
      (define plain? (not (or (send event get-control-down) (send event get-meta-down)
                              (send event get-alt-down))))
      (define searching? (pair? (model-variants model)))
      (define (do action) (action) #t)
      (and plain?
           (case (send event get-key-code)
             [(left up) (and searching? (do (lambda () (step! -1))))]
             [(right down) (and searching? (do (lambda () (step! 1))))]
             [(home) (and searching? (do (lambda () (go-to! 0))))]
             [(end) (and searching? (do go-to-last!))]
             [(#\space) (do play!)]
             [(escape) (do (lambda () (update! (lambda (m) (set-search m "")))))]
             [else #f])))

    ; PAINTING

    (define (secondary) (theme-secondary (ui-theme)))

    (define (paint-logo view dc w h)
      (draw-logo dc MARGIN (/ (- h 28) 2) 28)
      (draw-label dc (tr 'app-name) (+ MARGIN 38) (/ h 2) #:size 18 #:weight 'bold))

    ; "Estándar · E A D G B E · Capo 2", or less if there is no room.
    (define (instrument-text dc room)
      (define tuning (setting model 'tuning))
      (define capo (setting model 'capo))
      (define preset (tuning-preset tuning))
      (define strings (tuning-label tuning (if (eq? (setting model 'notation) 'latin) 'latin 'american)))
      (define tail
        (string-append (if (zero? capo) "" (string-append " · " (tr 'capo-label capo)))
                       (if (borrowed? model) (string-append " · " (tr 'of-the-song)) "")))
      (define full
        (string-append (if preset (tr-option 'tuning preset) (tr 'tuning-custom)) " · " strings tail))
      (if (<= (button-width dc full) room) full (string-append strings tail)))

    (define (paint-header view dc w h)
      (define y (/ (- h BUTTON_HEIGHT) 2))
      (define settings-w (+ 8 (button-width dc (tr 'settings-title))))
      (define settings-x (- w MARGIN settings-w))
      (draw-button view dc 'settings settings-x y settings-w BUTTON_HEIGHT
                   (tr 'settings-title) (lambda () (show-settings!)))
      (define room (- settings-x 8 12 38))
      (define text (instrument-text dc room))
      (define text-w (min room (button-width dc text)))
      (define text-x (- settings-x 8 text-w))
      (draw-button view dc 'instrument text-x y text-w BUTTON_HEIGHT text
                   (lambda () (show-settings!)))
      (draw-button view dc 'sound (- text-x 38) y BUTTON_HEIGHT BUTTON_HEIGHT #f
                   (and (audio-available?)
                        (lambda ()
                          (change-settings! (hash-set (model-settings model) 'sound? (not (sound?))))))
                   #:icon (if (and (sound?) (audio-available?)) 'sound 'mute)
                   #:tip (cond [(not (audio-available?)) (tr 'sound-unavailable)]
                               [(sound?) (tr 'sound-off)]
                               [else (tr 'sound-on)])))

    (define (paint-name view dc w h)
      (define tools-x (paint-name-tools view dc w h))
      (define room (- tools-x MARGIN 24))
      (define mode (model-mode model))
      (define names (shape-names model))
      (define main (current-chord model))
      (define count (length (sounding-midis model)))
      (define-values (whole-title size color)
        (cond
          [(eq? mode 'unknown) (values (string-trim (model-text model)) BIG_NAME (secondary))]
          [main (values (name-of main) BIG_NAME (theme-foreground (ui-theme)))]
          [(zero? count) (values (tr 'shape-empty) 24 (secondary))]
          [else
           (values (nameless-text (current-shape model) (setting model 'tuning)
                                  (model-settings model))
                   28
                   (if (< count 3) (theme-foreground (ui-theme)) (secondary)))]))
      (define y 34)
      (define tags (if main (name-tags names) '()))
      (define tags-w (for/sum ([tag (in-list tags)]) (+ 16 (label-width dc tag 15))))
      (define title-room (max 120 (- room tags-w)))
      (define title-size
        (let ([natural (label-width dc whole-title size 'bold)])
          (if (> natural title-room) (max SMALLEST_NAME (* size (/ title-room natural) 0.98)) size)))
      (define title (fit-text dc whole-title title-room title-size 'bold))
      (define title-w
        (if (and main (eq? mode 'build))
            (draw-link view dc 'name title MARGIN y (lambda () (search! main))
                       #:size title-size #:color color #:tip (tr 'shape-use-name (name-of main)))
            (begin
              (draw-label dc title MARGIN y #:size title-size #:weight 'bold #:color color)
              (label-width dc title title-size 'bold))))
      (for/fold ([x (+ MARGIN title-w 16)] #:result (void)) ([tag (in-list tags)])
        (draw-label dc tag x (+ y 5) #:size 15 #:color (secondary))
        (+ x 16 (label-width dc tag 15)))
      ; The other names. While building, a click makes one the main name;
      ; with a chord in the search box it is another search.
      (define others (if main (filter (lambda (n) (not (equal? (naming-chord n) main))) names) '()))
      (when (pair? others)
        (define label (tr 'shape-also))
        (draw-label dc label MARGIN 72 #:color (secondary))
        (for/fold ([x (+ MARGIN 8 (label-width dc label))] #:result (void))
                  ([n (in-list others)])
          (define ch (naming-chord n))
          (define text (name-of ch))
          (define width (label-width dc text TEXT_SIZE 'bold))
          (when (< (+ x width) (+ MARGIN room))
            (draw-link view dc (list 'also ch) text x 72
                       (if (eq? mode 'build)
                           (lambda () (update! (lambda (m) (promote-name m ch))))
                           (lambda () (search! ch)))))
          (+ x width 18))))

    ; What the big name does not say about the position on show.
    (define (name-tags names)
      (define sounding (sounding-chord model))
      (define v (current-voicing model))
      (append (if sounding (list (tr 'sounds-as (name-of sounding))) '())
              (if (and v (voicing-inversion? v)) (list (tr 'inversion)) '())
              (if (and (pair? names) (naming-no-fifth? (first names))) (list (tr 'shape-no-fifth)) '())))

    ; Returns where the buttons start.
    (define (paint-name-tools view dc w h)
      (define right (- w MARGIN))
      (define search? (eq? (model-mode model) 'search))
      (define index (model-index model))
      (define count (length (model-variants model)))
      (when search?
        (define counter (tr 'variant-count (if index (add1 index) 0) count))
        (define counter-w (max 104 (+ 20 (label-width dc counter 15 'bold))))
        (define back? (and index (> index 0)))
        (define forth? (and index (< index (sub1 count))))
        (define (arrow id x icon tip action)
          (draw-button view dc id x 11 34 BUTTON_HEIGHT #f action #:icon icon #:tip tip))
        (define total (+ counter-w (* 4 34) 8))
        (define x (- right total))
        (arrow 'first x 'first (tr 'variant-first) (and back? (lambda () (go-to! 0))))
        (arrow 'previous (+ x 38) 'left (tr 'variant-previous) (and back? (lambda () (step! -1))))
        (draw-label dc counter (+ x 72 (/ counter-w 2)) 26 #:size 15 #:weight 'bold #:align 'center)
        (arrow 'next (+ x 72 counter-w) 'right (tr 'variant-next)
               (and forth? (lambda () (step! 1))))
        (arrow 'last (+ x 110 counter-w) 'last (tr 'variant-last) (and forth? go-to-last!)))
      ; From right to left, the main action at the edge.
      (define loaded (model-loaded model))
      (define saveable? (can-save-chord? model))
      (define buttons
        (append
         (list (list 'save (tr 'sequence-save-chord) (and saveable? save-chord!) 'primary #f))
         (if loaded
             (list (list 'replace (tr 'sequence-replace (add1 loaded))
                         (and saveable? (lambda () (update! replace-loaded))) 'plain #f))
             '())
         (list (list 'play (tr 'sound-play) (and saveable? (sound?) (audio-available?) play!)
                     'plain 'play))
         (if (anything-marked? model)
             (list (list 'release
                         (if (eq? (model-mode model) 'build) (tr 'clear-neck) (tr 'release-all))
                         release! 'plain #f))
             '())))
      (define left
        (for/fold ([x right]) ([b (in-list buttons)])
          (define width (button-width dc (second b) (fifth b)))
          (draw-button view dc (first b) (- x width) 52 width BUTTON_HEIGHT (second b) (third b)
                       #:kind (fourth b) #:icon (fifth b))
          (- x width 8)))
      (min left (- right 260)))

    (define (paint-neck view dc w h)
      (define tuning (setting model 'tuning))
      (define notation (if (eq? (setting model 'notation) 'latin) 'latin 'american))
      (define-values (ox oy) (send dc get-origin))
      (send dc set-origin (+ ox NECK_MARGIN) oy)
      (draw-neck dc (- w (* 2 NECK_MARGIN)) h
                 #:theme (ui-theme) #:tuning tuning
                 #:capo (setting model 'capo) #:left? (setting model 'left-handed?)
                 #:markers (neck-markers model) #:mutes (neck-mutes model)
                 #:pinned-mutes (neck-pinned-mutes model) #:barre (neck-barre model)
                 #:string-labels (string-split (tuning-label tuning notation))
                 #:hover neck-hover)
      (send dc set-origin ox oy))

    (define (paint-info view dc w h)
      (define legend-x (paint-legend dc (- w MARGIN) 16))
      (define ch (current-chord model))
      (define pcs (map (lambda (m) (modulo (- m (setting model 'capo)) 12)) (sounding-midis model)))
      (when (pair? pcs)
        (define notation (setting model 'notation))
        (define text
          (if (eq? notation 'both)
              (string-append (note-list pcs ch 'american " – ") "   ("
                             (note-list pcs ch 'latin " – ") ")")
              (note-list pcs ch notation " – ")))
        (draw-label dc (fit-text dc (tr 'shape-notes text) (- legend-x MARGIN 16) 15) MARGIN 16
                    #:size 15))
      (paint-message view dc w 42)
      (draw-line dc 0 (- h 0.5) w (- h 0.5)))

    ; Only the colours that are on the neck. Returns where it starts.
    (define (paint-legend dc right y)
      (define seen (map (lambda (m) (if (eq? (marker-style m) 'foreign) 'foreign (marker-role m)))
                        (neck-markers model)))
      (define ch (current-chord model))
      (define entries
        (if ch
            (for/list ([role (in-list ROLES)]
                       [text (in-list (list (tr 'role-root) (tr 'role-third) (tr 'role-fifth)
                                            (tr 'role-seventh) (tr 'role-extra) (tr 'role-foreign)))]
                       #:when (memq role seen))
              (cons role text))
            '()))
      (for/fold ([x right]) ([e (in-list (reverse entries))])
        (define left (- x (label-width dc (cdr e) SMALL_SIZE)))
        (draw-label dc (cdr e) left y #:size SMALL_SIZE #:color (secondary))
        (fill-box dc (- left 16) (- y 5.5) 11 11 (role-color (ui-theme) (car e)) #:radius 6)
        (- left 34)))

    (define (paint-message view dc w y)
      (define message (model-message model))
      (define room (- w (* 2 MARGIN)))
      (define (say text [color (secondary)] #:room [room room])
        (define shown (fit-text dc text room))
        (draw-label dc shown MARGIN y #:color color)
        (label-width dc shown))
      (define danger (theme-danger (ui-theme)))
      (case (first message)
        [(build) (say (string-append (tr 'help-build) " " (tr 'help-nut)))]
        [(unknown)
         ; A long text is cut, but never the advice that comes after it.
         (define around (label-width dc (tr 'search-unknown "")))
         (say (tr 'search-unknown (fit-text dc (second message) (- room around 4))) danger)]
        [(none) (say (tr 'variants-none (name-of (model-chord model))) danger)]
        [(none-pinned) (say (tr 'variants-none-pinned (name-of (model-chord model))) danger)]
        [(pinned) (say (string-append (tr 'help-pinned) " " (tr 'help-escape)))]
        [(grid) (say (string-append (tr 'help-pin) " " (tr 'help-grid) " " (tr 'help-escape)))]
        [(pin) (say (string-append (tr 'help-pin) " " (tr 'help-nut) " " (tr 'help-escape)))]
        [(foreign)
         (define-values (pc ch suggestion) (apply values (cdr message)))
         (define notation (prose-notation (setting model 'notation)))
         (define chord-notation (if (eq? (setting model 'notation) 'latin) 'latin 'american))
         (define note (note-name pc notation #:chord ch)) ; as its dot says it
         (define explanation
           (tr 'foreign-note note (chord-name ch chord-notation)
               (note-list (chord-pcs ch) ch notation ", ")))
         (cond
           [suggestion
            (define name (chord-name suggestion chord-notation))
            (define text (string-append explanation " " (tr 'foreign-suggestion note)))
            (define text-w (say text (theme-foreground (ui-theme))
                                #:room (- room 10 (label-width dc name TEXT_SIZE 'bold))))
            ; The pins stay, so that the list has what the user was after.
            (draw-link view dc 'suggestion name (+ MARGIN text-w 5) y
                       (lambda () (update! (lambda (m) (set-search m name)))))]
           [else (say explanation (theme-foreground (ui-theme)))])]))

    (define (paint-sequence-tools view dc w h)
      (define entries (sequence-entries (model-seq model)))
      (define y (/ (- h BUTTON_HEIGHT) 2))
      (define clear-w (button-width dc (tr 'sequence-clear)))
      (define see-w (button-width dc (tr 'sequence-view)))
      (define clear-x (- w 14 clear-w))
      (define see-x (- clear-x 8 see-w))
      (draw-button view dc 'clear clear-x y clear-w BUTTON_HEIGHT (tr 'sequence-clear)
                   (and (pair? entries) clear-sequence!) #:danger? #t)
      (draw-button view dc 'see see-x y see-w BUTTON_HEIGHT (tr 'sequence-view) show-sheet!)
      (define count (length entries))
      (draw-label dc (fit-text dc (if (= count 1) (tr 'sequence-count-one) (tr 'sequence-count count))
                               (- see-x 16))
                  10 (/ h 2) #:color (secondary)))

    (define (paint-sequence view dc w h)
      (define entries (list->vector (sequence-entries (model-seq model))))
      (define count (vector-length entries))
      (define settings (model-settings model))
      (define (edit change) (update! (lambda (m) (edit-sequence m change))))
      (cond
        [(zero? count)
         (draw-label dc (tr 'sequence-empty) (/ w 2) (- (/ h 2) 12) #:align 'center
                     #:size 15 #:color (secondary))]
        [else
         (draw-cards view dc 0 0 w h count
                     (lambda (i) (entry->card (vector-ref entries i) settings))
                     (lambda (i) (update! (lambda (m) (load-entry m i)) #:play? #t))
                     #:style (setting model 'diagram-style) #:strings (sequence-strings)
                     #:left? (setting model 'left-handed?)
                     #:selected (model-loaded model)
                     #:note (lambda (c)
                              (and (not (eq? (tuning-preset (card-tuning c)) 'standard))
                                   (tuning-name (card-tuning c) settings)))
                     #:tools
                     (lambda (i)
                       (list
                        (list 'move-left 'left (tr 'sequence-move-left)
                              (and (> i 0) (lambda () (edit (lambda (s) (sequence-move s i -1))))) #f)
                        (list 'move-right 'right (tr 'sequence-move-right)
                              (and (< i (sub1 count))
                                   (lambda () (edit (lambda (s) (sequence-move s i 1))))) #f)
                        (list 'duplicate 'plus (tr 'sequence-duplicate)
                              (lambda () (edit (lambda (s) (sequence-duplicate s i)))) #f)
                        (list 'delete 'close (tr 'sequence-delete)
                              (lambda () (edit (lambda (s) (sequence-remove s i)))) #t))))]))

    ; At the side of the sequence: all the variants, or the position on show
    ; as it will be saved.
    (define (paint-side view dc w h)
      (define settings (model-settings model))
      (define tuning (setting model 'tuning))
      (define capo (setting model 'capo))
      (define shape (current-shape model))
      (cond
        [(and (grid?) (pair? (model-variants model)))
         (define variants (list->vector (model-variants model)))
         (define ch (model-chord model))
         (draw-cards view dc 0 0 w h (vector-length variants)
                     (lambda (i)
                       (define v (vector-ref variants i))
                       (entry->card (entry (voicing-chord v ch) (voicing-frets v) tuning 0) settings))
                     go-to!
                     #:spread? #t #:style (setting model 'diagram-style)
                     #:strings (length tuning)
                     #:left? (setting model 'left-handed?)
                     #:selected (model-index model))]
        [shape
         (define c (entry->card (entry (current-chord model) shape tuning capo) settings))
         (define size (min (- h 24) 230))
         (draw-diagram dc 16 (/ (- h size) 2) (- w 32) size
                       #:theme (ui-theme) #:style (setting model 'diagram-style)
                       #:left? (setting model 'left-handed?)
                       #:name (card-name c) #:shape shape #:tuning tuning
                       #:roles (card-roles c) #:labels (card-labels c))]
        [else
         (define lines (wrap-text dc (tr 'preview-empty) (- w 60)))
         (for ([line (in-list lines)] [i (in-naturals)])
           (draw-label dc line (/ w 2) (+ (/ h 2) -12 (* 20 (- i (/ (sub1 (length lines)) 2))))
                       #:align 'center #:color (secondary)))])
      (draw-line dc 0.5 0 0.5 h))

    ; OTHER WINDOWS

    (define settings-window #f)
    (define/public (show-settings!)
      (unless settings-window
        (set! settings-window
              (new settings-window% [parent this]
                   [settings (lambda () (model-settings model))]
                   [change! (lambda (s) (change-settings! s))]
                   [restore! (lambda (s) (update! (lambda (m) (restore-settings m s))))]
                   [ring (lambda (midis) (ring midis))])))
      (send settings-window show #t))

    (define sheet-window #f)
    (define (show-sheet!)
      (unless sheet-window
        (set! sheet-window
              (new sheet-window% [parent this]
                   [get-sequence (lambda () (model-seq model))]
                   [get-settings (lambda () (model-settings model))]
                   [change-title! (lambda (text) (update! (lambda (m) (set-title m text))))]
                   [get-directory (lambda () (file-directory))])))
      (send sheet-window refresh-all!)
      (send sheet-window show #t))

    ; FILES

    (define (file-directory)
      (and (model-path model) (path-only (model-path model))))

    (define (sequence-name)
      (define title (string-trim (sequence-title (model-seq model))))
      (cond
        [(non-empty-string? title) title]
        [(model-path model) (path->string (path-replace-extension
                                           (file-name-from-path (model-path model)) #""))]
        [else (tr 'untitled)]))

    (define (show-title!)
      (define text
        (if (model-dirty? model)
            (tr 'window-title-dirty (sequence-name))
            (tr 'window-title (sequence-name))))
      (unless (equal? text (send this get-label)) (send this set-label text)))

    (define (clear-sequence!)
      (when ((current-ask-yes-no) this (tr 'sequence-clear-title) (tr 'sequence-clear-confirm)
                                  (tr 'sequence-clear))
        (update! (lambda (m) (edit-sequence m sequence-clear)))))

    (define (remember-file! path)
      (change-settings! (hash-set (model-settings model) 'last-sequence
                                  (and path (path->string (path->complete-path path))))))

    ; The file as it was when it was last read or written here. It can also be
    ; edited by hand, and saving must not take that away without asking.
    (define on-disk #f)
    (define (keep-contents! path) (set! on-disk (file->bytes path)))
    (define (may-write? path)
      (or (not (equal? path (model-path model)))
          (not (file-exists? path))
          (equal? (file->bytes path) on-disk)
          ((current-ask-yes-no) this (tr 'changed-outside-title)
                                (tr 'changed-outside (path->string (file-name-from-path path)))
                                (tr 'save-anyway))))

    ; -> whether it was saved
    (define (save-to! path)
      (with-handlers ([exn:fail?
                       (lambda (e)
                         ((current-show-error) this (tr 'error-save (path->string path)))
                         #f)])
        (and (may-write? path)
             (begin
               (save-sequence! (model-seq model) path)
               (keep-contents! path)
               (update! (lambda (m) (sequence-saved m path)))
               (remember-file! path)
               #t))))

    (define/public (save!)
      (if (model-path model) (save-to! (model-path model)) (save-as!)))

    (define/public (save-as!)
      (define path
        (ask-new-file (tr 'save-dialog) this (file-directory)
                      (file-name-for (if (or (model-path model)
                                             (non-empty-string? (sequence-title (model-seq model))))
                                         (sequence-name)
                                         ""))
                      (list (tr 'files-sequence) SEQUENCE_FILTER)))
      (and path (save-to! path)))

    ; Whether the current sequence can go away.
    (define (let-go?)
      (or (not (model-dirty? model))
          (case ((current-ask-save) this (sequence-name))
            [(save) (save!)]
            [(discard) #t]
            [else #f])))

    (define/public (new!)
      (when (let-go?)
        (update! new-sequence)
        (remember-file! #f)))

    (define/public (open!)
      (when (let-go?)
        (define path ((current-ask-file) 'open (tr 'open-dialog) this (file-directory) #f
                                         (list (tr 'files-sequence) SEQUENCE_FILTER)))
        (when path (open-file! path))))

    (define (open-file! path)
      (with-handlers ([exn:fail?
                       (lambda (e)
                         ((current-show-error)
                          this
                          (string-append (tr 'error-open (path->string path))
                                         ; Only these messages are written for the user.
                                         (if (exn:fail:user? e)
                                             (string-append "\n\n" (exn-message e))
                                             "")))
                         #f)])
        (define s (load-sequence path))
        (keep-contents! path)
        (update! (lambda (m) (sequence-opened m s path)))
        (remember-file! path)
        #t))

    ; The program starts where it was left.
    (define/public (open-last!)
      (define last-one (setting model 'last-sequence))
      (when last-one
        (define path (string->path last-one))
        (cond
          [(not (file-exists? path))
           ((current-show-error) this (tr 'error-last-sequence last-one))
           (remember-file! #f)]
          [else (open-file! path)])))

    ; MENUS

    (define menu-bar (new menu-bar% [parent this]))

    (define (build-menus!)
      (for ([item (in-list (send menu-bar get-items))]) (send item delete))
      (define (menu title) (new menu% [label title] [parent menu-bar]))
      (define (item parent text action [shortcut #f] [prefix (get-default-shortcut-prefix)])
        (new menu-item% [parent parent] [label text] [callback (lambda _ (action))]
             [shortcut shortcut] [shortcut-prefix prefix]))
      (define (line parent) (new separator-menu-item% [parent parent]))

      (define file (menu (tr 'menu-file)))
      (item file (tr 'menu-new) (lambda () (new!)) #\n)
      (item file (tr 'menu-open) (lambda () (open!)) #\o)
      (line file)
      (item file (tr 'menu-save) (lambda () (save!)) #\s)
      (item file (tr 'menu-save-as) (lambda () (save-as!)) #\s
            (cons 'shift (get-default-shortcut-prefix)))
      (line file)
      (item file (tr 'menu-settings) (lambda () (show-settings!)) #\,)
      (unless (current-eventspace-has-standard-menus?)
        (line file)
        (item file (tr 'menu-quit) (lambda () (quit!)) #\q))

      (define chord-menu (menu (tr 'menu-chord)))
      (item chord-menu (tr 'menu-search) (lambda () (send search-field focus)) #\f)
      (line chord-menu)
      (item chord-menu (tr 'variant-previous) (lambda () (step! -1)))
      (item chord-menu (tr 'variant-next) (lambda () (step! 1)))
      (item chord-menu (tr 'sound-play) play! #\p)
      (line chord-menu)
      (item chord-menu (tr 'release-all) release! #\r)
      (item chord-menu (tr 'sequence-save-chord) save-chord! #\d)

      (define sequence-menu (menu (tr 'menu-sequence)))
      ; Never disabled: that would leave the boxes of text without the key.
      (item sequence-menu (tr 'undo) (lambda () (undo!)) #\z)
      (item sequence-menu (tr 'redo) (lambda () (redo!)) #\z
            (cons 'shift (get-default-shortcut-prefix)))
      (line sequence-menu)
      (item sequence-menu (tr 'sequence-view) show-sheet! #\e)
      (item sequence-menu (tr 'sequence-clear)
            (lambda () (when (pair? (sequence-entries (model-seq model))) (clear-sequence!))))

      (define help (menu (tr 'menu-help)))
      (item help (tr 'menu-how-to) (lambda () (show-how-to this)))
      (item help (tr 'menu-about) (lambda () (show-about this))))

    ; CLOSING

    (define/public (quit!)
      (when (send this can-close?)
        (send this on-close)
        (send this show #f)))

    (define/augment (can-close?)
      (and (inner #t can-close?) (let-go?)))

    (define/augment (on-close)
      (stop-audio)
      (store-settings!)
      (for ([w (in-list (list settings-window sheet-window))]) (when w (send w show #f)))
      (inner (void) on-close))

    (set-language! (setting model 'language))
    (set-ui-theme! (get-theme (setting model 'theme)))
    (send search-field restyle)
    (send title-field restyle)
    (build-menus!)
    (show-title!)))

(define HAND (make-object cursor% 'hand))

; START
;;;;;;;

(define (start-app)
  (define window (new main-window%))
  (define icon (make-icon 64))
  (send window set-icon icon #f 'both)
  (application-quit-handler (lambda () (send window quit!)))
  (application-about-handler (lambda () (show-about window)))
  (application-preferences-handler (lambda () (send window show-settings!)))
  (send window center)
  (send window show #t)
  (send (send window get-view 'search) focus)
  (send window open-last!)
  window)
