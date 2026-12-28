#lang racket/base

; The settings. Every change applies at once: there is nothing to accept.

(require racket/class
         racket/gui/base
         racket/list
         racket/math
         "COLORS.rkt"
         "DIALOGS.rkt"
         "I18N.rkt"
         "SETTINGS.rkt"
         "TUNINGS.rkt"
         "WIDGETS.rkt")

(provide settings-window%
         with-string-count
         move-string)

; TUNING
;;;;;;;;;

(define MIN_STRINGS 3)
(define MAX_STRINGS 10)
(define A_FOURTH 5)

; Strings come and go on the low side, as from a guitar to a seven-string one
; or from a bass to a five-string one. A string that would be too low to
; exist goes on the other side. #f when there cannot be so many.
(define (with-string-count tuning count)
  (define now (length tuning))
  (cond
    [(not (<= MIN_STRINGS count MAX_STRINGS)) #f]
    [(= count now) tuning]
    [(< count now) (with-string-count (rest tuning) count)]
    [else
     (define candidates
       (list (cons (- (first tuning) A_FOURTH) tuning)
             (append tuning (list (+ (last tuning) A_FOURTH)))))
     (define wider (findf valid-tuning? candidates))
     (and wider (with-string-count wider count))]))

; One semitone up or down on one string, or #f past the limits.
(define (move-string tuning index step)
  (define moved (list-set tuning index (+ step (list-ref tuning index))))
  (and (valid-tuning? moved) moved))

; WINDOW
;;;;;;;;;

(define WIDTH 700)
(define MARGIN 26)
(define ROW 46)
(define CONTROL_ROOM 410)

; settings: -> the current ones; change!: receives the new ones; restore!: the
; same, when they are the initial ones.
; ring: plays a list of MIDI notes, to hear a string while it is tuned.
(define settings-window%
  (class (keyboard-mixin frame%)
    (init-field settings change! restore! ring)
    (super-new [label (tr 'settings-title)] [width WIDTH] [height 760]
               [stops (lambda () (list view))]
               [other-key (lambda (event typing?)
                            (and (eq? (send event get-key-code) 'escape)
                                 (send this show #f)
                                 #t))])

    (define view
      (new view% [parent this] [min-width WIDTH] [min-height 420]
           [paint (lambda (view dc w h) (paint-settings view dc w h))]))
    (define/public (get-view) view)

    (define/public (refresh-texts!)
      (send this set-label (tr 'settings-title))
      (send view refresh))

    (define (set-key! key value) (change! (hash-set (settings) key value)))

    ; The height is known after painting once, and does not change much.
    (define content-height 0)

    (define (paint-settings view dc w h)
      (define s (settings))
      (define right (- w MARGIN SCROLLBAR_WIDTH))
      (define t (ui-theme))

      (define (heading y text)
        (draw-label dc text MARGIN (+ y 28) #:size 16 #:weight 'bold #:color (theme-accent t))
        (draw-line dc MARGIN (+ y 45) right (+ y 45))
        (+ y 54))

      (define (row y text draw [height BUTTON_HEIGHT])
        (draw-label dc text MARGIN (+ y (/ ROW 2)))
        (draw (+ y (/ ROW 2)))
        (+ y (- ROW BUTTON_HEIGHT) height))

      (define (options-row y key)
        (define options
          (for/list ([value (in-list (cdr (assq key SETTINGS_OPTIONS)))])
            (cons value (tr-option key value))))
        (row y (tr key)
             (lambda (middle)
               (draw-choices view dc key right (- middle (/ BUTTON_HEIGHT 2)) CONTROL_ROOM options
                             (hash-ref s key) (lambda (value) (set-key! key value))))
             (choices-height dc options CONTROL_ROOM)))

      (define (toggle-row y key text)
        (row y text
             (lambda (middle)
               (draw-toggle view dc key right middle (hash-ref s key)
                            (lambda () (set-key! key (not (hash-ref s key))))))))

      (define (capo-row y)
        (define capo (hash-ref s 'capo))
        (row y (tr 'capo)
             (lambda (middle)
               (draw-stepper view dc 'capo right middle 220
                             (if (zero? capo) (tr 'capo-none) (tr 'capo-fret capo))
                             (and (> capo 0) (lambda () (set-key! 'capo (sub1 capo))))
                             (and (< capo MAX_CAPO) (lambda () (set-key! 'capo (add1 capo))))))))

      (define tuning (hash-ref s 'tuning))
      (define (tune! new) (set-key! 'tuning new))

      ; Buttons one after the other, in as many lines as they need.
      (define (preset-rows y)
        (define preset (tuning-preset tuning))
        (define-values (_x bottom)
          (for/fold ([x MARGIN] [y y]) ([p (in-list TUNING_PRESETS)])
            (define text (tr-option 'tuning (car p)))
            (define width (button-width dc text))
            (define fits? (<= (+ x width) right))
            (define left (if fits? x MARGIN))
            (define top (if fits? y (+ y BUTTON_HEIGHT 7)))
            (draw-button view dc (list 'preset (car p)) left top width BUTTON_HEIGHT text
                         (lambda () (tune! (cdr p))) #:selected? (eq? preset (car p)))
            (values (+ left width 7) top)))
        (+ bottom BUTTON_HEIGHT 8))

      (define (string-count-row y)
        (define count (length tuning))
        (define fewer (with-string-count tuning (sub1 count)))
        (define more (with-string-count tuning (add1 count)))
        (row y (tr 'tuning-strings)
             (lambda (middle)
               (draw-stepper view dc 'strings right middle 130 (number->string count)
                             (and fewer (lambda () (tune! fewer)))
                             (and more (lambda () (tune! more)))
                             #:less-tip (tr 'tuning-fewer) #:more-tip (tr 'tuning-more)))))

      ; A column per string, the lowest place of the neck on the left.
      (define (strings-table y)
        (define count (length tuning))
        (define column (min 74 (/ (- right MARGIN) count)))
        (define start (+ MARGIN (/ (- right MARGIN (* column count)) 2)))
        (define box-w (- column 6))
        (define names (tuning-names tuning))
        (for ([midi (in-list tuning)] [name (in-list names)] [i (in-naturals)])
          (define x (+ start 3 (* i column)))
          (define middle (+ x (/ box-w 2)))
          (define (arrow id top icon step)
            (define moved (move-string tuning i step))
            (draw-button view dc (list id i) x top box-w 26 #f
                         (and moved (lambda ()
                                      (tune! moved)
                                      (ring (list (list-ref moved i)))))
                         #:icon icon))
          (draw-label dc (number->string (- count i)) middle (+ y 8) #:size 11.5
                      #:color (theme-secondary t) #:align 'center)
          (arrow 'raise (+ y 20) 'plus 1)
          (fill-box dc x (+ y 50) box-w 38 (theme-field t) #:border (theme-border t))
          (draw-label dc name middle (+ y 69) #:size 16 #:weight 'bold #:align 'center)
          (arrow 'lower (+ y 92) 'minus -1))
        (+ y 130))

      (define (volume-row y)
        (define volume (hash-ref s 'volume))
        (row y (tr 'volume)
             (lambda (middle)
               (draw-label dc (format "~a %" (exact-round (* 100 volume))) right middle
                           #:align 'right #:color (theme-secondary t))
               (draw-slider view dc 'volume (- right 270) middle 210 volume
                            (lambda (v) (set-key! 'volume (/ (round (* 100 v)) 100)))))))

      (define (paint-all top)
        (let* ([y (heading (- top 4) (tr 'settings-general))]
               [y (options-row y 'language)]
               [y (options-row y 'theme)]
               [y (options-row y 'notation)]
               [y (options-row y 'dot-label)]
               [y (heading y (tr 'settings-chords))]
               [y (options-row y 'variant-mode)]
               [y (toggle-row y 'inversions? (tr 'inversions))]
               [y (options-row y 'diagram-style)]
               [y (heading y (tr 'settings-instrument))]
               [y (toggle-row y 'left-handed? (tr 'left-handed))]
               [y (capo-row y)]
               [y (row y (tr 'tuning)
                       (lambda (middle)
                         (define preset (tuning-preset tuning))
                         (draw-label dc (if preset (tr-option 'tuning preset) (tr 'tuning-custom))
                                     right middle #:align 'right #:color (theme-secondary t)))
                       20)]
               [y (preset-rows (+ y 4))]
               [y (string-count-row y)]
               [y (strings-table (+ y 8))]
               [y (heading y (tr 'settings-sound))]
               [y (toggle-row y 'sound? (tr 'sound))]
               [y (volume-row y)]
               [width (button-width dc (tr 'settings-reset))])
          (draw-button view dc 'reset MARGIN (+ y 22) width BUTTON_HEIGHT (tr 'settings-reset)
                       ; Where the last sequence was is not a preference.
                       ; A tuning made string by string is, and takes a while.
                       (lambda ()
                         (when (or (tuning-preset tuning)
                                   ((current-ask-yes-no) this (tr 'settings-reset)
                                                         (tr 'settings-reset-confirm)
                                                         (tr 'settings-reset)))
                           (restore! (hash-set (default-settings) 'last-sequence
                                               (hash-ref (settings) 'last-sequence))))))
          (set! content-height (+ (- y top) 22 BUTTON_HEIGHT MARGIN))))

      (define known content-height)
      (draw-scrolled view dc 0 0 w h content-height paint-all)
      (unless (= known content-height) (send view refresh)))))

; "E2" "A2"..., all of them with the same kind of accidental.
(define (tuning-names tuning)
  (define names (regexp-split #rx" " (tuning-label tuning)))
  (for/list ([name (in-list names)] [midi (in-list tuning)])
    (string-append name (number->string (sub1 (quotient midi 12))))))
