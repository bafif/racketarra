#lang racket/base

; The whole sequence on white paper, to look at it or to take it elsewhere.

(require racket/class
         racket/gui/base
         racket/list
         racket/string
         "CARDS.rkt"
         "COLORS.rkt"
         "DIALOGS.rkt"
         "I18N.rkt"
         "SEQUENCE.rkt"
         "SHEET.rkt"
         "TUNINGS.rkt"
         "WIDGETS.rkt")

(provide sheet-window%
         file-name-for)

(define PNG_FILTER "*.png")
(define PDF_FILTER "*.pdf")
(define STANDARD (cdr (assq 'standard TUNING_PRESETS)))

; A name for a file out of what the user called the sequence.
(define (file-name-for title)
  (define clean (string-normalize-spaces (regexp-replace* #px"(?:[/\\\\:*?\"<>|]|\\p{Cc})+" title " ")))
  (if (regexp-match? #px"^\\.*$" clean) (tr 'default-file-name) clean))

; get-sequence, get-settings: -> the current ones. change-title!: receives a
; string. get-directory: -> where the sequence is saved, or #f.
(define sheet-window%
  (class (keyboard-mixin frame%)
    (init-field get-sequence get-settings change-title! get-directory)
    (super-new [label (tr 'sheet-window)] [width 860] [height 780]
               [stops (lambda () (list title-field foot))]
               [key-holder (lambda () sheet)]
               [other-key (lambda (event typing?)
                            (and (eq? (send event get-key-code) 'escape)
                                 (send this show #f)
                                 #t))])

    (define saved-message "")

    (define head
      (new layout-panel% [parent this] [stretchable-height #f]
           [minimum (lambda () (list 500 56))]
           [arrange (lambda (w h)
                      (define label-w 90)
                      (list (list 0 0 label-w h)
                            (list label-w 0 (- w label-w 16) h)
                            (list (- w 16) 0 16 h)))]))
    (define title-label
      (new view% [parent head] [style '(no-focus)]
           [paint (lambda (view dc w h) (draw-label dc (tr 'sheet-title) 20 (/ h 2)))]))
    (define title-field
      (new field% [parent head] [placeholder (lambda () (tr 'sheet-title-placeholder))]
           [changed (lambda (text) (change-title! text))]))
    (define head-end (new view% [parent head] [style '(no-focus)] [paint void]))

    (define sheet
      (new view% [parent this] [min-width 640] [min-height 300]
           [background theme-border]
           [paint (lambda (view dc w h) (paint-sheet view dc w h))]))

    (define foot
      (new view% [parent this] [style '(no-focus)] [min-height 62] [stretchable-height #f]
           [paint (lambda (view dc w h) (paint-foot view dc w h))]))

    (define/public (get-views) (list sheet foot))
    (define/public (get-title-field) title-field)

    ; To be called after any change of the sequence or the settings.
    (define/public (refresh-all!)
      (set! saved-message "")
      (send this set-label (tr 'sheet-window))
      (send title-field set-text! (sequence-title (get-sequence)))
      (send title-field restyle)
      (for ([v (in-list (list title-label head-end sheet foot))]) (send v refresh)))

    ; -> values items labels title style left?
    (define (sheet-parts)
      (define settings (get-settings))
      (define cards
        (map (lambda (e) (entry->card e settings)) (sequence-entries (get-sequence))))
      (values (map card->sheet-item cards)
              (map card-labels cards)
              (sequence-title (get-sequence))
              (hash-ref settings 'diagram-style)
              (hash-ref settings 'left-handed?)))

    ; A shape means nothing without its tuning. When there is only one it goes
    ; under the title, unless it is the usual; otherwise, with each chord.
    ; -> values subtitle tuning-label
    (define (tuning-parts items)
      (define settings (get-settings))
      (define (name tuning) (tuning-name tuning settings))
      (define tunings (remove-duplicates (map sheet-item-tuning items)))
      (cond
        [(or (null? tunings) (equal? tunings (list STANDARD))) (values #f #f)]
        [(null? (cdr tunings))
         (define tuning (car tunings))
         (define notes
           (tuning-label tuning (if (eq? (hash-ref settings 'notation) 'latin) 'latin 'american)))
         (values (tr 'sheet-tuning
                     (if (tuning-preset tuning) (string-append (name tuning) " (" notes ")") notes))
                 #f)]
        [else (values #f name)]))

    (define (capo-text capo) (tr 'capo-label capo))

    (define (paint-sheet view dc w h)
      (define-values (items labels title style left?) (sheet-parts))
      (define-values (subtitle per-chord) (tuning-parts items))
      (define print (get-theme 'print))
      (define page-w (- w SCROLLBAR_WIDTH 24))
      (define page-h (max (- h 24) (sheet-height page-w (length items) style
                                                  #:title title #:subtitle subtitle)))
      (draw-scrolled
       view dc 0 0 w h (+ page-h 24)
       (lambda (top)
         (fill-box dc 12 (+ top 12) page-w page-h (theme-background print) #:radius 2)
         (define-values (ox oy) (send dc get-origin))
         (send dc set-origin (+ ox 12) (+ oy top 12))
         (draw-sheet dc page-w items #:title title #:style style #:left? left?
                     #:capo-label capo-text #:labels labels
                     #:subtitle subtitle #:tuning-label per-chord)
         (send dc set-origin ox oy)))
      (when (null? items)
        (draw-label dc (tr 'sequence-empty) (/ (- w SCROLLBAR_WIDTH) 2) (/ h 2)
                    #:size 15 #:color (theme-secondary print) #:align 'center)))

    (define (paint-foot view dc w h)
      (define any? (pair? (sequence-entries (get-sequence))))
      (define pdf-w (button-width dc (tr 'sheet-save-pdf)))
      (define png-w (button-width dc (tr 'sheet-save-png)))
      (define y (/ (- h BUTTON_HEIGHT) 2))
      (define pdf-x (- w 16 pdf-w))
      (define png-x (- pdf-x 8 png-w))
      (draw-button view dc 'png png-x y png-w BUTTON_HEIGHT (tr 'sheet-save-png)
                   (and any? (lambda () (export 'png))))
      (draw-button view dc 'pdf pdf-x y pdf-w BUTTON_HEIGHT (tr 'sheet-save-pdf)
                   (and any? (lambda () (export 'pdf))) #:kind 'primary)
      (draw-label dc (fit-text dc saved-message (- png-x 40)) 20 (/ h 2)
                  #:color (theme-secondary (ui-theme))))

    (define (export kind)
      (define-values (items labels title style left?) (sheet-parts))
      (define-values (subtitle per-chord) (tuning-parts items))
      (define png? (eq? kind 'png))
      (define path
        (ask-new-file (if png? (tr 'png-dialog) (tr 'pdf-dialog)) this (get-directory)
                      (file-name-for title)
                      (if png?
                          (list (tr 'files-png) PNG_FILTER)
                          (list (tr 'files-pdf) PDF_FILTER))))
      (when path
        (define-values (_base name _dir?) (split-path path))
        (with-handlers ([exn:fail?
                         (lambda (e)
                           ((current-show-error) this (tr 'error-save (path->string name))))])
          ((if png? save-sheet-png save-sheet-pdf)
           path items #:title title #:style style #:left? left?
           #:capo-label capo-text #:labels labels
           #:subtitle subtitle #:tuning-label per-chord)
          (set! saved-message (tr 'sheet-saved (path->string name)))
          (send foot refresh))))

    (refresh-all!)))
