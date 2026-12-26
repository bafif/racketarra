#lang racket/base

; Grids of small chord diagrams: the sequence box and the grid of variants.

(require racket/class
         racket/list
         racket/string
         "COLORS.rkt"
         "DIAGRAM.rkt"
         "I18N.rkt"
         "MODEL.rkt"
         "NAMING.rkt"
         "SEQUENCE.rkt"
         "SHEET.rkt"
         "THEORY.rkt"
         "TUNINGS.rkt"
         "WIDGETS.rkt")

(provide (struct-out card)
         entry->card
         card->sheet-item
         draw-cards
         reveal-card!
         note-list
         tuning-name
         nameless-text)

(struct card (name shape tuning capo roles labels))

(define (make-card name shape tuning capo ch settings)
  (card name shape tuning capo
        (shape-roles shape tuning ch) (shape-labels shape tuning ch settings)))

(define (note-list pcs ch notation separator)
  (string-join (for/list ([pc (in-list pcs)]) (note-name pc notation #:chord ch)) separator))

; "DADGAD", or the notes of a tuning that has no name of its own.
(define (tuning-name tuning settings)
  (define preset (tuning-preset tuning))
  (if preset
      (tr-option 'tuning preset)
      (tuning-label tuning (if (eq? (hash-ref settings 'notation) 'latin) 'latin 'american))))

; What a position without a name is called: with one or two strings, its
; notes, "A, E · La, Mi".
(define (nameless-text shape tuning settings)
  (define midis (shape-midis shape tuning))
  (define pcs (remove-duplicates (map (lambda (m) (modulo m 12)) midis)))
  (define notation (hash-ref settings 'notation))
  (define (notes notation) (note-list pcs #f notation ", "))
  (cond
    [(>= (length midis) 3) (tr 'shape-nameless)]
    [(eq? notation 'both) (string-append (notes 'american) " · " (notes 'latin))]
    [else (notes notation)]))

(define (entry->card e settings)
  (define ch (entry-chord e))
  (make-card (if ch
                 (chord-name ch (hash-ref settings 'notation))
                 (nameless-text (entry-shape e) (entry-tuning e) settings))
             (entry-shape e) (entry-tuning e) (entry-capo e) ch settings))

(define (card->sheet-item c)
  (sheet-item (card-name c) (card-shape c) (card-tuning c) (card-capo c) (card-roles c)))

; MEASURES
;;;;;;;;;;

(define GAP 6)
(define EDGE 8)
(define FOOT 24) ; number of the chord, or its buttons
(define CARD_HEIGHT 140) ; two rows fit in the window as it opens
(define DIAGRAM_HEIGHT (- CARD_HEIGHT FOOT 5))

; With many strings a card grows sideways instead of shrinking its diagram.
(define (card-width style strings)
  (define-values (w h) (diagram-size style strings))
  (max (if (eq? style 'horizontal) 132 104)
       (+ 8 (inexact->exact (ceiling (* w (/ DIAGRAM_HEIGHT h)))))))

(define (columns-in w style strings)
  (max 1 (quotient (- w (* 2 EDGE) SCROLLBAR_WIDTH (- GAP)) (+ (card-width style strings) GAP))))

(define (row-top row) (+ EDGE (* row (+ CARD_HEIGHT GAP))))

; Scrolls until the card is in sight.
(define (reveal-card! view index w h style strings)
  (define top (row-top (quotient index (columns-in w style strings))))
  (define scroll (send view get-scroll))
  (cond
    [(< (- top EDGE) scroll) (send view scroll-to! (- top EDGE))]
    [(> (+ top CARD_HEIGHT EDGE) (+ scroll h)) 
     ; The row may be new, and the view not painted since.
     (define y (- (+ top CARD_HEIGHT EDGE) h))
     (send view make-room! y)
     (send view scroll-to! y)]))

; DRAWING
;;;;;;;;;

; card-at: index -> card, called only for those in sight: a chord may have
; hundreds of variants. pick: receives the index that was clicked.
; strings: the most that a card has. tools: #f, or for an index the buttons that show up under the mouse, as
; (list id icon tip action danger?). note: from a card, what goes under it
; after the capo, or #f. spread?: whether the columns fill the width.
(define (draw-cards view dc x y w h count card-at pick
                    #:style style #:strings strings #:left? left? #:selected [selected #f] #:tools [tools #f]
                    #:note [note (lambda (c) #f)]
                    #:spread? [spread? #f])
  (define t (ui-theme))
  (define columns (columns-in w style strings))
  (define rows (ceiling (/ count columns)))
  (define cell-w (card-width style strings))
  (define pitch
    (if spread? (/ (- w (* 2 EDGE) SCROLLBAR_WIDTH) columns) (+ cell-w GAP)))
  (define start (+ x EDGE (if spread? (/ (- pitch cell-w) 2) 0)))
  (draw-scrolled
   view dc x y w h (+ (* 2 EDGE) (* rows (+ CARD_HEIGHT GAP)) (- GAP))
   (lambda (top)
     (for* ([row (in-range rows)]
            [cy (in-value (+ top (row-top row)))]
            #:when (< (- y CARD_HEIGHT) cy (+ y h))
            [column (in-range columns)]
            [i (in-value (+ (* row columns) column))]
            #:when (< i count))
       (define cx (+ start (* column pitch)))
       (define id (list 'card i))
       (define here? (send view mouse-in? cx cy cell-w CARD_HEIGHT))
       (define current? (eqv? i selected))
       (when (or here? current?)
         (fill-box dc (+ cx 0.5) (+ cy 0.5) (- cell-w 1) (- CARD_HEIGHT 1)
                   (if here? (theme-field t) (mix-colors (theme-field t) (theme-accent t) 0.06))
                   #:border (if current? (theme-accent t) (theme-border t))
                   #:width (if current? 2 1)))
       (when (send view focused? id)
         (fill-box dc (+ cx 1) (+ cy 1) (- cell-w 2) (- CARD_HEIGHT 2) #f
                   #:border (theme-accent t) #:width 2))
       (define c (card-at i))
       (draw-diagram dc (+ cx 4) (+ cy 5) (- cell-w 8) DIAGRAM_HEIGHT
                     #:theme t #:style style #:left? left?
                     #:name (card-name c) #:shape (card-shape c) #:tuning (card-tuning c)
                     #:roles (card-roles c) #:labels (card-labels c) #:valign 'top)
       (send view add-region! id cx cy cell-w CARD_HEIGHT (lambda () (pick i)))
       (define foot-y (+ cy (- CARD_HEIGHT FOOT)))
       (define buttons (if tools (tools i) '()))
       (cond
         [(and (pair? buttons)
               (or here? (ormap (lambda (b) (send view focused? (list (first b) i))) buttons)))
          (define size 22)
          (define left (+ cx (/ (- cell-w (* size (length buttons))) 2)))
          (for ([b (in-list buttons)] [k (in-naturals)])
            (draw-button view dc (list (first b) i) (+ left (* k size)) foot-y size size
                         #f (fourth b) #:kind 'ghost #:icon (second b) #:tip (third b)
                         #:danger? (fifth b)))]
         [else
          (define foot
            (string-join
             (append (list (number->string (add1 i)))
                     (if (positive? (card-capo c)) (list (tr 'capo-label (card-capo c))) '())
                     (let ([text (note c)]) (if text (list text) '())))
             " · "))
          (draw-label dc (fit-text dc foot cell-w 11) (+ cx (/ cell-w 2)) (+ foot-y 9)
                      #:size 11 #:color (theme-secondary t) #:align 'center)])))))
