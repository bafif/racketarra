#lang racket/base

; The small picture of one saved chord, as a songbook box or as a short horizontal neck.

(require racket/class
         racket/list
         "COLORS.rkt"
         "PAINT.rkt"
         "VOICINGS.rkt")

(provide draw-diagram
         diagram-size
         shape-barre
         diagram-window)

; FRETS ON SHOW
;;;;;;;;;;;;;;;

(define MIN_ROWS 5)

(define (pressed-frets shape)
  (filter (lambda (f) (and (number? f) (positive? f))) shape))

; -> first fret on show and how many. Starts at the nut whenever the shape fits there.
(define (diagram-window shape)
  (define pressed (pressed-frets shape))
  (cond
    [(or (null? pressed) (<= (apply max pressed) MIN_ROWS)) (values 1 MIN_ROWS)]
    [else
     (define low (apply min pressed))
     (define high (apply max pressed))
     (values low (max MIN_ROWS (add1 (- high low))))]))

; The finger lying across several strings, or #f: (list fret from-string to-string).
(define (shape-barre shape)
  (define-values (fingers barre) (shape-fingering shape))
  barre)

; MEASURES
;;;;;;;;;;

; At natural size, in pixels.
(define NAME_ROW 21)
(define NAME_SIZE 14)
(define MIN_NAME_SIZE 9)

(define CLASSIC_GAP 13)
(define CLASSIC_FRET 14.5)
(define CLASSIC_SIDE 14)
(define CLASSIC_MARKS 13)
(define NUMBER_ROOM 18.5)  ; what the fret number takes at the side of the grid
(define NUMBER_GAP 7.5)

(define FLAT_GAP 12.5)
(define FLAT_FRET 19)
(define FLAT_MARKS 15)
(define FLAT_NUMBERS 12)
(define FLAT_SIDE 5)

(define (diagram-size style strings)
  (case style
    [(horizontal)
     (values (+ FLAT_SIDE FLAT_MARKS (* FLAT_FRET MIN_ROWS) FLAT_SIDE)
             (+ NAME_ROW (* FLAT_GAP strings) FLAT_NUMBERS))]
    [else
     (values (max 90 (+ (* 2 CLASSIC_SIDE) (* CLASSIC_GAP (sub1 strings))))
             (+ NAME_ROW CLASSIC_MARKS (* CLASSIC_FRET MIN_ROWS) 4))]))

; DRAWING
;;;;;;;;;

; Fits the diagram in the given box, keeping its proportions. valign is 'center or 'top;
; 'top lines up the names of diagrams with different numbers of strings.
(define (draw-diagram dc x y w h
                      #:theme t
                      #:style [style 'classic]
                      #:name [name #f]
                      #:shape shape
                      #:tuning tuning
                      #:left? [left? #f]
                      #:roles [roles #f]
                      #:labels [labels #f]
                      #:barre [barre (shape-barre shape)]
                      #:valign [valign 'center])
  (define strings (length tuning))
  (define-values (natural-w natural-h) (diagram-size style strings))
  (define s (min (/ w natural-w) (/ h natural-h)))
  (define left (+ x (/ (- w (* s natural-w)) 2.0)))
  (define top (if (eq? valign 'top) y (+ y (/ (- h (* s natural-h)) 2.0))))
  (define wood-middle (+ FLAT_SIDE FLAT_MARKS (* 0.5 FLAT_FRET MIN_ROWS)))
  (define middle
    (+ left (* s (cond
                   [(not (eq? style 'horizontal)) (/ natural-w 2.0)]
                   [left? (- natural-w wood-middle)]
                   [else wood-middle]))))
  (define role-list (or roles (map (lambda (_) #f) shape)))
  (define label-list (or labels (map (lambda (_) #f) shape)))
  (with-dc-state dc
    (when name
      (draw-name dc name middle x w (+ top (* s (/ (- NAME_ROW 3) 2.0))) s t))
    ((if (eq? style 'horizontal) draw-flat draw-classic)
     dc left (+ top (* s NAME_ROW)) s t shape left? role-list label-list barre)))

; One line if it can be read; if not, both notations one above the other.
; It is centred on the drawing, but may use the whole box, which is often wider.
(define (draw-name dc name middle x w cy s t)
  ; Some fonts paint a little beyond the width they declare.
  (define margin (* 1.5 (max 1 s)))
  (define room (- w (* 2 margin)))
  (define size (fitting-size dc name (* s NAME_SIZE) room 'bold))
  (define halves (regexp-split #rx" · " name))
  (cond
    [(and (< size (* s MIN_NAME_SIZE)) (= (length halves) 2))
     (define small
       (apply min (map (lambda (half) (fitting-size dc half (* s MIN_NAME_SIZE) room 'bold)) halves)))
     (define cx (+ x (/ w 2.0)))
     (draw-centered-text dc (first halves) cx (- cy (* 0.48 small)) small (theme-foreground t)
                         #:weight 'bold)
     (draw-centered-text dc (second halves) cx (+ cy (* 0.7 small)) small (theme-secondary t)
                         #:weight 'bold)]
    [else
     (define half (/ (text-width dc name (ui-font size 'bold)) 2.0))
     (define cx (max (+ x margin half) (min (- (+ x w) margin half) middle)))
     (draw-centered-text dc name cx cy size (theme-foreground t) #:weight 'bold)]))

; Below this size a label is only a smudge, so the dot goes empty.
(define MIN_LABEL_SIZE 6)

(define (draw-dot dc x y r role label t)
  (set-brush dc (role-color t role))
  (set-pen dc (mix-colors (role-color t role) (theme-string-shade t) 0.55) (* 0.1 r))
  (draw-disc dc x y r)
  (define size (* 1.24 r))
  (when (and label (>= size MIN_LABEL_SIZE))
    (draw-centered-text dc label x y (fitting-size dc label size (* 1.6 r) 'bold)
                        (role-text-color t role) #:weight 'bold)))

; X over a muted string, ring over an open one in the colour of its role.
(define (draw-mark dc x y s fret role t)
  (cond
    [(eq? fret 'x) (draw-cross dc x y (* 2.9 s) (theme-secondary t) (* 1.4 s))]
    [(eqv? fret 0)
     (draw-ring dc x y (* 3.6 s)
                (if (and role (not (eq? role 'foreign))) (role-ink t role) (theme-secondary t))
                (* 1.7 s))]))

(define (draw-classic dc left top s t shape left? roles labels barre)
  (define strings (length shape))
  (define-values (first-fret rows) (diagram-window shape))
  (define-values (natural-w _h) (diagram-size 'classic strings))
  (define gap (* s CLASSIC_GAP))
  (define grid-w (* gap (sub1 strings)))
  (define grid-h (* s CLASSIC_FRET MIN_ROWS))
  (define fret-h (/ grid-h rows))
  (define margin (/ (- (* s natural-w) grid-w) 2))
  ; The grid moves aside when the fret number does not fit in the margin.
  (define aside (if (= first-fret 1) 0 (max 0 (- (* s NUMBER_ROOM) margin))))
  (define x0 (+ left margin (if left? (- aside) aside)))
  (define y0 (+ top (* s CLASSIC_MARKS)))
  (define (string-x i) (+ x0 (* gap (if left? (- strings 1 i) i))))
  (define (fret-y f) (+ y0 (* fret-h (+ (- f first-fret) 0.5))))
  (define line (theme-diagram-line t))
  (define r (min (* 0.47 gap) (* 0.45 fret-h)))
  (for ([i (in-range strings)])
    (draw-segment dc (string-x i) y0 (string-x i) (+ y0 grid-h) line s))
  (for ([row (in-range (add1 rows))])
    (define y (+ y0 (* row fret-h)))
    (draw-segment dc (- x0 (* 0.5 s)) y (+ x0 grid-w (* 0.5 s)) y line s))
  (cond
    [(= first-fret 1)
     (draw-segment dc (- x0 (* 0.5 s)) (- y0 s) (+ x0 grid-w (* 0.5 s)) (- y0 s)
                   (theme-foreground t) (* 3 s))]
    [else
     (define edge (* s NUMBER_GAP))
     (define label (number->string first-fret))
     (define size (fitting-size dc label (* 10 s) (* s (- NUMBER_ROOM NUMBER_GAP)) 'bold))
     (draw-centered-text dc label
                         (if left? (+ x0 grid-w edge) (- x0 edge)) (fret-y first-fret)
                         size (theme-foreground t)
                         #:weight 'bold #:align (if left? 'left 'right))])
  (when barre
    (define y (fret-y (first barre)))
    (draw-bar dc (string-x (second barre)) y (string-x (third barre)) y (* 0.72 r) (theme-barre t)))
  (for ([fret (in-list shape)] [i (in-naturals)] [role (in-list roles)] [label (in-list labels)])
    (if (and (number? fret) (positive? fret))
        (draw-dot dc (string-x i) (fret-y fret) r role label t)
        (draw-mark dc (string-x i) (- y0 (* 7.2 s)) s fret role t))))

(define (draw-flat dc left top s t shape left? roles labels barre)
  (define strings (length shape))
  (define-values (first-fret rows) (diagram-window shape))
  (define-values (natural-w _h) (diagram-size 'horizontal strings))
  (define gap (* s FLAT_GAP))
  (define wood-w (* s FLAT_FRET MIN_ROWS))
  (define wood-h (* gap strings))
  (define fret-w (/ wood-w rows))
  (define nut (* s (+ FLAT_SIDE FLAT_MARKS)))
  (define (along length) (+ left (if left? (- (* s natural-w) length) length)))
  (define (string-y i) (+ top (* gap (- strings i 0.5))))
  (define (fret-x f) (along (+ nut (* fret-w (+ (- f first-fret) 0.5)))))
  (define r (min (* 0.46 gap) (* 0.45 fret-w)))
  (define from (along nut))
  (define to (along (+ nut wood-w)))
  (no-pen dc)
  (set-brush dc (theme-neck t))
  (send dc draw-rectangle (min from to) top wood-w wood-h)
  (for ([row (in-range (add1 rows))])
    (define x (along (+ nut (* row fret-w))))
    (draw-segment dc x top x (+ top wood-h) (theme-fret-wire t) (* 1.3 s)))
  (when (= first-fret 1)
    (draw-segment dc from (- top (* 0.7 s)) from (+ top wood-h (* 0.7 s)) (theme-secondary t) (* 4 s))
    (draw-segment dc from top from (+ top wood-h) (theme-nut t) (* 2.8 s)))
  (for ([i (in-range strings)] [fret (in-list shape)])
    (define y (string-y i))
    (define color
      (if (eq? fret 'x)
          (mix-colors (theme-string-color t) (theme-neck t) 0.6)
          (theme-string-color t)))
    (draw-segment dc from y to y color (* s (- 1.5 (* 0.7 (/ i strings))))))
  (for ([f (in-range first-fret (+ first-fret rows))])
    (define first? (= f first-fret))
    (draw-centered-text dc (number->string f) (fret-x f) (+ top wood-h (* 6.5 s)) (* 8 s)
                        (if first? (theme-foreground t) (theme-secondary t))
                        #:weight (if first? 'bold 'normal)))
  (when barre
    (define x (fret-x (first barre)))
    (draw-bar dc x (string-y (second barre)) x (string-y (third barre)) (* 0.72 r) (theme-barre t)))
  (for ([fret (in-list shape)] [i (in-naturals)] [role (in-list roles)] [label (in-list labels)])
    (if (and (number? fret) (positive? fret))
        (draw-dot dc (fret-x fret) (string-y i) r role label t)
        (draw-mark dc (along (* s (+ 2 (/ FLAT_MARKS 2)))) (string-y i) s fret role t))))
