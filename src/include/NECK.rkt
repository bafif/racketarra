#lang racket/base

; The big neck: how it is measured, how it is drawn and which string and fret a click falls on.

(require racket/class
         racket/list
         racket/math
         "BASE.rkt"
         "COLORS.rkt"
         "PAINT.rkt")

(provide (struct-out marker)
         draw-neck
         neck-hit
         neck-point
         neck-natural-height
         INLAY_FRETS)

; fret is relative to the capo; style is 'map 'voicing 'pinned or 'foreign.
(struct marker (string fret label role style) #:transparent)

; MEASURES
;;;;;;;;;;

; Everything is measured in fret spacings, so the neck keeps its proportions at any size.
(define LABEL_COLUMN 0.95)
(define MUTE_COLUMN 0.85)
(define OPEN_COLUMN 1.05)
(define NUT_AT (+ LABEL_COLUMN MUTE_COLUMN OPEN_COLUMN))
(define END_MARGIN 0.3)
(define TOTAL_LENGTH (+ NUT_AT NECK_FRETS END_MARGIN))
; The dots carry text, so strings are allowed to be further apart than on a real neck.
(define MAX_STRING_GAP 0.72)
(define MIN_NUMBERS_ROW 15)
(define EDGE 5)

(define INLAY_FRETS '(3 5 7 9 12 15 17 19 21 24))
(define DOUBLE_INLAYS '(12 24))

; fret-w: length of a fret; gap: distance between strings; top: upper edge of the wood.
(struct geometry (width fret-w gap top strings capo left?))

(define (numbers-row fret-w) (max MIN_NUMBERS_ROW (* 0.6 fret-w)))

(define (make-geometry w h strings capo left?)
  (define fret-w (/ w TOTAL_LENGTH))
  (define row (numbers-row fret-w))
  (define gap (max 1.0 (min (* MAX_STRING_GAP fret-w) (/ (- h row (* 2 EDGE)) strings))))
  (define used (+ (* gap strings) row))
  (geometry w fret-w gap (/ (- h used) 2.0) strings capo left?))

; Height at which the neck fills a given width without crowding the strings.
(define (neck-natural-height w strings)
  (define fret-w (/ w TOTAL_LENGTH))
  (exact-ceiling (+ (* strings MAX_STRING_GAP fret-w) (numbers-row fret-w) (* 2 EDGE))))

; Lengths along the neck go from the labels to the last fret. This is the only place
; that knows about left-handed necks.
(define (along g length)
  (define x (* length (geometry-fret-w g)))
  (if (geometry-left? g) (- (geometry-width g) x) x))

; (string, fret) -> centre of that place. fret may be 'x, the mute column.
(define (place g string fret)
  (define capo (geometry-capo g))
  (values
   (along g
          (cond
            [(eq? fret 'x) (+ LABEL_COLUMN (/ MUTE_COLUMN 2))]
            [(and (zero? fret) (zero? capo)) (- NUT_AT (/ OPEN_COLUMN 2))]
            [else (+ NUT_AT fret capo -0.5)]))
   (+ (geometry-top g)
      (* (geometry-gap g) (- (geometry-strings g) string 0.5)))))

(define (neck-point w h string fret #:strings strings #:capo [capo 0] #:left? [left? #f])
  (place (make-geometry w h strings capo left?) string fret))

; HIT TEST
;;;;;;;;;;

; -> (cons string fret), (cons string 'x) or #f
(define (neck-hit w h x y #:strings strings #:capo [capo 0] #:left? [left? #f])
  (define g (make-geometry w h strings capo left?))
  (define length (/ (if left? (- w x) x) (geometry-fret-w g)))
  (define row (exact-floor (/ (- y (geometry-top g)) (geometry-gap g))))
  (define string (- strings 1 row))
  (define fret
    (cond
      [(< length LABEL_COLUMN) #f]
      [(< length (+ LABEL_COLUMN MUTE_COLUMN)) 'x]
      [(< length NUT_AT) 0]
      [(>= length (+ NUT_AT NECK_FRETS)) #f]
      [else (max 0 (- (add1 (exact-floor (- length NUT_AT))) capo))]))
  (and fret (<= 0 string (sub1 strings)) (cons string fret)))

; DRAWING
;;;;;;;;;

; markers: later ones cover earlier ones, except that the faint map always goes below.
; barre: #f or (list fret from-string to-string). hover: #f or what neck-hit returned.
(define (draw-neck dc w h
                   #:theme t
                   #:tuning tuning
                   #:capo [capo 0]
                   #:left? [left? #f]
                   #:markers [markers '()]
                   #:mutes [mutes '()]
                   #:pinned-mutes [pinned-mutes '()]
                   #:string-labels [string-labels '()]
                   #:barre [barre #f]
                   #:hover [hover #f])
  (define strings (length tuning))
  (define g (make-geometry w h strings capo left?))
  (define muted (append mutes pinned-mutes))
  (with-dc-state dc
    (draw-wood dc g t)
    (draw-inlays dc g t)
    (draw-wires dc g t)
    (draw-strings dc g t tuning muted)
    (draw-numbers dc g t)
    (when (positive? capo) (draw-capo dc g t))
    (draw-string-labels dc g t string-labels)
    (draw-mutes dc g t mutes pinned-mutes)
    (when barre (draw-barre dc g t barre))
    (define-values (faint strong) (partition (lambda (m) (eq? (marker-style m) 'map)) markers))
    (for ([m (in-list (append faint strong))]) (draw-marker dc g t m))
    (when hover (draw-hover dc g t hover))))

(define (dot-radius g) (* 0.46 (min (geometry-gap g) (geometry-fret-w g))))

; Rectangle between two lengths of the neck, whichever way it is mirrored.
(define (draw-stretch dc g from to y height)
  (define x1 (along g from))
  (define x2 (along g to))
  (send dc draw-rectangle (min x1 x2) y (abs (- x2 x1)) height))

(define (wood-height g) (* (geometry-gap g) (geometry-strings g)))

(define (draw-wood dc g t)
  (define top (geometry-top g))
  (define height (wood-height g))
  (define end (+ NUT_AT NECK_FRETS 0.12))
  (no-pen dc)
  (set-brush dc (theme-neck-edge t))
  (draw-stretch dc g NUT_AT end (- top 1.5) (+ height 3))
  (set-brush dc (theme-neck t))
  (draw-stretch dc g NUT_AT end top height))

(define (draw-inlays dc g t)
  (define middle (+ (geometry-top g) (/ (wood-height g) 2)))
  (define r (min (* 0.17 (geometry-gap g)) (* 0.13 (geometry-fret-w g))))
  (no-pen dc)
  (set-brush dc (theme-inlay t))
  (for ([fret (in-list INLAY_FRETS)])
    (define x (along g (+ NUT_AT fret -0.5)))
    (cond
      [(memv fret DOUBLE_INLAYS)
       (define offset (* (geometry-gap g) (max 1 (quotient (geometry-strings g) 3))))
       (draw-disc dc x (- middle offset) r)
       (draw-disc dc x (+ middle offset) r)]
      [else (draw-disc dc x middle r)])))

(define (draw-wires dc g t)
  (define top (geometry-top g))
  (define bottom (+ top (wood-height g)))
  (define wire (max 1.5 (* 0.065 (geometry-fret-w g))))
  (define shade (mix-colors (theme-fret-wire t) (theme-neck t) 0.6))
  (for ([fret (in-range 1 (add1 NECK_FRETS))])
    (define x (along g (+ NUT_AT fret)))
    (draw-segment dc (+ x (/ wire 2)) top (+ x (/ wire 2)) bottom shade wire)
    (draw-segment dc x (- top 1.5) x (+ bottom 1.5) (theme-fret-wire t) wire))
  (no-pen dc)
  (set-brush dc (theme-nut t))
  (draw-stretch dc g (- NUT_AT 0.09) (+ NUT_AT 0.07) (- top 2.5) (+ (wood-height g) 5))
  (when (eq? (theme-name t) 'light)
    ; Bone is nearly the colour of a light window: it needs an outline to be seen.
    (set-pen dc (theme-secondary t) 0.75)
    (no-brush dc)
    (draw-stretch dc g (- NUT_AT 0.09) (+ NUT_AT 0.07) (- top 2.5) (+ (wood-height g) 5))))

; Lower notes get thicker strings, whatever order the tuning has them in.
(define (string-thickness g midi)
  (define scale (/ (geometry-gap g) 24.0))
  (* scale (max 1.1 (min 4.2 (- 4.0 (* 0.075 (- midi 28)))))))

(define (draw-strings dc g t tuning muted)
  (for ([midi (in-list tuning)] [i (in-naturals)])
    (define-values (_x y) (place g i 0))
    (define thick (string-thickness g midi))
    (define color
      (if (memv i muted)
          (mix-colors (theme-string-color t) (theme-neck t) 0.62)
          (theme-string-color t)))
    (define from (along g NUT_AT))
    (define to (along g (+ NUT_AT NECK_FRETS 0.12)))
    (draw-segment dc from (+ y (* 0.55 thick)) to (+ y (* 0.55 thick)) (theme-string-shade t) thick)
    (draw-segment dc from y to y color thick)))

; With a capo, frets are counted from it, as whoever plays the shape does.
(define (draw-numbers dc g t)
  (define capo (geometry-capo g))
  (define row (numbers-row (geometry-fret-w g)))
  (define y (+ (geometry-top g) (wood-height g) (* 0.62 row)))
  (define size (min 15 (* 0.66 row)))
  (for ([fret (in-range (add1 capo) (add1 NECK_FRETS))])
    (define inlay? (memv fret INLAY_FRETS))
    (draw-centered-text dc (number->string (- fret capo))
                        (along g (+ NUT_AT fret -0.5)) y size
                        (if inlay? (theme-foreground t) (theme-secondary t))
                        #:weight (if inlay? 'bold 'normal))))

(define (draw-capo dc g t)
  (define capo (geometry-capo g))
  (define top (geometry-top g))
  (define height (wood-height g))
  (define middle (+ NUT_AT capo -0.5))
  (define half 0.36)
  ; What is behind the capo cannot be played.
  (no-pen dc)
  (define alpha (send dc get-alpha))
  (send dc set-alpha 0.6)
  (set-brush dc (theme-background t))
  (draw-stretch dc g (- NUT_AT 0.12) middle (- top 3) (+ height 6))
  (send dc set-alpha alpha)
  (define x1 (along g (- middle half)))
  (define x2 (along g (+ middle half)))
  (define row (numbers-row (geometry-fret-w g)))
  (set-brush dc (theme-capo t))
  (send dc draw-rounded-rectangle (min x1 x2) (- top 4) (abs (- x2 x1)) (+ height 4 (* 1.1 row)) 6)
  (draw-centered-text dc (number->string capo)
                      (along g middle) (+ top height (* 0.6 row)) (min 15 (* 0.7 row))
                      (theme-capo-text t) #:weight 'bold))

(define (draw-string-labels dc g t labels)
  (define size (min 15 (* 0.6 (geometry-gap g)) (* 0.42 (geometry-fret-w g))))
  (for ([label (in-list labels)] [i (in-range (geometry-strings g))])
    (define-values (_x y) (place g i 'x))
    (draw-centered-text dc label (along g (* 0.52 LABEL_COLUMN)) y
                        (fitting-size dc label size (* 0.82 LABEL_COLUMN (geometry-fret-w g)))
                        (theme-secondary t))))

; Every string keeps a barely visible X, so that it is clear where to click to mute it.
(define (draw-mutes dc g t mutes pinned)
  (define r (* 0.44 (dot-radius g)))
  (define hint (mix-colors (theme-secondary t) (theme-background t) 0.68))
  (for ([i (in-range (geometry-strings g))])
    (define-values (x y) (place g i 'x))
    (cond
      [(memv i pinned)
       (draw-ring dc x y (* 0.86 (dot-radius g)) (theme-foreground t) (max 1.8 (* 0.2 r)))
       (draw-cross dc x y (* 0.78 r) (theme-foreground t) (max 1.8 (* 0.42 r)))]
      [(memv i mutes) (draw-cross dc x y r (theme-foreground t) (max 1.8 (* 0.42 r)))]
      [else (draw-cross dc x y (* 0.6 r) hint (max 1.0 (* 0.24 r)))])))

(define (draw-barre dc g t barre)
  (define-values (x1 y1) (place g (cadr barre) (car barre)))
  (define-values (x2 y2) (place g (caddr barre) (car barre)))
  (draw-bar dc x1 y1 x2 y2 (* 0.62 (dot-radius g)) (theme-barre t)))

(define (draw-marker dc g t m)
  (define-values (x y) (place g (marker-string m) (marker-fret m)))
  (define r (dot-radius g))
  (define role (if (eq? (marker-style m) 'foreign) 'foreign (marker-role m)))
  (define (dot radius fill edge edge-width text weight)
    (set-pen dc edge edge-width)
    (set-brush dc fill)
    (draw-disc dc x y radius)
    (define label (marker-label m))
    (when label
      (draw-centered-text dc label x y
                          (fitting-size dc label (* 1.18 r) (* 1.55 r) weight)
                          text #:weight weight)))
  (case (marker-style m)
    [(map)
     (define fill (role-map-color t role))
     (dot (* 0.88 r) fill (mix-colors fill (role-color t role) 0.35) 1 (role-glow t role) 'normal)]
    [(pinned)
     (define ring (max 2.2 (* 0.24 r)))
     (no-pen dc)
     (set-brush dc (theme-string-shade t))
     (draw-disc dc x y (+ r 1.4))
     (dot (- r (/ ring 2)) (role-color t role) (theme-pin-ring t) ring (role-text-color t role) 'bold)]
    [else
     (dot r (role-color t role) (theme-string-shade t) 1 (role-text-color t role) 'bold)]))

(define (draw-hover dc g t place-hit)
  (define-values (x y) (place g (car place-hit) (cdr place-hit)))
  (define on-wood? (and (number? (cdr place-hit)) (positive? (+ (cdr place-hit) (geometry-capo g)))))
  (draw-ring dc x y (dot-radius g) (if on-wood? (theme-pin-ring t) (theme-foreground t)) 1.5))
