#lang racket/base

; Small helpers shared by everything that draws on a dc<%>.

(require racket/class
         racket/draw)

(provide with-dc-state
         set-pen set-brush no-pen no-brush
         ui-font
         draw-centered-text
         fitting-size
         text-width
         draw-disc draw-ring draw-cross draw-bar draw-segment)

; Runs body with smoothing on, and leaves the dc as it was.
(define-syntax-rule (with-dc-state dc body ...)
  (call-with-dc-state dc (lambda () body ...)))

(define (call-with-dc-state dc thunk)
  (define pen (send dc get-pen))
  (define brush (send dc get-brush))
  (define font (send dc get-font))
  (define text (send dc get-text-foreground))
  (define mode (send dc get-text-mode))
  (define smoothing (send dc get-smoothing))
  (define alpha (send dc get-alpha))
  (dynamic-wind
   (lambda ()
     (send dc set-smoothing 'smoothed)
     (send dc set-text-mode 'transparent))
   thunk
   (lambda ()
     (send dc set-pen pen)
     (send dc set-brush brush)
     (send dc set-font font)
     (send dc set-text-foreground text)
     (send dc set-text-mode mode)
     (send dc set-smoothing smoothing)
     (send dc set-alpha alpha))))

(define (set-pen dc color width #:cap [cap 'round])
  (send dc set-pen (make-pen #:color color #:width width #:cap cap)))
(define (set-brush dc color)
  (send dc set-brush (make-brush #:color color)))
(define (no-pen dc) (send dc set-pen (make-pen #:style 'transparent)))
(define (no-brush dc) (send dc set-brush (make-brush #:style 'transparent)))

; Sizes are rounded down to quarters so that the font cache stays small while resizing.
(define fonts (make-hash))
(define (ui-font size [weight 'normal])
  (define rounded (max 1.0 (/ (floor (* 4.0 size)) 4.0)))
  (hash-ref! fonts (cons rounded weight)
             (lambda ()
               (make-font #:size rounded #:size-in-pixels? #t #:family 'swiss #:weight weight
                          #:smoothing 'smoothed #:hinting 'unaligned))))

(define (text-width dc str font)
  (define-values (w h descent space) (send dc get-text-extent str font #t))
  w)

; A size, up to the wanted one, at which the text is not wider than room. Widths are not
; quite proportional to sizes, so the result is measured again.
(define (fitting-size dc str size room [weight 'normal])
  (define w (text-width dc str (ui-font size weight)))
  (if (or (<= w room) (<= size 1)) size (fitting-size dc str (* size (/ room w) 0.99) room weight)))

; Centres on the height of the capitals, not on the line box: text looks centred inside dots.
(define CAP_HEIGHT 0.715)
(define (draw-centered-text dc str cx cy size color #:weight [weight 'normal] #:align [align 'center])
  (define font (ui-font size weight))
  (send dc set-font font)
  (send dc set-text-foreground color)
  (define-values (w h descent space) (send dc get-text-extent str font #t))
  (define x
    (case align
      [(left) cx]
      [(right) (- cx w)]
      [else (- cx (/ w 2))]))
  (send dc draw-text str x (- (+ cy (/ (* CAP_HEIGHT size) 2)) (- h descent)) #t))

(define (draw-disc dc cx cy r)
  (send dc draw-ellipse (- cx r) (- cy r) (* 2 r) (* 2 r)))

(define (draw-ring dc cx cy r color width)
  (no-brush dc)
  (set-pen dc color width)
  (draw-disc dc cx cy r))

(define (draw-cross dc cx cy r color width)
  (set-pen dc color width)
  (send dc draw-line (- cx r) (- cy r) (+ cx r) (+ cy r))
  (send dc draw-line (- cx r) (+ cy r) (+ cx r) (- cy r)))

; Bar with round ends from one point to another, straight in one of the axes.
(define (draw-bar dc x1 y1 x2 y2 r color)
  (no-pen dc)
  (set-brush dc color)
  (send dc draw-rounded-rectangle
        (- (min x1 x2) r) (- (min y1 y2) r)
        (+ (abs (- x2 x1)) (* 2 r)) (+ (abs (- y2 y1)) (* 2 r))
        r))

(define (draw-segment dc x1 y1 x2 y2 color width)
  (set-pen dc color width #:cap 'butt)
  (send dc draw-line x1 y1 x2 y2))
