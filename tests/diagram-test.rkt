#lang racket/base

(require rackunit
         racket/class
         racket/draw
         "../src/include/COLORS.rkt"
         "../src/include/DIAGRAM.rkt")

(define GUITAR '(40 45 50 55 59 64))

(define-syntax-rule (check-window shape first-fret rows)
  (let-values ([(f r) (diagram-window shape)])
    (check-equal? (list f r) (list first-fret rows))))

(test-case "the diagram starts at the nut when the shape fits there"
  (check-window '(x 0 2 2 1 0) 1 5)
  (check-window '(2 4 4 3 2 2) 1 5)
  (check-window '(x 3 5 5 5 3) 1 5)
  (check-window '(0 0 0 0 0 0) 1 5))

(test-case "higher shapes start at their lowest fret"
  (check-window '(5 7 7 5 5 5) 5 5)
  (check-window '(x x 12 14 15 14) 12 5)
  (check-window '(0 x x 9 10 9) 9 5))

(test-case "hand-made shapes that are too wide still show whole"
  (check-window '(1 x x x x 9) 1 9)
  (check-window '(3 x x x x 12) 3 10))

(test-case "barres of well known shapes"
  (check-equal? (shape-barre '(1 3 3 2 1 1)) '(1 0 5))
  (check-equal? (shape-barre '(x 2 4 4 3 2)) '(2 1 5))
  (check-equal? (shape-barre '(5 7 5 5 5 5)) '(5 0 5))
  (check-equal? (shape-barre '(x x 3 2 1 1)) '(1 4 5)))

(test-case "shapes played with separate fingers have no barre"
  (for ([shape '((x 0 2 2 1 0) (3 2 0 0 0 3) (x x 0 2 3 2) (x 3 2 0 1 0) (0 2 2 1 0 0) (x 0 2 2 2 0)
                 (3 2 0 0 3 3) (x x x x x x) (0 0 0 0 0 0))])
    (check-false (shape-barre shape) (format "~a" shape))))

(test-case "natural sizes: compact, and wider with more strings"
  (define-values (w h) (diagram-size 'classic 6))
  (check-true (<= 85 w 100))
  (check-true (<= 105 h 120))
  (define-values (w10 h10) (diagram-size 'classic 10))
  (check > w10 w)
  (define-values (flat-w flat-h) (diagram-size 'horizontal 6))
  (define-values (flat-w10 flat-h10) (diagram-size 'horizontal 10))
  (check > flat-h10 flat-h))

; Draws on a canvas with room to spare; -> pixels of the drawing as bytes, and the size.
(define SIDE 260)
(define PAD 40)
(define (render shape tuning #:style style #:left? [left? #f] #:name [name #f] #:w [w 180] #:h [h 180]
                #:roles [roles #f])
  (define image (make-bitmap SIDE SIDE #f))
  (define dc (new bitmap-dc% [bitmap image]))
  (send dc clear)
  (draw-diagram dc PAD PAD w h #:theme (get-theme 'print) #:style style #:name name #:shape shape
                #:tuning tuning #:left? left? #:roles roles)
  (define pixels (make-bytes (* 4 SIDE SIDE)))
  (send dc get-argb-pixels 0 0 SIDE SIDE pixels)
  pixels)

(define (painted? pixels x y)
  (define i (* 4 (+ x (* y SIDE))))
  (< (+ (bytes-ref pixels (+ i 1)) (bytes-ref pixels (+ i 2)) (bytes-ref pixels (+ i 3))) 740))

(define (outside-box pixels w h)
  (for*/sum ([y SIDE] [x SIDE]
             #:unless (and (<= PAD x (+ PAD w)) (<= PAD y (+ PAD h))))
    (if (painted? pixels x y) 1 0)))

(test-case "nothing is drawn outside the box, not even long names or high frets"
  (for* ([style '(classic horizontal)]
         [left? '(#f #t)]
         [size '((90 112) (180 180) (60 150))]
         [shape+tuning (list (cons '(2 x 2 2 1 x) GUITAR)
                             (cons '(17 19 19 17 17 17) GUITAR)
                             (cons '(0 0 0 3) '(67 60 64 69))
                             (cons '(12 x 12 12 12 14 x 15 x 12) '(23 28 33 38 43 47 52 57 62 67)))]
         [name '("F#m7b5 · Fa#m7b5" "C#m7b5/G# · Do#m7b5/Sol#" "sin nombre todavía, y encima larguísimo")])
    (define w (car size))
    (define h (cadr size))
    (check-equal? (outside-box (render (car shape+tuning) (cdr shape+tuning)
                                       #:style style #:left? left? #:name name #:w w #:h h) w h)
                  0
                  (format "~a ~a ~a" style shape+tuning name))))

(test-case "a long name leaves room at both sides for fonts that overflow"
  (for* ([left? '(#f #t)] [style '(classic horizontal)] [w '(60 90 180)])
    (define pixels (render '(17 19 19 17 17 17) GUITAR #:style style #:left? left?
                           #:name "C#m7b5/G# · Do#m7b5/Sol#" #:w w #:h (* w 5/4)))
    (check-equal? (for*/sum ([x (list PAD (+ PAD w -1))] [y (in-range PAD (+ PAD (quotient w 7)))])
                    (if (painted? pixels x y) 1 0))
                  0
                  (format "~a ~a" style w))))

(test-case "the left-handed diagram is the mirror of the other one"
  ; Without roles or names there is no text in a shape at the nut of a classic diagram.
  (define right (render '(x 3 2 0 1 0) GUITAR #:style 'classic))
  (define left (render '(x 3 2 0 1 0) GUITAR #:style 'classic #:left? #t))
  (define same (render '(0 1 0 2 3 x) (reverse GUITAR) #:style 'classic))
  (check-not-equal? right left)
  (check-equal? left same))

(test-case "open strings show the colour of their note"
  (define (count-of role)
    (define c (role-ink (get-theme 'print) 'root))
    (define pixels (render '(x 0 2 2 1 0) GUITAR #:style 'classic
                           #:roles (list #f role 'fifth 'third 'third 'fifth)))
    (for/sum ([i (in-range 0 (bytes-length pixels) 4)])
      (if (and (= (bytes-ref pixels (+ i 1)) (send c red))
               (= (bytes-ref pixels (+ i 2)) (send c green))
               (= (bytes-ref pixels (+ i 3)) (send c blue)))
          1
          0)))
  (check > (count-of 'root) 10)
  (check-equal? (count-of 'fifth) 0))
