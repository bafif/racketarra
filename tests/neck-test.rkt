#lang racket/base

(require rackunit
         racket/class
         racket/draw
         racket/math
         "../src/include/COLORS.rkt"
         "../src/include/NECK.rkt")

(define TUNINGS
  '((67 60 64 69)
    (40 45 50 55 59 64)
    (35 40 45 50 55 59 64)
    (23 28 33 38 43 47 52 57 62 67)))
(define SIZES '((900 170) (1280 260) (1900 420)))

; A click on the place where a note is drawn gives back that note.
(for* ([tuning TUNINGS] [size SIZES] [capo '(0 2 7)] [left? '(#f #t)])
  (define strings (length tuning))
  (define w (car size))
  (define h (cadr size))
  (test-case (format "~a strings, ~ax~a, capo ~a, left-handed ~a" strings w h capo left?)
    (for* ([string strings] [fret (cons 'x (for/list ([f (- 25 capo)]) f))])
      (define-values (x y) (neck-point w h string fret #:strings strings #:capo capo #:left? left?))
      (check-true (and (< 0 x w) (< 0 y h)))
      (check-equal? (neck-hit w h x y #:strings strings #:capo capo #:left? left?)
                    (cons string fret)))))

(define (hit x y #:capo [capo 0] #:left? [left? #f])
  (neck-hit 1100 215 x y #:strings 6 #:capo capo #:left? left?))
(define (point string fret #:capo [capo 0] #:left? [left? #f])
  (neck-point 1100 215 string fret #:strings 6 #:capo capo #:left? left?))

(test-case "a click only has to be near the string and before the fret wire"
  (define-values (x1 y1) (point 2 5))
  (define-values (x2 _y) (point 2 6))
  (define-values (_x y2) (point 3 5))
  (define dx (* 0.45 (- x2 x1)))
  (define dy (* 0.45 (- y1 y2)))
  (for* ([sx (list (- dx) dx)] [sy (list (- dy) dy)])
    (check-equal? (hit (+ x1 sx) (+ y1 sy)) '(2 . 5))))

(test-case "the highest string is at the top, and frets go away from the nut"
  (define-values (x-low y-low) (point 0 3))
  (define-values (x-high y-high) (point 5 4))
  (check < y-high y-low)
  (check < x-low x-high)
  (define-values (left-3 _a) (point 0 3 #:left? #t))
  (define-values (left-4 _b) (point 0 4 #:left? #t))
  (check > left-3 left-4))

(test-case "a left-handed neck is the mirror of the other one"
  (for* ([capo '(0 3)] [fret '(x 0 1 12)])
    (define-values (x y) (point 1 fret #:capo capo))
    (define-values (mirror-x mirror-y) (point 1 fret #:capo capo #:left? #t))
    (check-= (+ x mirror-x) 1100 1e-6)
    (check-equal? y mirror-y)))

(test-case "with a capo, it and everything behind it is the open string"
  (define-values (behind y) (point 4 1))
  (check-equal? (hit behind y #:capo 3) '(4 . 0))
  (define-values (open-x _) (point 4 0))
  (check-equal? (hit open-x y #:capo 3) '(4 . 0))
  (define-values (physical-4 _y) (point 4 4))
  (check-equal? (hit physical-4 y #:capo 3) '(4 . 1)))

(test-case "clicks outside the neck hit nothing"
  (check-false (hit 500 0))
  (check-false (hit 500 214))
  (check-false (hit 3 100))
  (check-false (hit 1099 100))
  (check-false (hit -20 100))
  (check-false (hit 2000 100)))

; -> a function that tells the colour of a pixel
(define (render w h . markers)
  (define image (make-bitmap w h #f))
  (define dc (new bitmap-dc% [bitmap image]))
  (send dc clear)
  (define pen (send dc get-pen))
  (draw-neck dc w h #:theme (get-theme 'light) #:tuning '(40 45 50 55 59 64) #:markers markers)
  (check-equal? (send dc get-pen) pen "the dc is left as it was")
  (lambda (x y)
    (define c (make-object color%))
    (send dc get-pixel (exact-round x) (exact-round y) c)
    (list (send c red) (send c green) (send c blue))))

(test-case "dots are painted where clicks look for them, in the colour of their role"
  (define pixel (render 1100 215 (marker 4 3 #f 'third 'voicing) (marker 1 0 #f 'root 'voicing)))
  (define (rgb c) (list (send c red) (send c green) (send c blue)))
  (define t (get-theme 'light))
  (define-values (x1 y1) (point 4 3))
  (define-values (x2 y2) (point 1 0))
  (check-equal? (pixel x1 y1) (rgb (role-color t 'third)))
  (check-equal? (pixel x2 y2) (rgb (role-color t 'root))))

(test-case "the chosen fingering covers the map, whatever the order"
  (define strong (marker 2 7 #f 'fifth 'voicing))
  (define faint (marker 2 7 #f 'fifth 'map))
  (define-values (x y) (point 2 7))
  (check-equal? ((render 1100 215 strong faint) x y) ((render 1100 215 faint strong) x y))
  (check-not-equal? ((render 1100 215 faint) x y) ((render 1100 215 strong) x y)))

(test-case "the natural height is enough for the strings not to be squeezed"
  (for ([strings '(4 6 10)])
    (define h (neck-natural-height 1000 strings))
    (define (gap h)
      (define-values (x0 y0) (neck-point 1000 h 0 1 #:strings strings))
      (define-values (x1 y1) (neck-point 1000 h 1 1 #:strings strings))
      (- y0 y1))
    (check-= (gap h) (gap (* 2 h)) 0.01)
    (check < (gap (* 0.8 h)) (gap h))))
