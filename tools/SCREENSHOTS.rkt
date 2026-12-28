#lang racket/base

; Takes again the pictures of the README. It uses the real window, on a
; display of its own, and "import", from ImageMagick:
;
;   xvfb-run -a -s "-screen 0 1600x1000x24" racket tools/SCREENSHOTS.rkt

(require racket/class
         racket/file
         racket/gui/base
         racket/runtime-path
         racket/system
         "../src/include/MODEL.rkt"
         "../src/include/NECK.rkt"
         "../src/include/SETTINGS.rkt"
         "../src/include/UI.rkt")

(define-runtime-path PICTURES "../docs/capturas")

(define SONG #<<END
title: Ensayo del sábado
G 320003
D xx0232
Em 022000
C x32010
G 320003
D xx0232
C x32010

END
  )

(define dir (make-temporary-file "racketarra-~a" 'directory))
(define song (build-path dir "Ensayo del sábado.txt"))
(display-to-file SONG song)
(current-config-dir dir)
(save-settings! (hash-set (default-settings) 'last-sequence (path->string song)))

(define window (start-app))
(define (settle) (for ([_ 10]) (sleep/yield 0.05)))
(define (view name) (send window get-view name))
(define (setting key) (hash-ref (model-settings (send window get-model)) key))

(define (click v x y)
  (for ([type '(motion left-down left-up leave)])
    (send v on-event (new mouse-event% [event-type type] [left-down (eq? type 'left-down)]
                          [x (inexact->exact (round x))] [y (inexact->exact (round y))])))
  (settle))
(define (press v id)
  (send v paint-on (send v get-dc))
  (define center (send v region-center id))
  (click v (car center) (cdr center)))
(define (mark string fret)
  (define v (view 'neck))
  (define-values (w h) (send v get-client-size))
  (define-values (x y) (neck-point (- w 12) h string fret #:strings 6 #:capo (setting 'capo) #:left? #f))
  (click v (+ x 6) y))
(define (type text)
  (define editor (send (view 'search) get-editor))
  (send editor erase)
  (send editor insert text)
  (settle))
(define (change . pairs)
  (send window update!
        (lambda (m) (update-settings m (apply hash-set* (model-settings m) pairs))))
  (settle))

(define (picture name of)
  (settle)
  (define-values (w h) (send of get-size))
  (unless (system* (find-executable-path "import") "-window" "root"
                   "-crop" (format "~ax~a+~a+~a" w h (send of get-x) (send of get-y))
                   "+repage" "-strip" (build-path PICTURES name))
    (error 'screenshots "import failed")))

(settle)
(type "Am")
(mark 4 1)
(mark 0 'x)
(picture "fijar.png" window)

(press (view 'name) 'release)
(type "")
(for ([place '((1 3) (2 2) (3 2) (4 1) (5 3))]) (apply mark place))
(picture "inverso.png" window)

(press (view 'name) 'release)
(change 'theme 'dark 'variant-mode 'grid 'capo 2)
(type "G")
(picture "grilla.png" window)

(change 'theme 'light 'variant-mode 'position 'capo 0)
(press (view 'tools) 'see)
(picture "secuencia.png" (view 'sheet))

(delete-directory/files dir)
(exit 0)
