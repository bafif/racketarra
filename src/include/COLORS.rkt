#lang racket/base

; Every colour of the program lives here, grouped in themes.

(require racket/class
         racket/draw)

(provide (struct-out theme)
         get-theme
         ROLES
         role-color role-text-color role-ink role-glow role-map-color
         mix-colors
         contrast-ratio
         readable-on)

; A role paints a dot: fill is the dot, text is what is written inside it.
(struct paint (fill text))

(struct theme
  (name            ; 'light 'dark 'print
   background      ; window
   panel           ; boxes and lists on top of the window
   field           ; text fields and buttons
   foreground      ; main text
   secondary       ; help lines, fret numbers
   border          ; separators and box outlines
   accent          ; selection, links, active controls
   accent-text     ; text over the accent
   danger          ; delete buttons, errors
   neck neck-edge  ; wood
   fret-wire       ; brass
   nut             ; bone
   string-color
   string-shade    ; lower edge of the strings, gives them volume
   inlay
   capo capo-text
   pin-ring        ; thick border of pinned dots
   diagram-line    ; grid of the classic diagram
   barre           ; bar behind the dots
   roles))         ; role -> paint

(define ROLES '(root third fifth seventh extra foreign))

(define (rgb r g b) (make-color r g b))

; HELPERS
;;;;;;;;;

; Mixes two colours: t = 0 gives a, t = 1 gives b.
(define (mix-colors a b t)
  (define (channel x y)
    (inexact->exact (round (+ (* x (- 1 t)) (* y t)))))
  (make-color (channel (send a red) (send b red))
              (channel (send a green) (send b green))
              (channel (send a blue) (send b blue))))

(define (luminance c)
  (define (linear v)
    (let ([s (/ v 255.0)])
      (if (<= s 0.03928) (/ s 12.92) (expt (/ (+ s 0.055) 1.055) 2.4))))
  (+ (* 0.2126 (linear (send c red)))
     (* 0.7152 (linear (send c green)))
     (* 0.0722 (linear (send c blue)))))

; Contrast ratio as WCAG defines it, from 1 to 21.
(define (contrast-ratio a b)
  (let ([la (luminance a)] [lb (luminance b)])
    (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05))))

(define WHITE (rgb 255 255 255))
(define BLACK (rgb 0 0 0))

; The colour closest to c that reaches the wanted contrast over a background.
(define (readable-on c background wanted)
  (define target
    (if (> (contrast-ratio WHITE background) (contrast-ratio BLACK background)) WHITE BLACK))
  (let loop ([t 0.0])
    (define candidate (mix-colors c target (min t 1.0)))
    (if (or (>= t 1.0) (>= (contrast-ratio candidate background) wanted))
        candidate
        (loop (+ t 0.04)))))

; THEMES
;;;;;;;;

; The original trio (magenta root, yellow third, green fifth), brightened until it stands
; out over the dark wood, plus blue for sevenths and orange for the other added notes.
(define DARK_TEXT (rgb 28 22 8))
(define SCREEN_ROLES
  (hasheq 'root    (paint (rgb 204 28 122) WHITE)
          'third   (paint (rgb 242 208 44) DARK_TEXT)
          'fifth   (paint (rgb 36 132 58)  WHITE)
          'seventh (paint (rgb 34 112 204) WHITE)
          'extra   (paint (rgb 240 138 48) DARK_TEXT)
          'foreign (paint (rgb 152 152 148) DARK_TEXT)))

(define LIGHT
  (theme 'light
         (rgb 247 244 237) (rgb 255 253 248) (rgb 255 255 255)
         (rgb 38 32 20) (rgb 104 95 77) (rgb 217 209 192)
         (rgb 160 20 96) WHITE (rgb 178 38 30)
         (rgb 62 46 20) (rgb 40 29 10)
         (rgb 178 150 72) (rgb 238 230 208)
         (rgb 188 186 180) (rgb 20 14 4) (rgb 122 104 68)
         (rgb 58 62 70) WHITE
         (rgb 255 250 234)
         (rgb 92 82 62) (rgb 176 164 138)
         SCREEN_ROLES))

(define DARK
  (theme 'dark
         (rgb 27 25 22) (rgb 38 35 30) (rgb 50 46 39)
         (rgb 240 234 220) (rgb 172 163 144) (rgb 72 66 55)
         (rgb 240 104 170) (rgb 32 8 22) (rgb 246 124 108)
         (rgb 74 54 24) (rgb 104 80 42)
         (rgb 190 160 78) (rgb 232 223 200)
         (rgb 186 184 178) (rgb 26 18 6) (rgb 138 117 78)
         (rgb 150 156 166) (rgb 18 18 20)
         (rgb 255 250 234)
         (rgb 150 140 118) (rgb 112 103 84)
         SCREEN_ROLES))

; White paper: same hues, neutral greys.
(define PRINT
  (struct-copy theme LIGHT
               [name 'print]
               [background WHITE] [panel WHITE] [field WHITE]
               [foreground (rgb 20 20 20)] [secondary (rgb 96 96 96)] [border (rgb 210 210 210)]
               [diagram-line (rgb 84 84 84)] [barre (rgb 172 172 172)]))

(define (get-theme name)
  (case name
    [(light) LIGHT]
    [(dark) DARK]
    [(print) PRINT]
    [else (raise-argument-error 'get-theme "(or/c 'light 'dark 'print)" name)]))

; ROLES
;;;;;;;

; #f and unknown roles are painted as notes foreign to the chord.
(define (role-paint t role)
  (hash-ref (theme-roles t) role (lambda () (hash-ref (theme-roles t) 'foreign))))

(define (role-color t role) (paint-fill (role-paint t role)))
(define (role-text-color t role) (paint-text (role-paint t role)))

; The role's hue, usable as a line over the window background and over panels.
(define (role-ink t role)
  (readable-on (readable-on (role-color t role) (theme-background t) 3.0) (theme-panel t) 3.0))

; Faint dot of the map of notes: the wood tinted with the role.
(define (role-map-color t role)
  (mix-colors (theme-neck t) (role-color t role) 0.24))

; Text of the faint dots.
(define (role-glow t role)
  (readable-on (role-color t role) (role-map-color t role) 4.5))
