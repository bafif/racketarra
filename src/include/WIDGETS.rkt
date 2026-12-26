#lang racket/base

; Controls drawn by the program, so that they follow its themes and look the
; same on every system. A view is a canvas whose drawing also says what can be
; clicked: each control adds a region while it is painted.

(require racket/class
         racket/gui/base
         racket/list
         racket/math
         racket/string
         "COLORS.rkt"
         "PAINT.rkt")

(provide ui-theme set-ui-theme!
         view% field% layout-panel% keyboard-mixin forget-focus!
         draw-label fit-text wrap-text label-width fill-box draw-line
         button-width draw-button draw-link draw-toggle draw-slider draw-stepper
         draw-choices choices-height draw-scrolled SCROLLBAR_WIDTH
         draw-logo make-icon
         TEXT_SIZE SMALL_SIZE BUTTON_HEIGHT)

(define TEXT_SIZE 13.5)
(define SMALL_SIZE 12)
(define BUTTON_HEIGHT 30)
(define SCROLLBAR_WIDTH 12)
(define WHEEL_STEP 48)

; Every window shows the same theme; whoever changes it refreshes them.
(define theme-now (get-theme 'light))
(define (ui-theme) theme-now)
(define (set-ui-theme! t) (set! theme-now t))

; VIEW
;;;;;;

; id stays the same from one painting to the next; action is a thunk, or #f in
; a disabled control. A region with `drag` follows the mouse while the button
; is down: it receives the coordinates. clip is #f, or the (list x y w h) in
; which a scrolled region can be seen.
(struct region (id x y w h action drag tip clip))

(define (in-box? mx my x y w h) (and (<= x mx) (< mx (+ x w)) (<= y my) (< my (+ y h))))
(define (inside? r mx my)
  (and (in-box? mx my (region-x r) (region-y r) (region-w r) (region-h r))
       (or (not (region-clip r)) (apply in-box? mx my (region-clip r)))))

(define view%
  (class canvas%
    (init-field paint                       ; (view dc width height) -> void
                [background theme-background])
    (inherit get-client-size refresh get-dc set-cursor)

    (define regions '())   ; the last one painted goes first: it is on top
    (define clip #f)       ; (list x y w h) while painting something scrolled
    (define mouse #f)      ; (cons x y) while the mouse is over the view
    (define hover #f)      ; ids
    (define pressed #f)
    (define focused #f)
    (define scroll 0)
    (define scroll-room 0) ; how far down it can go

    (super-new)

    ; What the controls ask while they are painted.
    (define/public (hot? id) (and (equal? hover id) (or (not pressed) (equal? pressed id))))
    (define/public (down? id) (and (equal? pressed id) (equal? hover id)))
    (define/public (focused? id) (equal? focused id))
    (define/public (mouse-in? x y w h)
      (and mouse
           (in-box? (car mouse) (cdr mouse) x y w h)
           (or (not clip) (apply in-box? (car mouse) (cdr mouse) clip))))

    (define/public (add-region! id x y w h action #:drag [drag #f] #:tip [tip #f])
      (set! regions (cons (region id x y w h action drag tip clip) regions)))

    ; Middle of a control, to click on it from a test.
    (define/public (region-center id)
      (define r (find-region id))
      (and r (cons (+ (region-x r) (/ (region-w r) 2)) (+ (region-y r) (/ (region-h r) 2)))))
    (define/public (region-ids) (map region-id regions))

    (define (find-region id) (findf (lambda (r) (equal? (region-id r) id)) regions))
    (define (region-at mx my) (findf (lambda (r) (inside? r mx my)) regions))

    ; SCROLLING

    (define/public (get-scroll) scroll)
    (define/public (scroll-to! y)
      (set! scroll (max 0 (min y scroll-room)))
      (refresh))
    (define/public (make-room! y) (set! scroll-room (max scroll-room y)))
    (define/public (clamp-scroll! room)
      (set! scroll-room (max 0 room))
      (set! scroll (max 0 (min scroll scroll-room))))
    (define/public (set-clip! box) (set! clip box))

    ; PAINTING

    (define/override (on-paint) (paint-on (get-dc)))

    ; Also used to get the picture of the view without a window manager.
    (define/public (paint-on dc)
      (define-values (w h) (get-client-size))
      (set! regions '())
      (with-dc-state dc
        (send dc set-background (background (ui-theme)))
        (send dc clear)
        (paint this dc w h)
        (define under (and mouse (not pressed) (region-at (car mouse) (cdr mouse))))
        (when (and under (region-tip under))
          (draw-tip dc under w h))))

    ; MOUSE

    (define/override (on-event event)
      (define x (send event get-x))
      (define y (send event get-y))
      (define type (send event get-event-type))
      (cond
        [(eq? type 'leave)
         (set! mouse #f)
         (set-hover! #f)]
        [else
         (set! mouse (cons x y))
         (define r (region-at x y))
         (case type
           [(left-down)
            (forget-focus! this)
            (set! pressed (and r (region-id r)))
            (when (and r (region-drag r)) ((region-drag r) x y))
            (refresh)]
           [(left-up)
            (define was pressed)
            (set! pressed #f)
            (refresh)
            (when (and r was (equal? was (region-id r)) (region-action r) (not (region-drag r)))
              ((region-action r)))]
           [(motion enter)
            (when (and pressed (send event get-left-down))
              (define dragged (find-region pressed))
              (when (and dragged (region-drag dragged)) ((region-drag dragged) x y)))])
         (set-hover! (and r (region-id r)))
         (set-cursor (and r (region-action r) HAND))]))

    (define (set-hover! id)
      (unless (equal? id hover)
        (set! hover id)
        (refresh)))

    (define/override (on-char event)
      (case (send event get-key-code)
        [(wheel-up up) (scroll-to! (- scroll WHEEL_STEP))]
        [(wheel-down down) (scroll-to! (+ scroll WHEEL_STEP))]
        [(prior next)
         (define-values (w h) (get-client-size))
         (scroll-to! ((if (eq? (send event get-key-code) 'prior) - +) scroll (* 0.8 h)))]
        [else (super on-char event)]))

    ; KEYBOARD

    ; Moves the focus to another control of the view, in reading order.
    ; Returns #f when there are no more in that direction.
    (define/public (move-focus! step)
      (define stops
        (for/list ([r (in-list (reverse regions))]
                   #:when (and (region-action r) (not (region-drag r))))
          (region-id r)))
      (define at (and focused (index-of stops focused)))
      (define next (if at (+ at step) (if (positive? step) 0 (sub1 (length stops)))))
      (set! focused (and (<= 0 next (sub1 (length stops))) (list-ref stops next)))
      (when focused (reveal! (find-region focused)))
      (refresh)
      (and focused #t))
    (define (reveal! r)
      (when (region-clip r)
        (define top (- (region-y r) (second (region-clip r))))
        (define hidden-below (- (+ top (region-h r)) (fourth (region-clip r))))
        (cond
          [(< top 0) (scroll-to! (+ scroll top -12))]
          [(> hidden-below 0) (scroll-to! (+ scroll hidden-below 12))])))
    (define/public (drop-focus!)
      (when focused
        (set! focused #f)
        (refresh)))
    (define/public (press-focused!)
      (define r (and focused (find-region focused)))
      (and r (region-action r) (begin ((region-action r)) #t)))))

(define HAND (make-object cursor% 'hand))

; KEYBOARD
;;;;;;;;;;

; Tab goes through the fields and the drawn controls of a window; Enter and
; the space bar press the control that has the focus.
(define keyboard<%> (interface () forget-focus!))

; A click anywhere takes the focus away from the control that Tab had reached.
(define (forget-focus! widget)
  (define top (send widget get-top-level-window))
  (when (is-a? top keyboard<%>) (send top forget-focus!)))

(define (keyboard-mixin frame%)
  (class* frame% (keyboard<%>)
    (init-field [stops (lambda () '())]          ; fields and views, in order
                ; The canvas that receives the keys while the focus is on a view:
                ; views do not take them away from the fields when clicked.
                [key-holder (lambda () #f)]
                [other-key (lambda (event typing?) #f)]) ; -> whether it was used
    (super-new)

    (define current #f) ; field or view that Tab reached last, or #f

    (define/public (forget-focus!)
      (when (is-a? current view%) (send current drop-focus!))
      (set! current #f))

    (define (move-focus! step)
      (define all (stops))
      (define count (length all))
      (define start
        (or current
            (for/first ([s (in-list all)] #:when (and (is-a? s field%) (send s has-caret?))) s)))
      (define from (index-of all start))
      ; The rest of the view first; then every other stop, and back to it.
      (unless (and (is-a? current view%) (send current move-focus! step))
        (let loop ([i (cond [from (+ from step)] [(positive? step) 0] [else (sub1 count)])]
                   [left count])
          (define s (list-ref all (modulo i count)))
          (cond
            [(zero? left) (void)]
            [(is-a? s field%)
             (forget-focus!)
             (set! current s)
             (send s focus)]
            [(send s move-focus! step)
             (unless (eq? s current) (forget-focus!))
             (send (or (key-holder) s) focus)
             (set! current s)]
            [else (loop (+ i step) (sub1 left))]))))

    (define/override (on-subwindow-char receiver event)
      (define key (send event get-key-code))
      (define typing? (is-a? receiver editor-canvas%))
      (cond
        [(and (eqv? key #\tab) (not (send event get-control-down)))
         (move-focus! (if (send event get-shift-down) -1 1))
         #t]
        [(and (is-a? current view%) (not typing?) (memv key '(#\space #\return numpad-enter)))
         (send current press-focused!)
         #t]
        [(other-key event typing?) #t]
        [else (super on-subwindow-char receiver event)]))))

; LAYOUT
;;;;;;;;

; A panel that places its children where `arrange` says: from its width and
; height, a list of (list x y w h).
(define layout-panel%
  (class panel%
    (init-field arrange minimum) ; minimum: -> (list width height)
    (super-new)
    (define/override (container-size info) (apply values (minimum)))
    (define/override (place-children info w h)
      (for/list ([place (in-list (arrange w h))])
        (map (lambda (v) (max 0 (exact-round v))) place)))))

; TEXT
;;;;;;

; Text on one line, centred at height y.
(define (draw-label dc str x y
                    #:size [size TEXT_SIZE]
                    #:color [color (theme-foreground (ui-theme))]
                    #:weight [weight 'normal]
                    #:align [align 'left])
  (draw-centered-text dc str x y size color #:weight weight #:align align))

(define (label-width dc str [size TEXT_SIZE] [weight 'normal])
  (text-width dc str (ui-font size weight)))

; Cuts the end of the text when it does not fit.
(define (fit-text dc str room [size TEXT_SIZE] [weight 'normal])
  (if (<= (label-width dc str size weight) room)
      str
      (let loop ([n (sub1 (string-length str))])
        (define cut (string-append (string-trim (substring str 0 (max 0 n)) #:left? #f) "…"))
        (if (or (<= n 0) (<= (label-width dc cut size weight) room))
            cut
            (loop (sub1 n))))))

; -> list of lines
(define (wrap-text dc str room [size TEXT_SIZE] [weight 'normal])
  (define-values (lines line)
    (for/fold ([lines '()] [line ""]) ([word (in-list (string-split str))])
      (define longer (if (string=? line "") word (string-append line " " word)))
      (if (or (string=? line "") (<= (label-width dc longer size weight) room))
          (values lines longer)
          (values (cons line lines) word))))
  (reverse (cons line lines)))

; SHAPES
;;;;;;;;

(define (fill-box dc x y w h fill #:border [border #f] #:radius [radius 7] #:width [width 1])
  (if border (set-pen dc border width) (no-pen dc))
  (if fill (set-brush dc fill) (no-brush dc))
  (send dc draw-rounded-rectangle x y w h (min radius (/ w 2) (/ h 2))))

(define (draw-line dc x1 y1 x2 y2 [color (theme-border (ui-theme))])
  (draw-segment dc x1 y1 x2 y2 color 1))

(define (draw-focus view dc id x y w h)
  (when (send view focused? id)
    (fill-box dc (- x 2.5) (- y 2.5) (+ w 5) (+ h 5) #f
              #:border (theme-accent (ui-theme)) #:radius 9 #:width 2)))

(define (draw-tip dc r w h)
  (define t (ui-theme))
  (define str (region-tip r))
  (define tip-w (+ 16 (label-width dc str SMALL_SIZE)))
  (define tip-h 23)
  (define x (max 2 (min (- w tip-w 2) (+ (region-x r) (/ (- (region-w r) tip-w) 2)))))
  (define below (+ (region-y r) (region-h r) 5))
  (define y (if (<= (+ below tip-h) h) below (max 0 (- (region-y r) tip-h 5))))
  (fill-box dc x y tip-w tip-h (theme-foreground t) #:radius 5)
  (draw-label dc str (+ x 8) (+ y (/ tip-h 2)) #:size SMALL_SIZE #:color (theme-background t)))

; Icons are lines and triangles: fonts do not have the same symbols everywhere.
(define (draw-icon dc icon cx cy color)
  (define (triangle dx)
    (no-pen dc)
    (set-brush dc color)
    (send dc draw-polygon (list (cons (* -0.8 dx) -5) (cons (* -0.8 dx) 5) (cons dx 0)) cx cy))
  (define (stroke . points)
    (set-pen dc color 1.8)
    (for ([from (in-list points)] [to (in-list (cdr points))])
      (send dc draw-line (+ cx (car from)) (+ cy (cdr from)) (+ cx (car to)) (+ cy (cdr to)))))
  (define (speaker)
    (no-pen dc)
    (set-brush dc color)
    (send dc draw-polygon '((-7 . -2.5) (-4 . -2.5) (0 . -6) (0 . 6) (-4 . 2.5) (-7 . 2.5)) cx cy))
  (case icon
    [(play) (triangle 5)]
    [(left) (stroke '(2.5 . -5) '(-2.5 . 0) '(2.5 . 5))]
    [(right) (stroke '(-2.5 . -5) '(2.5 . 0) '(-2.5 . 5))]
    [(first) (stroke '(4 . -5) '(-1 . 0) '(4 . 5)) (stroke '(-4 . -5) '(-4 . 5))]
    [(last) (stroke '(-4 . -5) '(1 . 0) '(-4 . 5)) (stroke '(4 . -5) '(4 . 5))]
    [(close) (stroke '(-3.8 . -3.8) '(3.8 . 3.8)) (stroke '(-3.8 . 3.8) '(3.8 . -3.8))]
    [(plus) (stroke '(-4.5 . 0) '(4.5 . 0)) (stroke '(0 . -4.5) '(0 . 4.5))]
    [(minus) (stroke '(-4.5 . 0) '(4.5 . 0))]
    [(sound)
     (speaker)
     (no-brush dc)
     (set-pen dc color 1.6)
     (send dc draw-arc (- cx 3) (- cy 4) 8 8 (* -0.3 pi) (* 0.3 pi))
     (send dc draw-arc (- cx 5) (- cy 7) 14 14 (* -0.3 pi) (* 0.3 pi))]
    [(mute)
     (speaker)
     (stroke '(3 . -3) '(8.5 . 3))
     (stroke '(3 . 3) '(8.5 . -3))]))

; The program's mark: three strings with the root, the third and the fifth.
(define (draw-logo dc x y size)
  (define t (ui-theme))
  (define u (/ size 24.0))
  (fill-box dc x y size size (theme-neck t) #:radius (* 5 u))
  (for ([row '(6.5 12 17.5)] [column '(7 12.5 17.5)] [role '(fifth third root)])
    (draw-segment dc (+ x (* 2 u)) (+ y (* row u)) (+ x (* 22 u)) (+ y (* row u))
                  (theme-string-color t) (* 1.1 u))
    (no-pen dc)
    (set-brush dc (role-color t role))
    (draw-disc dc (+ x (* column u)) (+ y (* row u)) (* 3.3 u))))

(define (make-icon size)
  (define image (make-bitmap size size))
  (define dc (new bitmap-dc% [bitmap image]))
  (with-dc-state dc (draw-logo dc 0 0 size))
  (send dc set-bitmap #f)
  image)

; CONTROLS
;;;;;;;;;;

(define ICON_ROOM 20)

(define (button-width dc text [icon #f])
  (+ 26 (if text (label-width dc text TEXT_SIZE 'bold) 0) (if icon (if text ICON_ROOM 4) 0)))

; kind: 'plain; 'primary, the main action; 'ghost, with no box until the mouse
; is over it. action: a thunk, or #f when the button is disabled.
(define (draw-button view dc id x y w h text action
                     #:kind [kind 'plain] #:icon [icon #f] #:tip [tip #f]
                     #:selected? [selected? #f] #:danger? [danger? #f])
  (define t (ui-theme))
  (define hot? (and action (send view hot? id)))
  (define down? (and action (send view down? id)))
  (define strong? (or selected? (and (eq? kind 'primary) action)))
  (define base (if strong? (theme-accent t) (theme-field t)))
  (define fill
    (cond
      [(and (eq? kind 'ghost) (not hot?) (not selected?)) #f]
      [down? (mix-colors base (theme-foreground t) 0.18)]
      [hot? (mix-colors base (if strong? (theme-background t) (theme-foreground t)) 0.1)]
      [else base]))
  (define ink
    (cond
      [strong? (theme-accent-text t)]
      [(not action) (mix-colors (theme-secondary t) (theme-background t) 0.45)]
      [danger? (theme-danger t)]
      [else (theme-foreground t)]))
  (fill-box dc x y w h fill
            #:border (cond [(eq? kind 'ghost) #f]
                           [strong? (theme-accent t)]
                           [else (theme-border t)]))
  (define cy (+ y (/ h 2)))
  (define room (- w 10 (if (and icon text) ICON_ROOM 0)))
  (define str (and text (fit-text dc text room TEXT_SIZE 'bold)))
  (cond
    [(and icon str)
     (define total (+ ICON_ROOM (label-width dc str TEXT_SIZE 'bold)))
     (define left (+ x (/ (- w total) 2)))
     (draw-icon dc icon (+ left 6) cy ink)
     (draw-label dc str (+ left ICON_ROOM) cy #:color ink #:weight 'bold)]
    [icon (draw-icon dc icon (+ x (/ w 2)) cy ink)]
    [else (draw-label dc str (+ x (/ w 2)) cy #:color ink #:weight 'bold #:align 'center)])
  (draw-focus view dc id x y w h)
  (send view add-region! id x y w h action #:tip tip))

; Text that can be clicked, underlined under the mouse. Returns its width.
(define (draw-link view dc id str x y action
                   #:size [size TEXT_SIZE] #:weight [weight 'bold]
                   #:color [color (theme-accent (ui-theme))] #:tip [tip #f])
  (define w (label-width dc str size weight))
  (define h (* 1.5 size))
  (draw-label dc str x y #:size size #:weight weight #:color color)
  (when (send view hot? id)
    (define line-y (+ y (* 0.56 size)))
    (draw-segment dc x line-y (+ x w) line-y color (max 1 (* 0.06 size))))
  (draw-focus view dc id x (- y (/ h 2)) w h)
  (send view add-region! id x (- y (/ h 2)) w h action #:tip tip)
  w)

(define TOGGLE_WIDTH 40)

(define (draw-toggle view dc id right y on? action)
  (define t (ui-theme))
  (define x (- right TOGGLE_WIDTH))
  (define h 22)
  (define top (- y (/ h 2)))
  (fill-box dc x top TOGGLE_WIDTH h
            (if on? (theme-accent t) (mix-colors (theme-border t) (theme-foreground t) 0.22))
            #:radius (/ h 2))
  (no-pen dc)
  (set-brush dc (if on? (theme-accent-text t) (theme-field t)))
  (draw-disc dc (if on? (- right (/ h 2)) (+ x (/ h 2))) y 8)
  (draw-focus view dc id x top TOGGLE_WIDTH h)
  (send view add-region! id x top TOGGLE_WIDTH h action))

; value goes from 0 to 1; change receives the new one while it is dragged.
(define (draw-slider view dc id x y w value change)
  (define t (ui-theme))
  (define knob (+ x (* w value)))
  (draw-segment dc x y (+ x w) y (theme-border t) 4)
  (draw-segment dc x y knob y (theme-accent t) 4)
  (no-pen dc)
  (set-brush dc (theme-accent t))
  (draw-disc dc knob y (if (send view hot? id) 9 8))
  (send view add-region! id (- x 10) (- y 13) (+ w 20) 26 void
        #:drag (lambda (mx my) (change (max 0.0 (min 1.0 (/ (- mx x) (* 1.0 w))))))))

; "-  text  +". The actions are #f at the ends.
(define (draw-stepper view dc id right y w text less more #:less-tip [less-tip #f] #:more-tip [more-tip #f])
  (define x (- right w))
  (define top (- y (/ BUTTON_HEIGHT 2)))
  (draw-button view dc (list id 'less) x top BUTTON_HEIGHT BUTTON_HEIGHT #f less
               #:icon 'minus #:tip less-tip)
  (draw-label dc text (+ x (/ w 2)) y #:align 'center)
  (draw-button view dc (list id 'more) (- right BUTTON_HEIGHT) top BUTTON_HEIGHT BUTTON_HEIGHT #f more
               #:icon 'plus #:tip more-tip))

; One value out of a few: a row of buttons, or a column of them if they do
; not fit. options: list of (cons value text).
(define CHOICE_GAP 6)
(define (choices-widths dc options)
  (map (lambda (o) (button-width dc (cdr o))) options))
(define (choices-in-row? dc options w)
  (<= (+ (apply + (choices-widths dc options)) (* CHOICE_GAP (sub1 (length options)))) w))
(define (choices-height dc options w)
  (if (choices-in-row? dc options w)
      BUTTON_HEIGHT
      (- (* (length options) (+ BUTTON_HEIGHT CHOICE_GAP)) CHOICE_GAP)))

; Aligned to the right edge. choose receives the value.
(define (draw-choices view dc id right top w options value choose)
  (define (option-button o x y width)
    (draw-button view dc (list id (car o)) x y width BUTTON_HEIGHT (cdr o)
                 (lambda () (choose (car o))) #:selected? (equal? (car o) value)))
  (define widths (choices-widths dc options))
  (cond
    [(choices-in-row? dc options w)
     (for/fold ([x (- right (apply + widths) (* CHOICE_GAP (sub1 (length options))))] #:result (void))
               ([o (in-list options)] [width (in-list widths)])
       (option-button o x top width)
       (+ x width CHOICE_GAP))]
    [else
     (define width (min w (apply max widths)))
     (for ([o (in-list options)] [i (in-naturals)])
       (option-button o (- right width) (+ top (* i (+ BUTTON_HEIGHT CHOICE_GAP))) width))]))

; Paints something taller than its place: draw receives the height at which it
; has to start. A view can have one of these.
(define (draw-scrolled view dc x y w h content-height draw)
  (define t (ui-theme))
  (send view clamp-scroll! (- content-height h))
  (define old-clip (send dc get-clipping-region))
  (send dc set-clipping-rect x y w h)
  (send view set-clip! (list x y w h))
  (draw (- y (send view get-scroll)))
  (send view set-clip! #f)
  (send dc set-clipping-region old-clip)
  (when (> content-height h)
    (define thumb-h (max 28 (* h (/ h content-height))))
    (define travel (- h thumb-h))
    (define room (- content-height h))
    (define left (- (+ x w) SCROLLBAR_WIDTH))
    (define thumb-y (+ y (* travel (/ (send view get-scroll) room))))
    (fill-box dc (+ left 3) (+ thumb-y 2) 6 (- thumb-h 4)
              (mix-colors (theme-border t) (theme-secondary t)
                          (if (or (send view hot? 'scrollbar) (send view down? 'scrollbar)) 0.9 0.4))
              #:radius 3)
    (send view add-region! 'scrollbar left y SCROLLBAR_WIDTH h void
          #:drag (lambda (mx my)
                   (send view scroll-to! (* room (/ (- my y (/ thumb-h 2)) (max 1 travel))))))))

; TEXT FIELD
;;;;;;;;;;;;

; The system's text field cannot be painted with the theme, so this one is an
; editor with a frame around it, drawn by four thin canvases.
(define FIELD_EDGE 5)
(define FIELD_SIDE 11)

(define field-editor%
  (class text%
    (init-field placeholder changed)
    (inherit get-text find-string delete insert get-dc)
    (define quiet? #f)
    (super-new)

    (define/public (set-text! str)
      (unless (string=? str (get-text))
        (set! quiet? #t)
        (send this begin-edit-sequence #f)
        (send this erase)
        (insert str)
        (send this end-edit-sequence)
        (set! quiet? #f)))

    (define/augment (after-insert start len)
      (inner (void) after-insert start len)
      ; Something with several lines may be pasted.
      (for ([i (in-range start (+ start len))])
        (when (memv (send this get-character i) '(#\newline #\tab #\return))
          (delete i (add1 i))
          (insert " " i)))
      (notify))
    (define/augment (after-delete start len)
      (inner (void) after-delete start len)
      (notify))
    (define (notify)
      (unless quiet? (changed (get-text)))
      (send this invalidate-bitmap-cache))

    (define/override (on-paint before? dc left top right bottom dx dy draw-caret)
      (when (and before? (string=? (get-text) ""))
        (with-dc-state dc
          (send dc set-font (ui-font TEXT_SIZE))
          (send dc set-text-foreground (theme-secondary (ui-theme)))
          (send dc draw-text (placeholder) (+ dx 2) (+ dy 1) #t)))
      (super on-paint before? dc left top right bottom dx dy draw-caret))))

(define field-canvas%
  (class editor-canvas%
    (init-field special focus-changed)
    (super-new)
    (define/override (on-char event)
      (define key (send event get-key-code))
      ; Shift and an arrow select text, whatever the arrow does by itself.
      (define selecting?
        (and (memq key '(left right home end))
             (or (send event get-shift-down) (send event get-control-down)
                 (send event get-meta-down) (send event get-alt-down))))
      (unless (and (not selecting?) (special key))
        (super on-char event)))
    (define/override (on-focus on?)
      (super on-focus on?)
      (when on? (forget-focus! this))
      (focus-changed on?))))

(define (field-keymap)
  (define keymap (new keymap%))
  (add-text-keymap-functions keymap)
  (for ([prefix '("c:" "d:")])
    (for ([key '("c" "x" "v" "a" "z" "y")]
          [name '("copy-clipboard" "cut-clipboard" "paste-clipboard" "select-all" "undo" "redo")])
      (send keymap map-function (string-append prefix key) name)))
  keymap)

; special: receives the key code before the editor, -> whether it used it.
(define field%
  (class layout-panel%
    (init-field [placeholder (lambda () "")] [changed void] [special (lambda (key) #f)]
                [behind theme-background] [margin 11] [min-width 160])
    (define BOX_HEIGHT 34)
    (define focused? #f)
    (super-new [minimum (lambda () (list min-width (+ BOX_HEIGHT (* 2 margin))))]
               [arrange
                (lambda (w h)
                  (define top (+ (/ (- h BOX_HEIGHT) 2) FIELD_EDGE))
                  (define inner-h (- BOX_HEIGHT (* 2 FIELD_EDGE)))
                  (set! places
                        (list (list 0 0 w top)
                              (list 0 top FIELD_SIDE inner-h)
                              (list FIELD_SIDE top (- w (* 2 FIELD_SIDE)) inner-h)
                              (list (- w FIELD_SIDE) top FIELD_SIDE inner-h)
                              (list 0 (+ top inner-h) w (- h top inner-h))))
                  places)])
    (define places '())
    (inherit get-size)

    ; Each strip draws the whole frame, moved so that its own part shows.
    (define (strip index)
      (new canvas% [parent this] [style '(no-focus)]
           [paint-callback
            (lambda (canvas dc)
              (define t (ui-theme))
              (define-values (w h) (get-size))
              (send dc set-background (behind t))
              (send dc clear)
              (when (pair? places)
                (define place (map exact-round (list-ref places index)))
                (define line (if focused? 2 1))
                (with-dc-state dc
                  (fill-box dc
                            (- (/ line 2) (first place))
                            (- (+ (exact-round (/ (- h BOX_HEIGHT) 2)) (/ line 2)) (second place))
                            (- w line) (- BOX_HEIGHT line) (theme-field t)
                            #:border (if focused? (theme-accent t) (theme-border t))
                            #:radius 8 #:width line))))]))
    (define before (list (strip 0) (strip 1)))
    (define editor (new field-editor% [placeholder (lambda () (placeholder))]
                        [changed (lambda (str)
                                   ; The editor only repaints around the new letter,
                                   ; which would leave the end of the placeholder.
                                   (send canvas refresh)
                                   (changed str))]))
    (send editor set-keymap (field-keymap))
    (send editor set-max-undo-history 200)
    (define canvas
      (new field-canvas% [parent this] [editor editor] [style '(no-border no-hscroll no-vscroll)]
           [special (lambda (key) (special key))]
           [focus-changed (lambda (on?)
                            (set! focused? on?)
                            (for ([s (in-list strips)]) (send s refresh)))]
           [horizontal-inset 0] [vertical-inset 3]))
    (define strips (append before (list (strip 3) (strip 4))))

    (define/public (get-text) (send editor get-text))
    (define/public (set-text! str)
      (unless (string=? str (get-text))
        (send editor set-text! str)
        ; The placeholder is only erased when everything is painted again.
        (send canvas refresh)))
    ; Whether the caret is after the last letter, with nothing selected.
    (define/public (caret-at-end?)
      (define end (send editor last-position))
      (and (= end (send editor get-start-position)) (= end (send editor get-end-position))))
    (define/public (get-editor) editor)
    (define/public (get-canvas) canvas)
    (define/public (has-caret?) focused?)
    (define/override (focus)
      (send canvas focus)
      (send editor set-position 0 (send editor last-position)))

    ; To be called when the theme or the language change. It may be called
    ; while something is being typed here, so it does no more than is needed.
    (define styled-for #f)
    (define/public (restyle)
      (unless (eq? styled-for (ui-theme))
        (set! styled-for (ui-theme))
        (set-colors! styled-for))
      (send canvas refresh)
      (for ([s (in-list strips)]) (send s refresh)))
    (define (set-colors! t)
      (define style (send (send editor get-style-list) find-named-style "Standard"))
      (define delta (new style-delta%))
      (send delta set-delta 'change-nothing)
      (send delta set-delta-foreground (theme-foreground t))
      (send delta set-family 'swiss)
      (send delta set-size-mult 0)
      (send delta set-size-add (exact-round (+ TEXT_SIZE 1)))
      (send delta set-size-in-pixels-on #t)
      (send style set-delta delta)
      (send canvas set-canvas-background (theme-field t)))
    (restyle)))
