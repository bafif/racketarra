#lang racket/base

; Questions, messages and the windows that only have text.

(require racket/class
         racket/gui/base
         racket/list
         racket/path
         racket/string
         (only-in "../../info.rkt" [#%info-lookup info-ref])
         "COLORS.rkt"
         "I18N.rkt"
         "WIDGETS.rkt")

(provide current-ask-file
         current-show-error
         current-ask-save
         current-ask-yes-no
         ask-new-file
         show-how-to
         show-about
         VERSION)

; Written in one place only, the one that packages use.
(define VERSION (info-ref 'version))

; QUESTIONS
;;;;;;;;;;;

; They are parameters so that a test can answer instead of a person.

; mode 'open or 'save -> path or #f. filter: (list text "*.ext").
(define current-ask-file
  (make-parameter
   (lambda (mode title parent directory name filter)
     ; GTK writes the pattern after the label by itself; the others do not.
     (define label
       (if (eq? (system-type) 'unix)
           (first filter)
           (format "~a (~a)" (first filter) (second filter))))
     (define filters (list (list label (second filter)) (list (tr 'files-all) "*.*")))
     (define extension (substring (second filter) 2))
     (if (eq? mode 'open)
         (get-file title parent directory #f #f '() filters)
         (put-file title parent directory name extension '() filters)))))

(define current-show-error
  (make-parameter
   (lambda (parent text)
     (message-box/custom (tr 'error-title) text (tr 'ok) #f #f parent '(stop default=1))
     (void))))

; -> 'save 'discard or 'cancel
(define current-ask-save
  (make-parameter
   (lambda (parent name)
     (case (message-box/custom (tr 'unsaved-title) (tr 'unsaved-question name)
                               (tr 'save) (tr 'cancel) (tr 'dont-save)
                               parent '(caution default=1) 2)
       [(1) 'save]
       [(3) 'discard]
       [else 'cancel]))))

(define current-ask-yes-no
  (make-parameter
   (lambda (parent title text yes)
     (eqv? 1 (message-box/custom title text yes (tr 'cancel) #f parent '(caution default=2) 2)))))

; Where to save something new. The system asks before replacing a file, but it
; does not know about the extension added here.
(define (ask-new-file title parent directory name filter)
  (define extension (substring (second filter) 1))
  (define chosen ((current-ask-file) 'save title parent directory (string-append name extension) filter))
  (define path
    (and chosen
         (if (string-suffix? (string-downcase (path->string chosen)) extension)
             chosen
             (path-add-extension chosen extension #"."))))
  (cond
    [(not path) #f]
    [(and (not (equal? path chosen))
          (file-exists? path)
          (not ((current-ask-yes-no) parent title
                                     (tr 'overwrite-question (path->string (file-name-from-path path)))
                                     (tr 'save))))
     #f]
    [else path]))

; TEXT WINDOWS
;;;;;;;;;;;;;;

(define MARGIN 26)
(define LINE 20)

; paragraphs: list of strings; a bigger heading goes on top.
(define (show-text-window parent title width paragraphs)
  (define window%
    (class (keyboard-mixin dialog%)
      (super-new [label title] [parent parent] [style '(close-button)]
                 [stops (lambda () (list view))]
                 [other-key (lambda (event typing?)
                              (and (memv (send event get-key-code) '(escape #\return numpad-enter))
                                   (send this show #f)
                                   #t))])))
  (define window (new window%))
  (define measuring (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
  (define blocks (map (lambda (p) (wrap-text measuring p (- width (* 2 MARGIN)))) paragraphs))
  (define text-height (apply + (map (lambda (lines) (+ 12 (* LINE (length lines)))) blocks)))
  (define height (+ 84 text-height 60))
  (define view
    (new view% [parent window] [min-width width] [min-height height]
         [paint
          (lambda (view dc w h)
            (draw-logo dc MARGIN 24 34)
            (draw-label dc title (+ MARGIN 46) 41 #:size 20 #:weight 'bold)
            (for/fold ([y 92] #:result (void)) ([lines (in-list blocks)])
              (for ([line (in-list lines)] [i (in-naturals)])
                (draw-label dc line MARGIN (+ y (* i LINE))))
              (+ y 12 (* LINE (length lines))))
            (define button-w (max 90 (button-width dc (tr 'close))))
            (draw-button view dc 'close (- w MARGIN button-w) (- h 48) button-w BUTTON_HEIGHT
                         (tr 'close) (lambda () (send window show #f)) #:kind 'primary))]))
  (send view focus)
  (send window center)
  (send window show #t))

(define (show-how-to parent)
  (show-text-window parent (tr 'how-to-title) 580
                    (list (tr 'how-to-search) (tr 'how-to-pin) (tr 'how-to-build)
                          (tr 'how-to-nut) (tr 'how-to-sequence))))

(define (show-about parent)
  (show-text-window parent (tr 'about-title) 480
                    (list (string-append (tr 'app-name) " · " (tr 'about-version VERSION))
                          (tr 'about-description) (tr 'about-license) (tr 'about-samples))))
