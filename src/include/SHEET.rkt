#lang racket/base

; The whole sequence as a sheet: numbered diagrams in rows, on screen, as PNG and as PDF.

(require racket/class
         racket/draw
         racket/list
         racket/math
         racket/string
         "COLORS.rkt"
         "DIAGRAM.rkt"
         "PAINT.rkt"
         "SETTINGS.rkt")

(provide (struct-out sheet-item)
         PER_ROW
         draw-sheet
         sheet-height
         sheet-pages
         save-sheet-png
         save-sheet-pdf)

; roles: per string, the role of its note or #f.
(struct sheet-item (name shape tuning capo roles) #:transparent)

(define PER_ROW 6)

; MEASURES
;;;;;;;;;;

; A4 in points. On screen and in images the sheet keeps the same proportions.
(define A4_WIDTH 595.0)
(define A4_HEIGHT 842.0)

; Everything below is for a sheet as wide as an A4 page, and is scaled with its width.
(define MARGIN 36)
(define TITLE_ROW 38)
(define TITLE_SIZE 20)
(define SUBTITLE_ROW 16)
(define SUBTITLE_SIZE 10)
(define FOOTER_ROW 18)
(define COLUMN_GAP 10)
(define ROW_GAP 14)
(define TAG_ROW 12)        ; number of the chord and capo
(define TAG_SIZE 8)

(define CELL_WIDTH (/ (- A4_WIDTH (* 2 MARGIN) (* COLUMN_GAP (sub1 PER_ROW))) PER_ROW))

(define (cell-height style)
  (define-values (w h) (diagram-size style 6))
  (+ TAG_ROW (* CELL_WIDTH (/ h w))))

(define (rows-height rows style)
  (if (zero? rows)
      0
      (+ (* rows (cell-height style)) (* (sub1 rows) ROW_GAP))))

(define (row-count count) (ceiling (/ count PER_ROW)))

(define (has-title? title) (and title (not (regexp-match? #px"^\\s*$" title))))

(define (head-height title subtitle)
  (+ (if (has-title? title) TITLE_ROW 0) (if subtitle SUBTITLE_ROW 0)))

; Height of the whole sheet when it is w wide.
(define (sheet-height w count style #:title [title #f] #:subtitle [subtitle #f])
  (exact-ceiling
   (* (/ w A4_WIDTH)
      (+ (* 2 MARGIN)
         (head-height title subtitle)
         (rows-height (row-count count) style)))))

(define (default-capo-label capo) (format "Capo ~a" capo))

; DRAWING
;;;;;;;;;

; labels: #f, or for every item what its dots say (a list per string, or #f).
; subtitle: #f, or a line under the title. tuning-label: #f, or what turns the
; tuning of each chord into the text that goes next to its capo.
(define (draw-sheet dc w items
                    #:title [title #f]
                    #:style [style 'classic]
                    #:left? [left? #f]
                    #:theme [t (get-theme 'print)]
                    #:capo-label [capo-label default-capo-label]
                    #:labels [labels #f]
                    #:subtitle [subtitle #f]
                    #:tuning-label [tuning-label #f])
  (define s (/ w A4_WIDTH))
  (with-dc-state dc
    (define top (draw-title dc s title subtitle t))
    (draw-rows dc s top items 1 (or labels (map (lambda (_) #f) items)) style left? t
               capo-label tuning-label)))

; -> where the diagrams start
(define (draw-title dc s title subtitle t)
  (when (has-title? title)
    (define room (* s (- A4_WIDTH (* 2 MARGIN))))
    (define size (fitting-size dc title (* s TITLE_SIZE) room 'bold))
    (draw-centered-text dc title (* s MARGIN) (* s (+ MARGIN 9)) size (theme-foreground t)
                        #:weight 'bold #:align 'left))
  (define top (+ MARGIN (head-height title subtitle)))
  (when subtitle
    (draw-centered-text dc subtitle (* s MARGIN) (* s (- top SUBTITLE_ROW 1))
                        (fitting-size dc subtitle (* s SUBTITLE_SIZE)
                                      (* s (- A4_WIDTH (* 2 MARGIN))) 'normal)
                        (theme-foreground t) #:align 'left))
  (* s top))

(define (draw-rows dc s top items first-number labels style left? t capo-label tuning-label)
  (define cell-h (cell-height style))
  (for ([item (in-list items)] [item-labels (in-list labels)] [i (in-naturals)])
    (define-values (row column) (quotient/remainder i PER_ROW))
    (define x (* s (+ MARGIN (* column (+ CELL_WIDTH COLUMN_GAP)))))
    (define y (+ top (* s row (+ cell-h ROW_GAP))))
    (define w (* s CELL_WIDTH))
    (define tag-y (+ y (* s (/ TAG_SIZE 2))))
    (draw-centered-text dc (number->string (+ first-number i)) x tag-y (* s TAG_SIZE)
                        (theme-secondary t) #:align 'left)
    (define notes
      (append (if tuning-label (list (tuning-label (sheet-item-tuning item))) '())
              (if (positive? (sheet-item-capo item)) (list (capo-label (sheet-item-capo item))) '())))
    (when (pair? notes)
      (define text (string-join notes " · "))
      (draw-centered-text dc text (+ x w) tag-y
                          (fitting-size dc text (* s TAG_SIZE) (* 0.82 w) 'bold)
                          (theme-foreground t) #:align 'right #:weight 'bold))
    (draw-diagram dc x (+ y (* s TAG_ROW)) w (* s (- cell-h TAG_ROW))
                  #:theme t #:style style #:left? left?
                  #:name (sheet-item-name item)
                  #:shape (sheet-item-shape item)
                  #:tuning (sheet-item-tuning item)
                  #:roles (sheet-item-roles item)
                  #:labels item-labels
                  #:valign 'top)))

; FILES
;;;;;;;

; Cairo cannot make images taller than this.
(define MAX_PIXELS 32000)

(define (save-sheet-png path items
                        #:title [title #f]
                        #:style [style 'classic]
                        #:left? [left? #f]
                        #:theme [t (get-theme 'print)]
                        #:capo-label [capo-label default-capo-label]
                        #:labels [labels #f]
                        #:subtitle [subtitle #f]
                        #:tuning-label [tuning-label #f]
                        #:width [width 1600])
  (define height (sheet-height width (length items) style #:title title #:subtitle subtitle))
  (define s (min 1 (/ MAX_PIXELS height)))
  (define w (exact-ceiling (* s width)))
  (define h (exact-ceiling (* s height)))
  (define image (make-bitmap w h #f))
  (define dc (new bitmap-dc% [bitmap image]))
  (send dc set-background (theme-background t))
  (send dc clear)
  (draw-sheet dc w items #:title title #:style style #:left? left? #:theme t
              #:capo-label capo-label #:labels labels #:subtitle subtitle #:tuning-label tuning-label)
  (send dc set-bitmap #f)
  (define out (open-output-bytes))
  (unless (send image save-file out 'png)
    (raise (exn:fail:filesystem (format "save-sheet-png: cannot write ~a" path)
                                (current-continuation-marks))))
  (write-file-atomically! path (get-output-bytes out)))

; Splits the sheet in pages: list of lists of items. A row is never cut.
(define (sheet-pages items style #:title [title #f] #:subtitle [subtitle #f])
  (define (rows-that-fit room)
    (max 1 (exact-floor (/ (+ room ROW_GAP) (+ (cell-height style) ROW_GAP)))))
  (define room (- A4_HEIGHT (* 2 MARGIN) FOOTER_ROW))
  (define (split items per-page)
    (if (<= (length items) per-page)
        (list items)
        (cons (take items per-page) (split (drop items per-page) (* PER_ROW (rows-that-fit room))))))
  (split items (* PER_ROW (rows-that-fit (- room (head-height title subtitle))))))

(define (save-sheet-pdf path items
                        #:title [title #f]
                        #:style [style 'classic]
                        #:left? [left? #f]
                        #:theme [t (get-theme 'print)]
                        #:capo-label [capo-label default-capo-label]
                        #:labels [labels #f]
                        #:subtitle [subtitle #f]
                        #:tuning-label [tuning-label #f])
  (define pages (sheet-pages items style #:title title #:subtitle subtitle))
  (define setup (new ps-setup%))
  (send setup copy-from (current-ps-setup))
  (send setup set-orientation 'portrait)
  (send setup set-scaling 1 1)
  (send setup set-translation 0 0)
  (send setup set-margin 0 0)
  ; Cairo keeps to itself what goes wrong while it writes a file.
  (define out (open-output-bytes))
  (define dc
    (parameterize ([current-ps-setup setup])
      (new pdf-dc% [interactive #f] [use-paper-bbox #f] [as-eps #f]
           [width A4_WIDTH] [height A4_HEIGHT] [output out])))
  (unless (send dc ok?)
    (raise (exn:fail:filesystem (format "save-sheet-pdf: cannot write ~a" path)
                                (current-continuation-marks))))
  (send dc start-doc (or title "racketarra"))
  (for/fold ([rest-labels (or labels (map (lambda (_) #f) items))]
             [number 1]
             #:result (void))
            ([page (in-list pages)] [i (in-naturals 1)])
    (send dc start-page)
    (with-dc-state dc
      (define top (if (= i 1) (draw-title dc 1 title subtitle t) MARGIN))
      (define count (length page))
      (draw-rows dc 1 top page number (take rest-labels count) style left? t
                 capo-label tuning-label)
      (when (pair? (cdr pages))
        (draw-centered-text dc (format "~a / ~a" i (length pages))
                            (/ A4_WIDTH 2) (- A4_HEIGHT MARGIN) TAG_SIZE (theme-secondary t))))
    (send dc end-page)
    (values (drop rest-labels (length page)) (+ number (length page))))
  (send dc end-doc)
  (write-file-atomically! path (get-output-bytes out)))
