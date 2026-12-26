#lang racket/base

(require file/gunzip
         rackunit
         racket/class
         racket/draw
         racket/file
         racket/list
         "../src/include/COLORS.rkt"
         "../src/include/SHEET.rkt")

(define GUITAR '(40 45 50 55 59 64))
(define AM (sheet-item "Am · Lam" '(x 0 2 2 1 0) GUITAR 0 '(#f root fifth root third fifth)))
(define G (sheet-item "G · Sol" '(3 2 0 0 0 3) GUITAR 2 #f))
(define UKE (sheet-item "sin nombre" '(0 0 0 9) '(67 60 64 69) 0 #f))
(define (items n) (for/list ([i n]) (list-ref (list AM G UKE) (modulo i 3))))

(define-syntax-rule (with-file (path extension) body ...)
  (let ([path (make-temporary-file (string-append "sheet~a." extension))])
    (dynamic-wind void
                  (lambda () body ...)
                  (lambda () (when (file-exists? path) (delete-file path))))))

; A PDF keeps its page list in compressed streams: this is the file with all of them opened.
(define (pdf-text path)
  (define pdf (file->bytes path))
  (apply bytes-append pdf
         (for/list ([where (in-list (regexp-match-positions* #rx#"stream\r?\n" pdf))])
           (define out (open-output-bytes))
           ; Streams start with two bytes of zlib header; the ones that are not text are skipped.
           (with-handlers ([exn:fail? void])
             (inflate (open-input-bytes (subbytes pdf (+ 2 (cdr where)))) out))
           (get-output-bytes out))))

(define (pdf-page-count path)
  (length (regexp-match* #rx#"/Type */Page[^s]" (pdf-text path))))

(test-case "the sheet only grows when a row fills up"
  (for ([style '(classic horizontal)])
    (define (height n) (sheet-height 800 n style))
    (check-equal? (height 1) (height 6))
    (check < (height 6) (height 7))
    (check-equal? (height 7) (height 12))
    (check < (height 1) (sheet-height 800 1 style #:title "Zamba"))
    (check-equal? (height 1) (sheet-height 800 1 style #:title "  "))))

(test-case "pages keep every chord in order and only the last one may have a short row"
  (for* ([style '(classic horizontal)] [n '(0 1 6 14 36 37 200)] [title '(#f "Zamba")])
    (define numbered (range n))
    (define pages (sheet-pages numbered style #:title title))
    (check-equal? (append* pages) numbered)
    (check-true (or (= n 0) (andmap pair? pages)))
    (for ([page (drop-right pages 1)])
      (check-equal? (remainder (length page) PER_ROW) 0)
      ; What fits in a page is less tall than an A4 as wide as the sheet.
      (check <= (sheet-height 595 (length page) style) 842))))

(test-case "the PNG has the size of the sheet"
  (for* ([style '(classic horizontal)] [n '(0 1 14)] [title '(#f "Canción de otoño")])
    (with-file (path "png")
      (save-sheet-png path (items n) #:title title #:style style #:left? #t #:width 1000)
      (define image (read-bitmap path))
      (check-equal? (send image get-width) 1000)
      (check-equal? (send image get-height) (sheet-height 1000 n style #:title title)))))

(test-case "a sequence too long for one image gets smaller instead of failing"
  (with-file (path "png")
    (save-sheet-png path (items 700) #:width 1600)
    (define image (read-bitmap path))
    (check <= (send image get-height) 32000)
    (check-true (< 300 (send image get-width) 1600))))

(test-case "the PDF has as many A4 pages as needed"
  (for ([n '(0 1 14 36 37 100)])
    (with-file (path "pdf")
      (define chords (items n))
      (save-sheet-pdf path chords #:title "Canción larga")
      (check-equal? (subbytes (file->bytes path) 0 5) #"%PDF-")
      (check-regexp-match #rx#"MediaBox *\\[ *0 0 595[.0-9]* 842" (pdf-text path))
      (check-equal? (pdf-page-count path)
                    (length (sheet-pages chords 'classic #:title "Canción larga")))))
  (check-equal? (length (sheet-pages (items 14) 'classic #:title "Zamba")) 1)
  (check > (length (sheet-pages (items 100) 'classic)) 2))

(test-case "a file that cannot be written is reported"
  (define nowhere (build-path (find-system-path 'temp-dir) "no-such-folder-racketarra" "sheet"))
  (check-exn exn:fail? (lambda () (save-sheet-png nowhere (items 2))))
  (check-exn exn:fail? (lambda () (save-sheet-pdf nowhere (items 2)))))

(test-case "the tuning takes a line of its own, or goes with each chord"
  (check < (sheet-height 800 1 'classic) (sheet-height 800 1 'classic #:subtitle "DADGAD"))
  (define asked '())
  (define dc (new bitmap-dc% [bitmap (make-bitmap 800 800)]))
  (draw-sheet dc 800 (items 3) #:subtitle "x"
              #:tuning-label (lambda (tuning) (set! asked (cons (length tuning) asked)) "x"))
  (check-equal? asked '(4 6 6))
  (for ([n '(36 37 100)])
    (with-file (path "pdf")
      (save-sheet-pdf path (items n) #:title "Zamba" #:subtitle "DADGAD")
      (check-equal? (pdf-page-count path)
                    (length (sheet-pages (items n) 'classic #:title "Zamba" #:subtitle "DADGAD"))))))

(test-case "the capo text is only asked for the chords that have one"
  (define asked '())
  (define dc (new bitmap-dc% [bitmap (make-bitmap 800 800)]))
  (draw-sheet dc 800 (items 3) #:theme (get-theme 'print)
              #:capo-label (lambda (n) (set! asked (cons n asked)) (format "Cejilla ~a" n)))
  (check-equal? asked '(2)))
