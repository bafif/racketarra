#lang racket/base

(require racket/file
         racket/list
         racket/string
         "BASE.rkt"
         "I18N.rkt"
         "SETTINGS.rkt"
         "THEORY.rkt")

(provide entry entry? entry-chord entry-shape entry-tuning entry-capo
         sequence sequence? sequence-title sequence-entries
         empty-sequence
         sequence-retitle
         sequence-replace
         sequence-add
         sequence-remove
         sequence-move
         sequence-duplicate
         sequence-clear
         sequence->string
         string->sequence
         save-sequence!
         load-sequence)

; A saved chord. chord is #f when the shape has no name. The guard keeps out
; anything that could be written to a file but not read back. The comments
; that somebody wrote in the file go along with their chord: above is a list
; of lines and beside is what follows the frets, or #f.
(struct entry (chord shape tuning capo above beside)
  #:transparent
  #:constructor-name make-entry
  #:omit-define-syntaxes
  #:guard (lambda (chord shape tuning capo above beside name)
            (unless (or (not chord) (chord? chord))
              (raise-argument-error name "(or/c chord? #f)" chord))
            (unless (valid-tuning? tuning)
              (raise-argument-error name "valid-tuning?" tuning))
            (unless (valid-capo? capo)
              (raise-argument-error name "valid-capo?" capo))
            (unless (and (list? shape)
                         (= (length shape) (length tuning))
                         (andmap (lambda (f) (fret-in-reach? f capo)) shape))
              (raise-argument-error name "a shape that fits the tuning and the capo" shape))
            (values chord shape tuning capo above beside)))

(define (entry chord shape tuning capo #:above [above '()] #:beside [beside #f])
  (make-entry chord shape tuning capo above beside))

; title is a string, empty when there is none; entries is a list of entry.
; head and tail are the comments above the title and after the last chord.
(struct sequence (title entries head tail)
  #:transparent
  #:constructor-name make-sequence
  #:omit-define-syntaxes)

(define (sequence title entries #:head [head '()] #:tail [tail '()])
  (make-sequence (or title "") entries head tail))

(define (fret-in-reach? fret capo)
  (or (eq? fret 'x)
      (and (exact-nonnegative-integer? fret)
           (<= (+ fret capo) NECK_FRETS))))

(define empty-sequence (sequence "" '()))

; EDITING
;;;;;;;;;;

; An index that does not exist leaves the sequence as it was.

(define (with-entries s entries)
  (make-sequence (sequence-title s) entries (sequence-head s) (sequence-tail s)))

(define (sequence-retitle s title)
  (make-sequence title (sequence-entries s) (sequence-head s) (sequence-tail s)))

(define (uncommented e)
  (entry (entry-chord e) (entry-shape e) (entry-tuning e) (entry-capo e)))

(define (index-in? s index)
  (and (exact-nonnegative-integer? index)
       (< index (length (sequence-entries s)))))

(define (sequence-add s e)
  (with-entries s (append (sequence-entries s) (list e))))

(define (sequence-remove s index)
  (if (index-in? s index)
      (let-values ([(before after) (split-at (sequence-entries s) index)])
        (with-entries s (append before (cdr after))))
      s))

; The new chord takes the place of the old one, comments included.
(define (sequence-replace s index e)
  (if (index-in? s index)
      (let ([old (list-ref (sequence-entries s) index)])
        (with-entries s (list-set (sequence-entries s) index
                                  (entry (entry-chord e) (entry-shape e)
                                         (entry-tuning e) (entry-capo e)
                                         #:above (entry-above old) #:beside (entry-beside old)))))
      s))

; direction: -1 one place to the left, +1 one place to the right.
(define (sequence-move s index direction)
  (let ([target (+ index direction)])
    (if (and (index-in? s index) (index-in? s target))
        (let ([entries (sequence-entries s)])
          (with-entries s (list-set (list-set entries index (list-ref entries target))
                                    target (list-ref entries index))))
        s)))

; The copy goes at the end: that is how a progression gets repeated.
(define (sequence-duplicate s index)
  (if (index-in? s index)
      (sequence-add s (uncommented (list-ref (sequence-entries s) index)))
      s))

; The title stays: emptying the box is not starting another song.
(define (sequence-clear s)
  (with-entries s '()))

; WRITING
;;;;;;;;;;

(define DEFAULT_TUNING (hash-ref (default-settings) 'tuning))

(define (shape->string shape)
  (string-join (for/list ([fret (in-list shape)])
                 (if (eq? fret 'x) "x" (number->string fret)))
               ; x02210 is only readable while each fret is a single digit.
               (if (ormap (lambda (fret) (and (number? fret) (> fret 9))) shape) "-" "")))

(define (tuning->string tuning)
  (string-join (map number->string tuning) " "))

; Tuning and capo are written only where they change.
(define (sequence->string s)
  (let ([out (open-output-string)]
        [title (string-normalize-spaces (sequence-title s))])
    (define (line . parts)
      (for ([part (in-list parts)]) (write-string part out))
      (newline out))
    (define (comments lines) (for ([text (in-list lines)]) (line text)))
    (comments (sequence-head s))
    (unless (string=? title "")
      (line "title: " title))
    (for/fold ([tuning DEFAULT_TUNING] [capo 0] #:result (void))
              ([e (in-list (sequence-entries s))])
      (comments (entry-above e))
      (unless (equal? (entry-tuning e) tuning)
        (line "tuning: " (tuning->string (entry-tuning e))))
      (unless (= (entry-capo e) capo)
        (line "capo: " (number->string (entry-capo e))))
      (line (if (entry-chord e) (chord-name (entry-chord e) 'american) "?")
            " "
            (shape->string (entry-shape e))
            (if (entry-beside e) (string-append " " (entry-beside e)) ""))
      (values (entry-tuning e) (entry-capo e)))
    (comments (sequence-tail s))
    (get-output-string out)))

; READING
;;;;;;;;;;

(define (fail line-number key . args)
  (raise-user-error (tr 'file-error-line line-number (apply tr key args))))

(define (string->fret str)
  (cond
    [(string-ci=? str "x") 'x]
    [(regexp-match? #px"^[0-9]+$" str) (string->number str)]
    [else #f]))

; "x02210" or "x-x-12-14-15-14" -> shape, or #f when it is neither.
(define (string->shape str)
  (let* ([parts (if (string-contains? str "-")
                    (string-split str "-" #:trim? #f)
                    (map string (string->list str)))]
         [frets (map string->fret parts)])
    (and (pair? frets) (andmap values frets) frets)))

; The name may have spaces in it ("la menor x02210") and so may the frets
; ("Am x 0 2 2 1 0"). Returns the words of the name and the shape, or #f.
(define (split-chord-line words strings)
  (let ([count (length words)])
    (or (and (> count strings)
             (let ([frets (map string->fret (take-right words strings))])
               (and (andmap values frets)
                    (cons (drop-right words strings) frets))))
        (and (> count 1)
             (let ([shape (string->shape (last words))])
               (and shape (cons (drop-right words 1) shape)))))))

(define (parse-entry text tuning capo above beside line-number)
  (let* ([strings (length tuning)]
         [parts (split-chord-line (string-split text) strings)])
    (unless parts
      (fail line-number 'file-error-chord-line text))
    (let* ([name (string-join (car parts) " ")]
           [shape (cdr parts)]
           [ch (and (not (string=? name "?")) (parse-chord name))])
      (unless (or ch (string=? name "?"))
        (fail line-number 'file-error-chord-name name))
      (unless (= (length shape) strings)
        (fail line-number 'file-error-string-count (length shape) strings))
      (for ([fret (in-list shape)])
        (unless (fret-in-reach? fret capo)
          (fail line-number 'file-error-fret fret (- NECK_FRETS capo))))
      (entry ch shape tuning capo #:above above #:beside beside))))

(define (parse-tuning text line-number)
  (let* ([words (string-split text)]
         [tuning (for/list ([word (in-list words)])
                   (and (regexp-match? #px"^[0-9]+$" word) (string->number word)))])
    (unless (valid-tuning? tuning)
      (fail line-number 'file-error-tuning text))
    tuning))

(define (parse-capo text line-number)
  (let ([capo (and (regexp-match? #px"^[0-9]+$" text) (string->number text))])
    (unless (valid-capo? capo)
      (fail line-number 'file-error-capo text MAX_CAPO))
    capo))

(define (strip-comment text)
  (string-trim (car (regexp-match #rx"^[^;]*" text))))

; From the ; on, or #f.
(define (comment-in text)
  (cond [(regexp-match #rx";.*$" text) => (lambda (m) (string-trim (car m) #:left? #f))]
        [else #f]))

; Raises exn:fail:user, with the number of the line, when one makes no sense.
(define (string->sequence str)
  ; above: comments waiting for the chord that comes after them.
  (for/fold ([title ""] [tuning DEFAULT_TUNING] [capo 0] [entries '()] [head '()] [above '()]
             #:result (make-sequence title (reverse entries) head (reverse above)))
            ; Some editors start the file with a byte order mark.
            ([raw (in-list (regexp-split #rx"\r\n|\r|\n" (string-trim str "\uFEFF" #:right? #f)))]
             [line-number (in-naturals 1)])
    (let* ([text (strip-comment raw)]
           [comment (comment-in raw)]
           [setting (regexp-match #px"^\\s*(\\p{L}+)\\s*:(.*)$" raw)]
           [key (and setting (string-downcase (cadr setting)))]
           [with-comment (if comment (cons comment above) above)])
      (cond
        [(string=? text "") (values title tuning capo entries head with-comment)]
        ; A title may have a ; of its own: it is not a comment there.
        [(equal? key "title")
         (let ([top? (null? entries)])
           (values (string-normalize-spaces (caddr setting)) tuning capo entries
                   (if top? (append head (reverse above)) head)
                   (if top? '() above)))]
        [(equal? key "tuning")
         (values title (parse-tuning (strip-comment (caddr setting)) line-number) capo
                 entries head with-comment)]
        [(equal? key "capo")
         (values title tuning (parse-capo (strip-comment (caddr setting)) line-number)
                 entries head with-comment)]
        [setting (fail line-number 'file-error-setting (cadr setting))]
        [else
         (values title tuning capo
                 (cons (parse-entry text tuning capo (reverse above) comment line-number) entries)
                 head '())]))))

; FILES
;;;;;;;;

(define (save-sequence! s path)
  (write-file-atomically! path (sequence->string s)))

; UTF-8 whatever the locale is, or else the Latin-1 of older editors: any
; other reading would lose the accents for good the next time it is saved.
(define (load-sequence path)
  (let ([bytes (file->bytes path)])
    (string->sequence (with-handlers ([exn:fail:contract? (lambda (e) (bytes->string/latin-1 bytes))])
                        (bytes->string/utf-8 bytes)))))
