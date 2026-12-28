#lang racket/base

(require racket/file
         racket/port)

(provide SETTINGS_OPTIONS
         MAX_CAPO
         default-settings
         load-settings
         save-settings!
         current-config-dir
         settings-path
         valid-tuning?
         valid-capo?
         write-file-atomically!)

; VALUES
;;;;;;;;;

; The settings that are chosen from a closed list, with their values in the
; order in which the settings window shows them.
(define SETTINGS_OPTIONS
  '((language      es en)
    (notation      both american latin)
    (variant-mode  position ease grid)
    (dot-label     note function)
    (theme         light dark)
    (diagram-style classic horizontal)))

; Past the octave a capo leaves nothing comfortable to play.
(define MAX_CAPO 12)

(define (valid-capo? v)
  (and (exact-integer? v) (<= 0 v MAX_CAPO)))

; From 3 to 10 strings, each from C0 to C7: nothing with frets goes further.
(define (valid-tuning? v)
  (and (list? v)
       (<= 3 (length v) 10)
       (for/and ([midi (in-list v)])
         (and (exact-integer? midi) (<= 12 midi 96)))))

(define (valid-volume? v)
  (and (real? v) (<= 0 v 1)))

(define (valid-last-sequence? v)
  (or (not v) (and (string? v) (path-string? v))))

(define (one-of key)
  (let ([options (cdr (assq key SETTINGS_OPTIONS))])
    (lambda (v) (and (memq v options) #t))))

; Every setting: its default value and what makes a value acceptable.
(define SETTINGS_TABLE
  (list
   (list 'language      'es                 (one-of 'language))
   (list 'notation      'both               (one-of 'notation))
   (list 'variant-mode  'position           (one-of 'variant-mode))
   (list 'inversions?   #t                  boolean?)
   (list 'dot-label     'note               (one-of 'dot-label))
   (list 'theme         'light              (one-of 'theme))
   (list 'diagram-style 'classic            (one-of 'diagram-style))
   (list 'left-handed?  #f                  boolean?)
   (list 'sound?        #t                  boolean?)
   (list 'volume        0.8                 valid-volume?)
   (list 'tuning        '(40 45 50 55 59 64) valid-tuning?)
   (list 'capo          0                   valid-capo?)
   (list 'last-sequence #f                  valid-last-sequence?)))

(define DEFAULTS
  (for/hasheq ([row (in-list SETTINGS_TABLE)])
    (values (car row) (cadr row))))

(define (default-settings) DEFAULTS)

(define (valid-setting? key value)
  (let ([row (assq key SETTINGS_TABLE)])
    (and row ((caddr row) value))))

; FILE
;;;;;;;

(define current-config-dir
  (make-parameter (build-path (find-system-path 'pref-dir) "racketarra")))

(define (settings-path)
  (build-path (current-config-dir) "settings.rktd"))

; The only datum of a line, or #f. The file is data: no reader extensions.
(define (line->datum line)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (call-with-default-reading-parameterization
     (lambda ()
       (parameterize ([read-accept-reader #f]
                      [read-accept-lang #f]
                      [read-accept-graph #f])
         (let* ([in (open-input-string line)]
                [datum (read in)])
           (and (eof-object? (read in)) datum)))))))

; Each setting has a line of its own, "(key value)", so that a damaged one
; does not take the rest along.
(define (load-settings)
  (let ([lines (with-handlers ([exn:fail? (lambda (e) '())])
                 (call-with-input-file (settings-path)
                   (lambda (in) (port->lines in #:line-mode 'any))))])
    (for/fold ([settings DEFAULTS])
              ([line (in-list lines)])
      (let ([datum (line->datum line)])
        (if (and (list? datum)
                 (= (length datum) 2)
                 (valid-setting? (car datum) (cadr datum)))
            (hash-set settings (car datum) (cadr datum))
            settings)))))

; Raises exn:fail:filesystem when the file cannot be written.
(define (save-settings! settings)
  (make-directory* (current-config-dir))
  (write-file-atomically!
   (settings-path)
   (let ([out (open-output-string)])
     (for ([row (in-list SETTINGS_TABLE)])
       (let* ([key (car row)]
              [value (hash-ref settings key (cadr row))])
         (write (list key (if (valid-setting? key value) value (cadr row))) out)
         (newline out)))
     (get-output-string out))))

; The content, a string or bytes, goes to a new file that then takes the place of the old one: if
; anything fails halfway, the old one is still whole.
(define (write-file-atomically! path content)
  (let* ([target (follow-links path)]
         [mode (and (file-exists? target)
                    (file-or-directory-permissions target 'bits))])
    ; On Windows it would take the place of the folder.
    (when (directory-exists? target)
      (raise-arguments-error 'write-file-atomically! "there is a folder with that name"
                             "path" target))
    (call-with-atomic-output-file
     target
     (lambda (out temporary-path)
       (if (bytes? content) (write-bytes content out) (write-string content out))
       (when mode
         (file-or-directory-permissions temporary-path mode))))))

; Replacing a link would leave the file it points to out of date.
(define (follow-links path [depth 0])
  (let ([path (path->complete-path path)])
    (if (and (link-exists? path) (< depth 32))
        (let-values ([(dir name must-be-dir?) (split-path path)])
          (follow-links (path->complete-path (resolve-path path) dir) (+ depth 1)))
        path)))
