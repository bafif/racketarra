#lang racket/base

(require rackunit
         racket/file
         "../src/include/SETTINGS.rkt"
         "../src/include/TUNINGS.rkt")

(define-syntax-rule (with-config-dir body ...)
  (let ([dir (make-temporary-file "racketarra-~a" 'directory)])
    (dynamic-wind
     void
     (lambda () (parameterize ([current-config-dir (build-path dir "config")]) body ...))
     (lambda () (delete-directory/files dir)))))

(define (write-settings-file! text)
  (make-directory* (current-config-dir))
  (call-with-output-file (settings-path) #:exists 'truncate
    (lambda (out) (if (bytes? text) (write-bytes text out) (write-string text out)))))

(define (settings-with . keys+values)
  (apply hash-set* (default-settings) keys+values))

(define CHANGED
  (settings-with 'language 'en 'notation 'latin 'variant-mode 'grid 'inversions? #f
                 'dot-label 'function 'theme 'dark 'diagram-style 'horizontal
                 'left-handed? #t 'sound? #f 'volume 0.25 'tuning '(67 60 64 69) 'capo 3
                 'last-sequence "/música/la \"mía\"\n; (rara).txt"))

(test-case "a fresh start uses the defaults and writes nothing"
  (with-config-dir
    (check-equal? (load-settings) (default-settings))
    (check-false (directory-exists? (current-config-dir))))
  (check-equal? (hash-ref (default-settings) 'language) 'es)
  (check-equal? (hash-ref (default-settings) 'notation) 'both)
  (check-equal? (tuning-preset (hash-ref (default-settings) 'tuning)) 'standard))

(test-case "what is saved comes back"
  (for ([key (in-hash-keys (default-settings))])
    (check-not-equal? (hash-ref CHANGED key) (hash-ref (default-settings) key)))
  (with-config-dir
    (save-settings! CHANGED)
    (check-equal? (load-settings) CHANGED)
    (save-settings! (default-settings))
    (check-equal? (load-settings) (default-settings))
    ; No temporary files left behind.
    (check-equal? (directory-list (current-config-dir)) (list (string->path "settings.rktd")))))

(test-case "a damaged file is read as far as it makes sense"
  (with-config-dir
    (write-settings-file!
     (string-append "(theme dark)\r\n"
                    "(capo 2\n"
                    ")))\n"
                    "\n"
                    "(volume loud)\n"
                    "(unknown 1)\n"
                    "(notation . latin)\n"
                    "(language en) (language es)\n"
                    "#reader racket/base (sound? #f)\n"
                    "(left-handed? #t)\n"
                    "(tuning (40 45"))
    (check-equal? (load-settings) (settings-with 'theme 'dark 'left-handed? #t))
    (write-settings-file! #"\377\376\0\1\2(((\"")
    (check-equal? (load-settings) (default-settings))
    (write-settings-file! "")
    (check-equal? (load-settings) (default-settings))))

(test-case "a directory where the file should be is not fatal"
  (with-config-dir
    (make-directory* (settings-path))
    (check-equal? (load-settings) (default-settings))))

(test-case "values that make no sense fall back one by one"
  (define BAD
    '((language fr) (notation "both") (variant-mode 3) (inversions? yes) (dot-label #f)
      (theme blue) (diagram-style ()) (left-handed? 0) (sound? "#t") (volume 1.5) (volume -1)
      (volume +nan.0) (tuning (40 45)) (tuning (40 45 50.5)) (tuning 6) (tuning (40 45 . 50))
      (tuning (40 45 500)) (tuning (1 2 3 4 5 6 7 8 9 10 11)) (capo -1) (capo 1.0) (capo 30)
      (last-sequence "") (last-sequence 7)))
  (for ([bad (in-list BAD)])
    (with-check-info (['setting bad])
      (with-config-dir
        (write-settings-file! (format "~s\n(theme dark)\n" bad))
        (check-equal? (load-settings) (settings-with 'theme 'dark))
        ; Nor are they written.
        (save-settings! (settings-with (car bad) (cadr bad)))
        (check-equal? (load-settings) (default-settings))))))

(test-case "every preset is a valid tuning"
  (for ([preset (in-list TUNING_PRESETS)])
    (check-true (valid-tuning? (cdr preset)))))

(test-case "a write that fails leaves the old file whole"
  (with-config-dir
    (save-settings! CHANGED)
    (define path (settings-path))
    ; Not a string: the failure comes after the new file was opened.
    (check-exn exn:fail? (lambda () (write-file-atomically! path 'not-text)))
    (check-equal? (load-settings) CHANGED)
    (check-equal? (length (directory-list (current-config-dir))) 1)))

(test-case "a reader never sees half a file"
  (with-config-dir
    (define path (build-path (current-config-dir) "big.txt"))
    (make-directory* (current-config-dir))
    (define (text c) (make-string 200000 c))
    (write-file-atomically! path (text #\a))
    (define writer
      (thread (lambda ()
                (for ([i (in-range 30)])
                  (write-file-atomically! path (text (if (even? i) #\b #\a)))))))
    (let loop ([whole? #t])
      (let* ([seen (file->string path)]
             [whole? (and whole? (or (string=? seen (text #\a)) (string=? seen (text #\b))))])
        (if (thread-running? writer) (loop whole?) (check-true whole?))))))

(unless (eq? (system-type) 'windows)
  (test-case "links stay links and permissions stay as they were"
    (with-config-dir
      (define dir (current-config-dir))
      (define real (build-path dir "real" "song.txt"))
      (make-parent-directory* real)
      (write-file-atomically! real "old")
      (file-or-directory-permissions real #o640)
      (make-file-or-directory-link (build-path "real" "song.txt") (build-path dir "link.txt"))
      (write-file-atomically! (build-path dir "link.txt") "new")
      (check-true (link-exists? (build-path dir "link.txt")))
      (check-equal? (file->string real) "new")
      (check-equal? (file-or-directory-permissions real 'bits) #o640))))
