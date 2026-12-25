#lang racket/base

(require rackunit
         racket/file
         racket/list
         racket/path
         racket/runtime-path
         racket/string
         "../src/include/I18N.rkt"
         "../src/include/SETTINGS.rkt"
         "../src/include/TUNINGS.rkt")

(define-runtime-path SRC_DIR "../src")

(define (holes text) (length (regexp-match* #rx"~a" text)))
(define (text-row key) (assq key TEXTS))

(define-syntax-rule (in-language new body ...)
  (let ([before (current-language)])
    (dynamic-wind (lambda () (set-language! new))
                  (lambda () body ...)
                  (lambda () (set-language! before)))))

(test-case "every text is in both languages, once, with the same holes"
  (check-false (check-duplicates (map car TEXTS)))
  (for ([row (in-list TEXTS)])
    (with-check-info (['key (car row)])
      (check-equal? (length row) 3)
      (check-true (andmap non-empty-string? (cdr row)))
      (check-equal? (holes (second row)) (holes (third row)))
      ; ~a is the only directive: any other ~ would break the formatting.
      (for ([text (in-list (cdr row))])
        (check-equal? (length (regexp-match* #rx"~" text)) (holes text))))))

(test-case "the language is Spanish until it is changed"
  (check-equal? (current-language) 'es)
  (check-equal? (tr 'sequence-save-chord) "Guardar acorde")
  (in-language 'en
    (check-equal? (tr 'sequence-save-chord) "Save chord"))
  (check-exn exn:fail:contract? (lambda () (set-language! 'fr)))
  (check-equal? (current-language) 'es))

(test-case "the change of language reaches other threads"
  (in-language 'en
    (let ([seen #f])
      (thread-wait (thread (lambda () (set! seen (tr 'cancel)))))
      (check-equal? seen "Cancel"))))

(test-case "arguments fill the holes"
  (check-equal? (tr 'variant-count 3 12) "3 de 12")
  (check-equal? (string-append (tr 'foreign-note "Fa" "C" "Do, Mi, Sol") " "
                               (tr 'foreign-suggestion "Fa") " Csus4")
                "Fa no es una nota de C (Do, Mi, Sol). Con Fa sería Csus4")
  ; A ~ typed by the user is text like any other.
  (check-true (string-contains? (tr 'search-unknown "~a~s") "«~a~s»")))

(test-case "an unknown key is reported by name"
  (check-exn #rx"no-such-text" (lambda () (tr 'no-such-text))))

(test-case "the settings window can name every option and every preset"
  (for ([setting (in-list SETTINGS_OPTIONS)])
    (check-true (string? (tr (car setting))))
    (for ([value (in-list (cdr setting))])
      (check-true (string? (tr-option (car setting) value)))))
  (for ([preset (in-list TUNING_PRESETS)])
    (check-true (string? (tr-option 'tuning (car preset)))))
  (check-equal? (tr-option 'theme 'dark) "Oscuro"))

; A misspelt key only fails when its text is shown, so look for them all.
(define (tr-calls datum)
  (cond
    [(and (list? datum) (>= (length datum) 2) (eq? (car datum) 'tr)
          (list? (cadr datum)) (= (length (cadr datum)) 2)
          (eq? (caadr datum) 'quote) (symbol? (cadadr datum)))
     (cons (cons (cadadr datum) (length (cddr datum)))
           (append-map tr-calls (cddr datum)))]
    [(pair? datum) (append (tr-calls (car datum)) (tr-calls (cdr datum)))]
    [else '()]))

(define (read-module path)
  (parameterize ([read-accept-reader #t] [read-accept-lang #t])
    (call-with-input-file path read)))

(test-case "the program only asks for texts that exist, with all their arguments"
  (check-equal? (tr-calls '(f (tr 'a (tr 'b) 1) (tr k))) '((a . 2) (b . 0)))
  (for* ([path (in-list (find-files (lambda (p) (path-has-extension? p #".rkt")) SRC_DIR))]
         [call (in-list (tr-calls (read-module path)))])
    (with-check-info (['file (file-name-from-path path)] ['key (car call)])
      (check-not-false (text-row (car call)))
      (when (text-row (car call))
        (check-equal? (cdr call) (holes (second (text-row (car call)))))))))
