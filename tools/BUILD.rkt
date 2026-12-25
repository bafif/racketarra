#lang racket/base

; Builds the program that opens with a double click, with no Racket installed,
; for the system this runs on:
;
;   racket tools/BUILD.rkt           leaves the folder and its archive in dist/
;   racket tools/BUILD.rkt --check   also opens the result, to see that it starts

(require compiler/find-exe
         file/tar
         file/zip
         racket/cmdline
         racket/file
         racket/runtime-path
         racket/system)

(define NAME "racketarra")
(define-runtime-path ROOT "..")
(define DIST (build-path ROOT "dist"))
(define FOLDER (build-path DIST NAME)) ; what the archive holds
(define OS (system-type 'os*))         ; 'linux, 'windows or 'macosx
; How long the program has to stay open to believe that it started.
(define CHECK_SECONDS 15)

(define (raco . args)
  (unless (apply system* (find-exe) "-N" "raco" "-l-" "raco" args)
    (error 'build "raco ~a failed" (car args))))

(define (executable-name)
  (case OS
    [(windows) (string-append NAME ".exe")]
    [(macosx) (string-append NAME ".app")]
    [else NAME]))

(define (icon-arguments)
  (define (icon extension)
    (path->string (build-path ROOT "assets" (string-append "icon." extension))))
  (case OS
    [(windows) (list "--ico" (icon "ico"))]
    [(macosx) (list "--icns" (icon "icns"))]
    [else '()]))

(define (build)
  (define work (make-temporary-file "racketarra-build-~a" 'directory))
  (define executable (path->string (build-path work (executable-name))))
  (define main (path->string (simplify-path (build-path ROOT "src" "MAIN.rkt"))))
  (delete-directory/files FOLDER #:must-exist? #f)
  (make-directory* DIST)
  (raco "make" main)
  (apply raco "exe" "--gui" "-o" executable (append (icon-arguments) (list main)))
  (raco "distribute" (path->string FOLDER) executable)
  (delete-directory/files work)
  ; On Linux the program is left in bin/, next to its libraries: this puts it
  ; in sight for whoever opens the folder.
  (when (eq? OS 'linux)
    (make-file-or-directory-link (build-path "bin" NAME) (build-path FOLDER NAME)))
  (copy-file (build-path ROOT "LICENSE") (build-path FOLDER "LICENSE.txt")))

; The file names carry no version, so that the link to the latest one is stable.
(define (pack)
  (define file
    (format "~a-~a-~a.~a" NAME
            (case OS [(macosx) "macos"] [else OS])
            (system-type 'arch)
            (if (eq? OS 'linux) "tar.gz" "zip")))
  (define target (build-path DIST file))
  (when (file-exists? target) (delete-file target))
  (parameterize ([current-directory DIST])
    (case OS
      [(linux) (tar-gzip file NAME)]
      ; It keeps the links and the signature inside the application.
      [(macosx) (unless (system* "/usr/bin/ditto" "-c" "-k" "--keepParent" NAME file)
                  (error 'build "ditto failed"))]
      [else (zip file NAME)]))
  (printf "~a: ~a MB\n" file (quotient (file-size target) 1000000)))

; Opens the program from another folder and closes it after a while.
(define (check)
  (define program
    (simplify-path
     (case OS
       [(macosx) (build-path FOLDER (executable-name) "Contents" "MacOS" NAME)]
       [else (build-path FOLDER (executable-name))])))
  (define-values (process out in err)
    (parameterize ([current-directory (find-system-path 'temp-dir)])
      (subprocess (current-output-port) #f (current-error-port) program)))
  (close-output-port in)
  (when (sync/timeout CHECK_SECONDS process)
    (error 'build "the program closed by itself, with status ~a" (subprocess-status process)))
  (subprocess-kill process #t)
  (printf "~a opens\n" program))

(module+ main
  (define check? #f)
  (command-line
   #:program "BUILD.rkt"
   #:once-each [("--check") "Open the program to see that it starts" (set! check? #t)])
  (build)
  (when check? (check))
  (pack))
