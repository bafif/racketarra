#lang racket/base

; Builds the program that opens with a double click, with no Racket installed,
; for the system this runs on:
;
;   racket tools/BUILD.rkt           leaves the folder and its archive in dist/
;   racket tools/BUILD.rkt --check   also unpacks the archive somewhere else and opens
;                                    what is inside, as whoever downloads it does

(require compiler/find-exe
         file/tar
         file/untgz
         file/unzip
         file/zip
         pkg/lib
         racket/cmdline
         racket/file
         racket/runtime-path
         racket/system
         setup/dirs
         (only-in "../info.rkt" [#%info-lookup info-ref]))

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
  (when (eq? OS 'macosx) (name-application (build-path FOLDER (executable-name))))
  (copy-file (build-path ROOT "LICENSE") (build-path FOLDER "LICENSE.txt"))
  (copy-licenses (build-path FOLDER "licenses")))

; Racket leaves its own version and identifier in the application. The
; signature of the executable does not cover this file.
(define (name-application app)
  (define plist (build-path app "Contents" "Info.plist"))
  (define version (info-ref 'version))
  (define text
    (for/fold ([text (file->string plist)])
              ([change `(("CFBundleIdentifier" . "io.github.bafif.racketarra")
                         ("CFBundleVersion" . ,version)
                         ("CFBundleShortVersionString" . ,version))])
      (define entry
        (pregexp (string-append "(<key>" (car change) "</key>\\s*<string>)[^<]*")))
      (unless (regexp-match? entry text) (error 'build "Info.plist has no ~a" (car change)))
      (regexp-replace entry text (lambda (_ start) (string-append start (cdr change))))))
  (display-to-file text plist #:exists 'truncate))

; The program goes with Racket and, on Windows and macOS, with the libraries
; of the packages that only exist for one system.
(define (copy-licenses to)
  (copy-directory/files (build-path ROOT "assets" "licenses") to)
  (define from-racket
    (for/list ([file (in-list (directory-list (find-share-dir) #:build? #t))]
               #:when (regexp-match? #rx"LICENSE[^/\\]*[.]txt$" (path->string file)))
      (define-values (_base name _dir?) (split-path file))
      (copy-file file (build-path to (string-append "racket-" (path->string name))))))
  (when (null? from-racket) (error 'build "the licenses of Racket are missing"))
  (unless (eq? OS 'linux)
    (define packages
      (for/list ([name (in-list (installed-pkg-names #:scope 'installation))]
                 #:when (regexp-match? #rx"^(racket|draw|gui)-.*(win32|macosx)" name))
        (copy-file (build-path (pkg-directory name) "LICENSE.txt")
                   (build-path to (string-append "libraries-" name ".txt")))))
    (when (null? packages) (error 'build "the licenses of the libraries are missing"))))

; The file names carry no version, so that the link to the latest one is stable.
(define file
  (format "~a-~a-~a.~a" NAME
          (case OS [(macosx) "macos"] [else OS])
          (system-type 'arch)
          (if (eq? OS 'linux) "tar.gz" "zip")))

(define (pack)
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

(define (unpack)
  (define archive (path->complete-path (simplify-path (build-path DIST file))))
  ; With a space and an accent, as folders have.
  (define folder (make-temporary-file "Mi música ~a" 'directory))
  (parameterize ([current-directory folder])
    (case OS
      [(linux) (untgz archive)]
      [(macosx) (unless (system* "/usr/bin/ditto" "-x" "-k" archive folder)
                  (error 'build "ditto failed"))]
      [else (unzip archive)]))
  folder)

; Opens the program from another folder and closes it after a while.
(define (check)
  (define unpacked (unpack))
  (define FOLDER (build-path unpacked NAME))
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
  (subprocess-wait process)
  ; Windows takes a moment to let go of the files.
  (with-handlers ([exn:fail:filesystem? void]) (delete-directory/files unpacked))
  (printf "~a opens\n" file))

(module+ main
  (define check? #f)
  (command-line
   #:program "BUILD.rkt"
   #:once-each [("--check") "Open the program to see that it starts" (set! check? #t)])
  (build)
  (pack)
  (when check? (check)))
