#lang info

(define collection "racketarra")
(define pkg-desc "Guitar chords: find their voicings, name them and save them in sequences")
(define version "1.0")
(define license 'GPL-3.0-or-later)

(define deps '("base" "draw-lib" "gui-lib"))
(define build-deps '("rackunit-lib"))

; Installed as a package, it can be opened by its name.
(define gracket-launcher-names '("racketarra"))
(define gracket-launcher-libraries '("src/MAIN.rkt"))
