#lang racket/base

(provide NECK_FRETS
         (struct-out chord))

; COMMON CONSTANTS
;;;;;;;;;;;;;;;;;;;;

; Number of frets on the neck, not counting the open string.
(define NECK_FRETS 24)

; COMMON STRUCTURES
;;;;;;;;;;;;;;;;;;;;;

; Pitch classes are integers from 0 to 11, with C = 0.
; root    : pitch class
; quality : one of the symbols in QUALITIES (THEORY.rkt)
; bass    : pitch class, or #f when the root is the lowest note
; The guard reduces every value to its canonical form, so C/C and C are equal.
(struct chord (root quality bass)
  #:transparent
  #:guard (lambda (root quality bass name)
            (let* ([root (modulo root 12)]
                   [bass (and bass (modulo bass 12))])
              (values root quality (and bass (not (= bass root)) bass)))))
