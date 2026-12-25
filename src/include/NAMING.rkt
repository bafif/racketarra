#lang racket/base

(require racket/list
         "BASE.rkt"
         "THEORY.rkt"
         "TUNINGS.rkt")

(provide (struct-out naming)
         identify-shape
         shape-midis
         suggest-with-note)

; chord     : a possible name for what sounds
; no-fifth? : whether the chord lacks its perfect fifth
(struct naming (chord no-fifth?) #:transparent)

; MIDI numbers that sound, from low to high.
(define (shape-midis shape tuning)
  (sort (for/list ([fret (in-list shape)]
                   [open (in-list tuning)]
                   #:unless (eq? fret 'x))
          (+ open fret))
        <))

(define (quality-pcs root quality)
  (sort (chord-pcs (chord root quality #f)) <))

; Chords over the given bass whose notes, as changed by `transform`, are
; exactly `pcs`. The one with its root in the bass goes first; the others
; follow the order of the chord table.
(define (matching-chords pcs bass qualities [transform (lambda (root notes) notes)])
  (let ([found (for*/list ([quality (in-list qualities)]
                           [step (in-range 12)]
                           [root (in-value (modulo (+ bass step) 12))]
                           #:when (equal? pcs (transform root (quality-pcs root quality))))
                 (chord root quality bass))])
    (let-values ([(rooted others) (partition (lambda (ch) (not (chord-bass ch))) found)])
      (append rooted others))))

(define (without-fifth root notes)
  (remv (modulo (+ root 7) 12) notes))

; Suspended chords and power chords are nothing without their fifth.
(define NO_FIFTH_QUALITIES
  (for/list ([quality (in-list QUALITIES)]
             #:when (and (memv 7 (chord-intervals quality))
                         (not (memq quality '(sus2 sus4 |5|)))))
    quality))

(define FULL_QUALITIES (remq '|5| QUALITIES))

; Every name of a shape, best first. Two strings are an interval, not a chord.
; On a re-entrant tuning a note of the chord in the bass is not worth telling:
; to a ukulele player 2010 is F and not F/C.
(define (identify-shape shape tuning)
  (let ([midis (shape-midis shape tuning)])
    (if (< (length midis) 3)
        '()
        (let* ([bass  (modulo (first midis) 12)]
               [pcs   (sort (remove-duplicates (map (lambda (m) (modulo m 12)) midis)) <)]
               [upper (remv bass pcs)]
               [plain (if (re-entrant-tuning? tuning)
                          (lambda (ch) (chord (chord-root ch) (chord-quality ch) #f))
                          values)]
               [names (lambda (chords no-fifth?)
                        (map (lambda (ch) (naming ch no-fifth?)) chords))]
               [first-found (lambda attempts
                              (or (for/first ([attempt (in-list attempts)]
                                              #:unless (null? attempt))
                                    attempt)
                                  '()))])
          (first-found
           (names (map plain (matching-chords pcs bass QUALITIES)) #f)
           (names (matching-chords upper bass FULL_QUALITIES) #f)
           (names (map plain (matching-chords pcs bass NO_FIFTH_QUALITIES without-fifth)) #t)
           ; A power chord over another bass goes last: C, E and B are a Cmaj7
           ; without its fifth before they are an E5/C.
           (names (matching-chords upper bass '(|5|)) #f))))))

; The chord on the same root that includes the note and changes the least:
; the fewest notes lost from the original plus notes nobody asked for. #f when
; every chord loses more than one: that would be another chord, not this one
; with a note on top.
(define (suggest-with-note ch pc)
  (let* ([root (chord-root ch)]
         [pc   (modulo pc 12)]
         [own  (chord-pcs (chord root (chord-quality ch) #f))]
         [lost (lambda (quality)
                 (let ([notes (quality-pcs root quality)])
                   (count (lambda (n) (not (memv n notes))) own)))]
         [cost (lambda (quality)
                 (let ([notes (quality-pcs root quality)])
                   (+ (lost quality)
                      (count (lambda (n) (not (or (= n pc) (memv n own)))) notes))))]
         [options (filter (lambda (quality)
                            (and (memv pc (quality-pcs root quality)) (<= (lost quality) 1)))
                          QUALITIES)])
    (cond
      [(memv pc (chord-pcs ch)) ch]
      [(null? options) #f]
      [else
       (let* ([quality (argmin cost options)]
              [bass    (chord-bass ch)])
         ; An inversion over a note that the new chord lost makes no sense.
         (chord root quality
                (and bass
                     (or (not (memv bass own)) (memv bass (quality-pcs root quality)))
                     bass)))])))
