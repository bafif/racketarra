#lang racket/base

(require racket/list
         "BASE.rkt"
         "THEORY.rkt"
         "TUNINGS.rkt")

(provide (struct-out voicing)
         find-voicings
         shape-fingering
         MAX_SPAN
         MAX_FINGERS)

; PLAYABILITY
;;;;;;;;;;;;;;

; Frets that the hand covers, from the lowest pressed one to the highest.
(define MAX_SPAN 4)
(define MAX_FINGERS 4)

; Last fret where the hand still is at the nut and open strings come naturally.
(define NUT_REACH 4)

; frets      : one element per string, a fret or 'x
; bass       : pitch class of the lowest note
; inversion? : whether the bass is not the one that the chord name says; never
;              on a re-entrant tuning
; fingers    : fingers needed, a barre counting as one
; barre      : #f or (list fret from-string to-string)
; span       : frets covered by the hand, 0 when every string is open
(struct voicing (frets bass inversion? fingers barre span) #:transparent)

; Inside the search a shape is a vector of integers, where MUTE marks a
; silent string.
(define MUTE -1)

; The widest barre at a fret, as (cons strings-held barre), or #f.
; The finger comes in from the side of the last string, so every string after
; the one where the barre starts has to be pressed there or further up.
; Only the index can lie under other fingers; the rest hold adjacent strings.
(define (widest-barre frets fret index?)
  (let scan ([s (- (vector-length frets) 1)] [held 0] [to #f] [best #f])
    (let ([f (if (< s 0) 0 (vector-ref frets s))])
      (cond
        [(= f fret)
         (let ([held (+ held 1)] [to (or to s)])
           (scan (- s 1) held to
                 (if (and (> held 1) (or (not best) (> held (car best))))
                     (cons held (list fret s to))
                     best)))]
        [(and (< f fret) (not (= f MUTE))) best]
        [index? (scan (- s 1) held to best)]
        [else (scan (- s 1) 0 #f best)]))))

; Strings that another finger than the index has to hold at once to be worth
; laying it flat when there are fingers enough: it does in xx4555.
(define FLAT_FINGER_MIN 3)

; Whether a string before the barre is on its fret too. The barre stopped at
; an open string, so the index would have to be in two places.
(define (split-barre? frets barre)
  (for/or ([f (in-vector frets 0 (second barre))]) (= f (first barre))))

; Fingers that a shape needs and its barre, if any. Up to three pressed
; strings take one finger each, as everybody plays D or A.
(define (vector-fingering frets)
  (let-values ([(total lowest highest) (hand-reach frets)])
    (define (fingers barre) (if barre (- total (car barre) -1) total))
    (if (< total 4)
        (values total #f)
        (let* ([widest (widest-barre frets lowest #t)]
               [index (and widest
                           (or (= lowest highest) (not (split-barre? frets (cdr widest))))
                           widest)]
               ; When the hand is out of fingers any pair of strings under the
               ; same one helps, as in C9 (x32333).
               [least (if (<= (fingers index) MAX_FINGERS) FLAT_FINGER_MIN 2)]
               [barre (for/fold ([best index]) ([fret (in-range (+ lowest 1) (+ highest 1))])
                        (let ([other (widest-barre frets fret #f)])
                          (if (and other
                                   (>= (car other) least)
                                   (< (fingers other) (fingers best)))
                              other
                              best)))])
          (values (fingers barre) (and barre (cdr barre)))))))

; How many strings are pressed, and the lowest and the highest fret among them.
(define (hand-reach frets)
  (for/fold ([total 0] [lowest #f] [highest 0]) ([f (in-vector frets)] #:when (> f 0))
    (values (+ total 1) (if lowest (min lowest f) f) (max highest f))))

; Shapes like 101211 or 103210: two fingers share the lowest fret at both sides
; of an open string, so no barre holds them, and the ones further up have to
; fit in between. Only a thumb over the neck gets there. One finger one fret
; up does fit, as in 200232.
(define (needs-thumb? frets)
  (let-values ([(total lowest highest) (hand-reach frets)])
    (define n (vector-length frets))
    (define (on-lowest? s) (= (vector-ref frets s) lowest))
    (define first-one (and lowest (for/first ([s (in-range n)] #:when (on-lowest? s)) s)))
    (and lowest
         (< lowest highest)
         (let ([last-one (for/last ([s (in-range n)] #:when (on-lowest? s)) s)])
           (and (for/or ([s (in-range first-one last-one)]) (zero? (vector-ref frets s)))
                (or (> (for/sum ([s (in-range first-one last-one)])
                         (max 0 (- (vector-ref frets s) lowest)))
                       1)
                    ; A flat index for two neighbours and another finger beyond.
                    (and (>= total 4)
                         (let ([widest (widest-barre frets lowest #t)])
                           (and widest
                                (split-barre? frets (cdr widest))
                                (for/or ([s (in-range (third widest) (fourth widest))])
                                  (and (on-lowest? s) (on-lowest? (+ s 1)))))))))))))

; The same for any shape, playable or not: values fingers barre.
(define (shape-fingering shape)
  (vector-fingering (for/vector ([fret (in-list shape)]) (if (eq? fret 'x) MUTE fret))))

; SEARCH
;;;;;;;;;

(define (pcs->mask pcs)
  (for/fold ([mask 0]) ([pc (in-list pcs)]) (bitwise-ior mask (arithmetic-shift 1 pc))))

; The perfect fifth is the only note that a chord can lose, and only when the
; instrument has not enough strings for all of them.
(define (required-mask ch strings)
  (let* ([pcs   (chord-pcs ch)]
         [fifth (modulo (+ (chord-root ch) 7) 12)])
    (pcs->mask (if (and (< strings (length pcs))
                        (memv 7 (chord-intervals (chord-quality ch)))
                        (not (eqv? fifth (chord-bass ch))))
                   (remv fifth pcs)
                   pcs))))

; Every playable shape. The hand is placed at each fret in turn; a shape
; belongs to the position of its lowest pressed fret, so none comes out twice.
(define (playable-voicings ch tuning pins max-fret)
  (let* ([n        (length tuning)]
         [opens    (list->vector tuning)]
         [pins     (list->vector pins)]
         [allowed  (pcs->mask (chord-pcs ch))]
         [required (required-mask ch n)]
         [root     (chord-root ch)]
         [asked    (chord-bass ch)]
         [foreign  (and asked (not (chord-tone? asked ch)) asked)]
         ; On a ukulele the lowest note is nearly always the same open string,
         ; and nobody calls its everyday chords inversions.
         [re-entrant? (re-entrant-tuning? tuning)]
         [frets    (make-vector n MUTE)]
         [found    '()])

    (define (mutable? s) (memq (vector-ref pins s) '(#f x)))

    ; Whether strings s, s+1 ... can all stay silent.
    (define mutable-from
      (for/vector ([s (in-range (+ n 1))])
        (for/and ([t (in-range s n)]) (mutable? t))))

    (define (usable? s fret)
      (let ([pin (vector-ref pins s)])
        (and (or (not pin) (eqv? pin fret))
             (bitwise-bit-set? allowed (modulo (+ (vector-ref opens s) fret) 12)))))

    ; A bass note from outside the chord belongs in the bass and nowhere else,
    ; unless a pin asks for it: C/D with another D on top is a Cadd9/D.
    (define (foreign-doubled? lowest)
      (for/or ([fret (in-vector frets)] [open (in-vector opens)] [pin (in-vector pins)])
        (and (>= fret 0)
             (not pin)
             (> (+ open fret) lowest)
             (= foreign (modulo (+ open fret) 12)))))

    (define (keep! position lowest highest-fret)
      (let ([bass (modulo lowest 12)])
        (when (and (or (not asked) (= bass asked))
                   (not (and foreign (foreign-doubled? lowest))))
          (let-values ([(fingers barre) (vector-fingering frets)])
            (when (and (<= fingers MAX_FINGERS) (not (needs-thumb? frets)))
              (set! found
                    (cons (voicing (for/list ([fret (in-vector frets)])
                                     (if (= fret MUTE) 'x fret))
                                   bass
                                   (and (not asked) (not re-entrant?) (not (= bass root)))
                                   fingers
                                   barre
                                   (if (zero? position) 0 (- highest-fret position -1)))
                          found)))))))

    (for ([position (in-range 0 (+ max-fret 1))])
      (define options
        (for/vector ([s (in-range n)])
          (append (if (usable? s 0) '(0) '())
                  (if (zero? position)
                      '()
                      (for/list ([fret (in-range position (min (+ position MAX_SPAN) (+ max-fret 1)))]
                                 #:when (usable? s fret))
                        fret)))))
      ; `above`, `run` and `longest` count the strings pressed beyond the
      ; position: all of them, those adjacent on the same fret, and the most
      ; of these so far. At best one finger holds the longest run and each of
      ; the others needs its own, which cuts hopeless branches early.
      (define (extend s mask lowest highest-fret above run longest)
        (for ([fret (in-list (vector-ref options s))])
          (let* ([midi    (+ (vector-ref opens s) fret)]
                 [mask    (bitwise-ior mask (arithmetic-shift 1 (modulo midi 12)))]
                 [lowest  (min lowest midi)]
                 [above?  (> fret position)]
                 [highest-fret (max highest-fret fret)]
                 [above   (if above? (+ above 1) above)]
                 [run     (cond [(not above?) 0]
                                [(and (> s 0) (= (vector-ref frets (- s 1)) fret)) (+ run 1)]
                                [else 1])]
                 [longest (max longest run)])
            (when (<= (+ (- above longest) (if (zero? above) 0 1)) MAX_FINGERS)
              (vector-set! frets s fret)
              (when (and (= required (bitwise-and mask required))
                         (vector-ref mutable-from (+ s 1))
                         (for/or ([f (in-vector frets)]) (= f position)))
                (keep! position lowest highest-fret))
              (when (< (+ s 1) n)
                (extend (+ s 1) mask lowest highest-fret above run longest))
              (vector-set! frets s MUTE)))))
      (for ([start (in-range n)]
            #:break (not (for/and ([s (in-range start)]) (mutable? s))))
        (extend start 0 1000 0 0 0 0)))
    found))

(define (chord-tone? pc ch)
  (memv (modulo (- pc (chord-root ch)) 12)
        (map (lambda (i) (modulo i 12)) (chord-intervals (chord-quality ch)))))

; Leaves out the shapes that are a piece of a bigger one with the same bass
; and are not easier than it: x3201x adds nothing to x32010, but xx3211 is
; what many people play instead of 133211, and nobody would trade xx0232 for
; x50232, which needs a barre. 355xxx stays next to 3550xx, because a shape
; without open strings is the one that moves along the neck. The shape in
; `keep` stays in any case.
(define (drop-fragments voicings keep)
  (define (adds-nothing? piece v)
    (let ([added (- (muted-count (voicing-frets piece)) (muted-count (voicing-frets v)))]
          [opens (- (open-count (voicing-frets v)) (open-count (voicing-frets piece)))])
      (and (<= (voicing-fingers v) (voicing-fingers piece))
           (or (not (voicing-barre v))
               (voicing-barre piece)
               ; Four fingers are not easier than four with a barre, unless
               ; the barre is there for a single string: x3424x and x34242.
               (and (= (voicing-fingers piece) MAX_FINGERS) (> (- added opens) 1)))
           (not (and (= opens added) (zero? (open-count (voicing-frets piece)))))
           (not (equal? (voicing-frets piece) keep)))))
  ; Shapes are packed into integers, five bits per string and all of them set
  ; for a silent one, so that cutting a piece is a single `bitwise-ior`.
  (define (pack v)
    (for/fold ([code (+ 1 (voicing-bass v))]) ([fret (in-list (voicing-frets v))])
      (+ (* code 32) (if (eq? fret 'x) 31 fret))))
  (define shapes (make-hasheqv))
  (define dropped (make-hasheqv))
  (for ([v (in-list voicings)]) (hash-set! shapes (pack v) v))
  (for ([(code v) (in-hash shapes)])
    (let* ([frets (voicing-frets v)]
           [n     (length frets)]
           [start (index-where frets integer?)]
           [end   (- n 1 (index-where (reverse frets) integer?))]
           [bits  (lambda (strings) (- (arithmetic-shift 1 (* 5 strings)) 1))])
      (for* ([from (in-range start (+ end 1))]
             [to   (in-range from (+ end 1))]
             #:unless (and (= from start) (= to end)))
        (let* ([head  (- (bits n) (bits (- n from)))] ; strings before the piece
               [tail  (bits (- n to 1))]              ; strings after it
               [piece-code (bitwise-ior code head tail)]
               [piece (hash-ref shapes piece-code #f)])
          (when (and piece (adds-nothing? piece v))
            (hash-set! dropped piece-code #t))))))
  (for/list ([v (in-list voicings)]
             #:unless (hash-ref dropped (pack v) #f))
    v))

; Open strings ringing under a hand far up the neck have the right notes, but
; there are hundreds of those shapes and hardly anybody plays them. They are
; listed only for whoever asks for an open string.
(define (drop-far-opens voicings pins keep)
  (define (far-open? v)
    (let ([frets (voicing-frets v)])
      (and (memv 0 frets)
           (> (apply max (filter integer? frets)) NUT_REACH)
           (not (equal? frets keep)))))
  (if (memv 0 pins) voicings (filter-not far-open? voicings)))

; ORDER
;;;;;;;;

(define (lowest-pressed frets)
  (for/fold ([lowest 0]) ([fret (in-list frets)]
                          #:when (and (integer? fret) (> fret 0)))
    (if (zero? lowest) fret (min lowest fret))))

(define (muted-count frets) (count (lambda (fret) (eq? fret 'x)) frets))
(define (open-count frets) (count (lambda (fret) (eqv? fret 0)) frets))

; Sorting keys are lists of numbers compared from left to right.
(define (key<? a b)
  (cond
    [(or (null? a) (null? b)) #f]
    [(= (car a) (car b)) (key<? (cdr a) (cdr b))]
    [else (< (car a) (car b))]))

(define (tie-break frets)
  (map (lambda (fret) (if (eq? fret 'x) 100 fret)) frets))

; Three open strings and silence are not a place of the hand: they go after
; the first ones, so that a ukulele shows its C with four strings.
(define (place frets)
  (let ([lowest (lowest-pressed frets)])
    (if (and (zero? lowest) (< (open-count frets) 4)) MAX_SPAN lowest)))

; Whether the last strings, the ones that carry the tune, are silent. With
; four strings or fewer every one of them counts.
(define (cut-short? frets)
  (or (eq? (last frets) 'x)
      (and (<= (length frets) 4) (memq 'x frets) #t)))

; Fewer than four strings are half a chord.
(define (thin? frets) (< (- (length frets) (muted-count frets)) 4))

; From the nut upwards; at the same place the full shapes that reach the last
; string go first, then the most compact, the fullest, the one with fewer
; fingers and the widest barre.
(define (position-key v)
  (let* ([frets  (voicing-frets v)]
         [lowest (lowest-pressed frets)])
    (list* (place frets)
           (if (or (cut-short? frets) (thin? frets)) 1 0)
           (+ lowest (voicing-span v))
           (muted-count frets)
           (voicing-fingers v)
           (- (barre-width v))
           (tie-break frets))))

; Power chords are the other way round: three low strings, and as few of them
; open as possible. The ones on the high strings go at the end.
(define (power-key v)
  (let* ([frets  (voicing-frets v)]
         [bass   (index-where frets integer?)])
    (list* (if (>= (* 2 bass) (length frets)) 1 0)
           (place frets)
           (if (= (voicing-span v) MAX_SPAN) 1 0)
           bass
           (open-count frets)
           (abs (- (length frets) (muted-count frets) 3))
           (tie-break frets))))

(define (barre-width v)
  (let ([barre (voicing-barre v)])
    (if barre (- (third barre) (second barre) -1) 0)))

; Effort of the hand, in points that only mean something next to each other:
; they were settled by looking at which shape comes first for the chords of
; any songbook (see the tests).
(define FINGER_COST 4)
(define LAST_FINGER_COST 9)   ; the fourth one leaves none to spare
(define STRETCH_COSTS (hash 3 7 4 22)) ; by span
(define BARRE_COST 6)
(define FLAT_FINGER_COST 9)   ; a barre above the index
(define FRET_COST 1)          ; each fret away from the nut
(define FAR_FRET_COST 10)     ; more for each one past the first position
(define FIRST_POSITION 3)
(define OPEN_COST -1)         ; an open string is a gift near the nut
(define FAR_OPEN_COST 10)     ; and hard to hit cleanly with the hand up the neck
(define MUTE_COST 6)
(define CUT_SHORT_COST 25)
(define THIN_COST 25)

(define (ease-key v)
  (let* ([frets   (voicing-frets v)]
         [fingers (voicing-fingers v)]
         [barre   (voicing-barre v)]
         [lowest  (lowest-pressed frets)]
         [highest (apply max 0 (filter integer? frets))])
    (cons (+ (* FINGER_COST fingers)
             (if (= fingers MAX_FINGERS) LAST_FINGER_COST 0)
             (hash-ref STRETCH_COSTS (voicing-span v) 0)
             (if barre BARRE_COST 0)
             (if (and barre (> (first barre) lowest)) FLAT_FINGER_COST 0)
             (* FRET_COST lowest)
             (* FAR_FRET_COST (max 0 (- lowest FIRST_POSITION)))
             (* (if (> highest NUT_REACH) FAR_OPEN_COST OPEN_COST) (open-count frets))
             (* MUTE_COST (muted-count frets))
             (if (cut-short? frets) CUT_SHORT_COST 0)
             (if (thin? frets) THIN_COST 0))
          (position-key v))))

; From the nut upwards, but the list does not start with a hand wide open when
; there is a comfortable shape not much further up: G#m is 466444 and then
; 421444.
(define NOT_MUCH_FURTHER 5)
(define (comfortable-first sorted)
  (define (wide? v) (= (voicing-span v) MAX_SPAN))
  (define (comfortable? v)
    (let ([frets (voicing-frets v)])
      (not (or (wide? v) (cut-short? frets) (thin? frets)))))
  (define (place-of v) (place (voicing-frets v)))
  (define nearest (and (pair? sorted) (wide? (car sorted)) (findf comfortable? sorted)))
  (if (and nearest (<= (- (place-of nearest) (place-of (car sorted))) NOT_MUCH_FURTHER))
      (cons nearest (remq nearest sorted))
      sorted))

; On the short neck of a ukulele four frets are not a stretch: Db is 1114.
(define (sort-voicings voicings order power? short-neck?)
  (let*-values ([(key) (cond [power? power-key] [(eq? order 'ease) ease-key] [else position-key])]
                [(sorted) (sort voicings key<? #:key key #:cache-keys? #t)]
                [(inverted rooted) (partition voicing-inversion? sorted)]
                [(arrange) (if (or power? short-neck? (eq? order 'ease)) values comfortable-first)])
    (append (arrange rooted) (arrange inverted))))

; Moving through the interface asks for the same list again and again.
(define CACHE_LIMIT 64)
(define cache (make-hash))

; Every way of playing the chord that respects the pins, one element per
; string: a fret, 'x for a silent string or #f for a free one. The shape in
; `keep`, if it can be played, is in the list even when a bigger one has it.
(define (find-voicings ch tuning
                       #:pins [pins #f]
                       #:max-fret [max-fret NECK_FRETS]
                       #:inversions? [inversions? #t]
                       #:order [order 'position]
                       #:keep [keep #f])
  (let ([pins (or pins (map (lambda (open) #f) tuning))])
    (unless (= (length pins) (length tuning))
      (raise-arguments-error 'find-voicings "there must be one pin per string"
                             "pins" pins "tuning" tuning))
    (hash-ref cache (list ch tuning pins max-fret inversions? order keep)
              (lambda ()
                (let* ([all    (playable-voicings ch tuning pins max-fret)]
                       [near   (drop-far-opens all pins keep)]
                       [wanted (if inversions? near (filter-not voicing-inversion? near))]
                       [result (sort-voicings (drop-fragments wanted keep) order
                                              (eq? (chord-quality ch) '|5|)
                                              (re-entrant-tuning? tuning))])
                  (when (>= (hash-count cache) CACHE_LIMIT) (hash-clear! cache))
                  (hash-set! cache (list ch tuning pins max-fret inversions? order keep) result)
                  result)))))
