#lang racket/base
;; Plays notes with recorded guitar samples. The notes are mixed here into a
;; temporary WAV file and the sound itself is left to a player of the system,
;; so no audio library is needed.
(require (for-syntax racket/base)
         racket/file
         racket/flonum
         racket/list
         racket/runtime-path
         ffi/unsafe)

(provide play-midis stop-audio audio-available? mix-midis)

(define-runtime-path SAMPLES_DIR (build-path 'up 'up "assets" "samples"))

(define SAMPLE_RATE 44100)
(define WAV_HEADER_SIZE 44)
;; One note alone stays well below full scale: a chord needs the room.
(define NOTE_GAIN 0.6)
(define PEAK_LIMIT 0.97)
;; A player failing sooner than this did not get to sound: try the next one.
(define PLAYER_FAILURE_MS 1500)

;; ---------------------------------------------------------------------------
;; Samples

;; Sample file names carry their MIDI number: guitar-40.wav
(define sample-paths ; sorted list of (cons midi path)
  (let ([found #f])
    (lambda ()
      (unless found
        (set! found
              (sort
               (for*/list ([name (if (directory-exists? SAMPLES_DIR)
                                     (directory-list SAMPLES_DIR)
                                     '())]
                           [m (in-value (regexp-match #rx"^guitar-([0-9]+)[.]wav$"
                                                      (path->string name)))]
                           #:when m)
                 (cons (string->number (cadr m)) (build-path SAMPLES_DIR name)))
               < #:key car)))
      found)))

;; bytes -> flvector; expects 16-bit mono at SAMPLE_RATE, as all samples are.
(define (decode-wav bs)
  (define-values (start size)
    (let loop ([at 12])
      (define size (integer-bytes->integer bs #f #f (+ at 4) (+ at 8)))
      (if (equal? (subbytes bs at (+ at 4)) #"data")
          (values (+ at 8) (min size (- (bytes-length bs) at 8)))
          (loop (+ at 8 size (modulo size 2))))))
  (define n (quotient size 2))
  (define out (make-flvector n))
  (for ([i (in-range n)])
    (define at (+ start (* 2 i)))
    (flvector-set! out i (fl/ (->fl (integer-bytes->integer bs #t #f at (+ at 2)))
                              32768.0)))
  out)

(define decoded (make-hasheqv)) ; midi -> flvector
(define (sample-data midi path)
  (or (hash-ref decoded midi #f)
      (let ([data (decode-wav (file->bytes path))])
        (hash-set! decoded midi data)
        data)))

;; ---------------------------------------------------------------------------
;; Mixing

(define (playback-ratio midi sample-midi)
  (flexpt 2.0 (fl/ (->fl (- midi sample-midi)) 12.0)))

;; Frames a sample lasts at this speed. The interpolation reads one frame
;; before and two after each position.
(define (resampled-length data ratio)
  (max 0 (sub1 (fl->exact-integer (flfloor (fl/ (->fl (- (flvector-length data) 3)) ratio))))))

;; Adds the sample to `out` from frame `offset`, read at `ratio` speed with
;; cubic (Catmull-Rom) interpolation.
(define (add-note! out offset data ratio)
  (for ([i (in-range (resampled-length data ratio))])
    (define position (fl+ 1.0 (fl* (->fl i) ratio)))
    (define base (flfloor position))
    (define t (fl- position base))
    (define k (fl->exact-integer base))
    (define a (flvector-ref data (- k 1)))
    (define b (flvector-ref data k))
    (define c (flvector-ref data (+ k 1)))
    (define d (flvector-ref data (+ k 2)))
    (define value
      (fl+ b (fl* (fl* 0.5 t)
                  (fl+ (fl- c a)
                       (fl* t (fl+ (fl+ (fl- (fl* 2.0 a) (fl* 5.0 b))
                                        (fl- (fl* 4.0 c) d))
                                   (fl* t (fl+ (fl* 3.0 (fl- b c)) (fl- d a)))))))))
    (define at (+ offset i))
    (flvector-set! out at (fl+ (flvector-ref out at) value))))

(define (midi-note? v) (and (exact-integer? v) (<= 0 v 127)))

;; WAV file, as bytes, with the notes strummed from low to high. A mix that
;; would clip is lowered as a whole, before the volume (0 to 1) is applied.
(define (mix-midis midis #:strum-ms [strum-ms 35] #:volume [volume 0.8])
  (unless (and (list? midis) (andmap midi-note? midis))
    (raise-argument-error 'mix-midis "list of MIDI numbers" midis))
  (define samples (sample-paths))
  (when (null? samples)
    (error 'mix-midis "the guitar samples are missing"))
  (define step (* (max 0 strum-ms) SAMPLE_RATE 1/1000))
  (define notes ; list of (list offset data ratio)
    (for/list ([midi (sort midis <)] [i (in-naturals)])
      (define nearest (argmin (lambda (s) (abs (- midi (car s)))) samples))
      (list (inexact->exact (round (* i step)))
            (sample-data (car nearest) (cdr nearest))
            (playback-ratio midi (car nearest)))))
  (define frames
    (for/fold ([longest 0]) ([note notes])
      (max longest (+ (car note) (resampled-length (cadr note) (caddr note))))))
  (define mix (make-flvector frames))
  (for ([note notes]) (add-note! mix (car note) (cadr note) (caddr note)))
  (define peak
    (for/fold ([peak 0.0]) ([v (in-flvector mix)]) (flmax peak (flabs v))))
  (define gain
    (fl* (real->double-flonum (max 0 (min 1 volume)))
         (if (fl> (fl* peak NOTE_GAIN) PEAK_LIMIT) (fl/ PEAK_LIMIT peak) NOTE_GAIN)))
  (encode-wav mix gain))

(define (encode-wav mix gain)
  (define size (* 2 (flvector-length mix)))
  (define bs (make-bytes (+ WAV_HEADER_SIZE size)))
  (define (put-number! n width at) (integer->integer-bytes n width #f #f bs at))
  (bytes-copy! bs 0 #"RIFF")
  (put-number! (+ size WAV_HEADER_SIZE -8) 4 4)
  (bytes-copy! bs 8 #"WAVEfmt ")
  (put-number! 16 4 16)                ; size of the format block
  (put-number! 1 2 20)                 ; PCM
  (put-number! 1 2 22)                 ; mono
  (put-number! SAMPLE_RATE 4 24)
  (put-number! (* 2 SAMPLE_RATE) 4 28) ; bytes per second
  (put-number! 2 2 32)                 ; bytes per frame
  (put-number! 16 2 34)                ; bits per sample
  (bytes-copy! bs 36 #"data")
  (put-number! size 4 40)
  (define scale (fl* gain 32767.0))
  (for ([v (in-flvector mix)] [at (in-range WAV_HEADER_SIZE (bytes-length bs) 2)])
    (integer->integer-bytes (fl->exact-integer (flround (fl* v scale))) 2 #t #f bs at))
  bs)

;; ---------------------------------------------------------------------------
;; Players: each one is a command and its arguments, before the file name

(define UNIX_PLAYERS
  '(("pw-play") ("paplay") ("aplay" "-q")
    ("ffplay" "-nodisp" "-autoexit" "-loglevel" "quiet")))
(define MAC_PLAYERS '(("afplay")))

;; Installed players, as lists that start with the full path of the command.
(define (installed-players)
  (for*/list ([player (case (system-type 'os)
                        [(macosx) MAC_PLAYERS]
                        [(unix) UNIX_PLAYERS]
                        [else '()])]
              [path (in-value (find-executable-path (car player)))]
              #:when path)
    (cons path (cdr player))))

(define windows? (eq? (system-type 'os) 'windows))
(define SND_ASYNC #x1)
(define SND_NODEFAULT #x2)
(define SND_FILENAME #x20000)

;; Loaded on first use, and only on Windows: pointer flags -> boolean, or #f
(define play-sound
  (let ([loaded 'not-yet])
    (lambda ()
      (when (eq? loaded 'not-yet)
        (set! loaded
              (and windows?
                   (with-handlers ([exn:fail? (lambda (e) #f)])
                     (define call
                       (get-ffi-obj "PlaySoundW" (ffi-lib "winmm")
                                    (_fun #:abi (if (= (system-type 'word) 32) 'stdcall 'default)
                                          _pointer _pointer _uint32 -> _int)))
                     (lambda (name flags) (not (zero? (call name #f flags))))))))
      loaded)))

;; Outside the garbage collected memory, because Windows reads the name while
;; other threads run.
(define (path->wide-pointer path)
  (define converter (bytes-open-converter "platform-UTF-8" "platform-UTF-16"))
  (define-values (wide used status)
    (bytes-convert converter (string->bytes/utf-8 (path->string path))))
  (bytes-close-converter converter)
  (define size (bytes-length wide))
  (define pointer (malloc 'raw (+ size 2)))
  (memcpy pointer (bytes-append wide (bytes 0 0)) (+ size 2))
  pointer)

;; ---------------------------------------------------------------------------
;; Playing

;; One call of play-midis. `silence` stops what this job, and only this job,
;; has sounding; #f when nothing is.
(struct job ([cancelled? #:mutable] [silence #:mutable] [file #:mutable] done))

(define lock (make-semaphore 1)) ; guards the two below and every job's fields
(define current-job #f)
(define jobs '())                ; every job whose file may still exist

(define-syntax-rule (with-lock body ...)
  (call-with-semaphore lock (lambda () body ...)))
(define-syntax-rule (quietly body ...)
  (with-handlers ([exn:fail? (lambda (e) (log-debug "racketarra audio: ~a" (exn-message e)) #f)])
    body ...))

;; Call it with the lock held.
(define (cancel-current!)
  (when current-job
    (set-job-cancelled?! current-job #t)
    (when (job-silence current-job) (quietly ((job-silence current-job))))
    (semaphore-post (job-done current-job))
    (set! current-job #f)))

(define (stop-audio)
  (with-lock (cancel-current!)))

(define (audio-available?)
  (and (pair? (sample-paths))
       (or (and (play-sound) #t) (pair? (installed-players)))))

;; Closing the program in the middle of a chord must leave neither the sound
;; nor the file behind.
(define exit-hook #f)
(define (ensure-exit-hook!)
  (unless exit-hook
    (set! exit-hook
          (plumber-add-flush! (current-plumber)
                              (lambda (handle)
                                (with-lock
                                  (cancel-current!)
                                  (for-each delete-job-file! jobs)))))))

(define (delete-job-file! j)
  (define file (job-file j))
  (when (and file (file-exists? file)) (quietly (delete-file file))))

;; Returns at once: mixing and playing happen in their own thread, which
;; shares the processor with the interface.
(define (play-midis midis #:strum-ms [strum-ms 35] #:volume [volume 0.8])
  (define j (job #f #f #f (make-semaphore 0)))
  (with-lock
    (cancel-current!)
    (unless (null? midis)
      (ensure-exit-hook!)
      (set! current-job j)
      (set! jobs (cons j jobs))))
  (unless (null? midis)
    (thread
     (lambda ()
       (quietly (run-job j midis strum-ms volume))
       (finish-job! j))))
  (void))

(define (run-job j midis strum-ms volume)
  (when (audio-available?)
    (define wav (mix-midis midis #:strum-ms strum-ms #:volume volume))
    (define file
      (with-lock
        (and (not (job-cancelled? j))
             (let ([file (make-temporary-file "racketarra-~a.wav")])
               (set-job-file! j file)
               file))))
    (when file
      (call-with-output-file file #:exists 'must-truncate
        (lambda (out) (write-bytes wav out)))
      (if windows?
          (play-on-windows j file (bytes-length wav))
          (for/or ([player (installed-players)])
            (or (job-cancelled? j) (play-with j player file)))))))

(define (finish-job! j)
  ;; Windows can hold the file for a moment after the sound stops.
  (let loop ([tries 10])
    (delete-job-file! j)
    (when (and (job-file j) (file-exists? (job-file j)) (positive? tries))
      (sleep 0.1)
      (loop (sub1 tries))))
  (with-lock
    (set! jobs (remq j jobs))
    (when (eq? current-job j) (set! current-job #f))))

;; Waits for the player to end; #f when it could not play the file.
(define (play-with j player file)
  (define started (current-inexact-milliseconds))
  (define process
    (with-lock
      (and (not (job-cancelled? j))
           (let ([p (quietly (start-player player file))])
             (when p (set-job-silence! j (lambda () (subprocess-kill p #t))))
             p))))
  (and process
       (begin
         (sync process)
         (with-lock (set-job-silence! j #f))
         (or (zero? (subprocess-status process))
             (> (- (current-inexact-milliseconds) started) PLAYER_FAILURE_MS)))))

;; The player gets the null device instead of pipes nobody would read.
(define (start-player player file)
  (define in (open-input-file "/dev/null"))
  (define out (open-output-file "/dev/null" #:exists 'append))
  (define-values (process no-out no-in no-err)
    (apply subprocess out in out (car player) (append (cdr player) (list file))))
  (close-input-port in)
  (close-output-port out)
  process)

(define (play-on-windows j file size)
  (define play (play-sound))
  (define name (path->wide-pointer (path->complete-path file)))
  (define playing?
    (with-lock
      (and (not (job-cancelled? j))
           (play name (bitwise-ior SND_ASYNC SND_NODEFAULT SND_FILENAME))
           (begin (set-job-silence! j (lambda () (play #f 0))) #t))))
  (when playing?
    ;; Windows does not tell when the sound ends, but its length is known.
    (sync/timeout (+ 0.5 (/ size 2.0 SAMPLE_RATE)) (job-done j))
    (with-lock (set-job-silence! j #f)))
  (free name))
