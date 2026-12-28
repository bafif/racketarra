#lang racket/base

(provide LANGUAGES
         TEXTS
         current-language
         set-language!
         tr
         tr-option)

; Every text of the interface: (key Spanish English). Each ~a is filled with
; an argument of tr, so both languages must have them in the same order.
; Names of notes and chords are not here: they depend on the notation.
(define TEXTS
  '(; WINDOW AND MENUS
    (app-name "racketarra" "racketarra")
    (window-title "~a — racketarra" "~a — racketarra")
    (window-title-dirty "~a (sin guardar) — racketarra" "~a (unsaved) — racketarra")
    (untitled "Sin título" "Untitled")

    (menu-file "Archivo" "File")
    (menu-new "Nueva" "New")
    (menu-open "Abrir…" "Open…")
    (menu-save "Guardar" "Save")
    (menu-save-as "Guardar como…" "Save as…")
    (menu-quit "Salir" "Quit")
    (menu-chord "Acorde" "Chord")
    (menu-search "Buscar un acorde" "Search for a chord")
    (menu-sequence "Secuencia" "Sequence")
    (menu-settings "Ajustes…" "Settings…")
    (menu-help "Ayuda" "Help")
    (menu-how-to "Cómo se usa" "How to use it")
    (menu-about "Acerca de racketarra" "About racketarra")

    ; SEARCH
    (search-placeholder "Am, lam, F#m7, Do/Sol…" "Am, F#m7, Bb, C/G…")
    (search-unknown "No entiendo «~a». Probá con Am, lam, F#m7 o Do/Sol."
                    "I don't understand “~a”. Try Am, F#m7, Bb or C/G.")

    ; HELP LINE
    (help-build "Hacé clic en el mástil para armar una posición."
                "Click on the neck to build a shape.")
    (help-pin "Hacé clic para fijar un dedo." "Click to pin a finger.")
    (help-pinned "Hacé clic de nuevo en una cuerda fijada para soltarla."
                 "Click a pinned string again to release it.")
    (help-grid "Hacé clic en un diagrama para verlo en el mástil."
               "Click a diagram to see it on the neck.")
    (help-escape "Escape borra el buscador." "Escape clears the search.")
    (help-nut "Clic en la cejuela: cuerda al aire. Clic en la X: cuerda muda."
              "Click the nut for an open string, the X for a muted one.")

    ; VARIANTS
    (variant-count "~a de ~a" "~a of ~a")
    (variant-previous "Anterior" "Previous")
    (variant-next "Siguiente" "Next")
    (variant-first "Primera" "First")
    (variant-last "Última" "Last")
    (variants-none "No hay variantes de ~a que se puedan tocar en esta afinación."
                   "There are no playable variants of ~a in this tuning.")
    (variants-none-pinned "Ninguna variante de ~a respeta las cuerdas fijadas. Soltá alguna."
                          "No variant of ~a fits the pinned strings. Release one of them.")
    (inversion "inversión" "inversion")
    (release-all "Soltar todo" "Release all")
    (clear-neck "Limpiar el mástil" "Clear the neck")
    (sounds-as "suena ~a" "sounds as ~a")
    (capo-label "Capo ~a" "Capo ~a")
    (of-the-song "de la canción" "from the song")

    ; A PINNED NOTE THAT IS NOT IN THE CHORD
    (foreign-note "~a no es una nota de ~a (~a)." "~a is not a note of ~a (~a).")
    ; The name of the chord goes after this one, as a link.
    (foreign-suggestion "Con ~a sería" "With ~a it would be")

    ; NAME OF THE SHAPE
    (shape-empty "Marcá una posición" "Mark a position")
    (shape-nameless "sin nombre" "no name")
    (shape-no-fifth "sin 5ª" "no 5th")
    (shape-also "también:" "also:")
    (shape-notes "Notas: ~a" "Notes: ~a")
    (shape-use-name "Buscar ~a" "Search for ~a")

    (preview-empty "Acá se ve el diagrama de la posición elegida."
                   "The diagram of the chosen shape shows up here.")

    ; COLOURS
    (root-letter "T" "R")
    (role-root "Tónica" "Root")
    (role-third "Tercera" "Third")
    (role-fifth "Quinta" "Fifth")
    (role-seventh "Séptima" "Seventh")
    (role-extra "Otras notas" "Other notes")
    (role-foreign "Fuera del acorde" "Not in the chord")

    ; SOUND
    (sound-play "Escuchar" "Play")
    (sound-on "Prender el sonido" "Turn the sound on")
    (sound-off "Apagar el sonido" "Turn the sound off")
    (sound-unavailable "No se encontró cómo reproducir sonido en este equipo."
                       "No way to play sound was found on this computer.")

    ; SEQUENCE
    (sequence-save-chord "Guardar acorde" "Save chord")
    (sequence-replace "Reemplazar el ~a" "Replace no. ~a")
    (sequence-empty "Todavía no guardaste ningún acorde." "You haven't saved any chords yet.")
    (sequence-count-one "1 acorde" "1 chord")
    (sequence-count "~a acordes" "~a chords")
    (sequence-delete "Borrar" "Delete")
    (sequence-move-left "Mover a la izquierda" "Move left")
    (sequence-move-right "Mover a la derecha" "Move right")
    (sequence-duplicate "Repetir al final" "Repeat at the end")
    (sequence-clear "Vaciar" "Clear")
    (sequence-clear-title "Vaciar la secuencia" "Clear the sequence")
    (sequence-clear-confirm "¿Querés borrar todos los acordes de la secuencia?"
                            "Do you want to delete every chord in the sequence?")
    (sequence-view "Ver secuencia" "View sequence")
    (undo "Deshacer" "Undo")
    (redo "Rehacer" "Redo")

    ; SEQUENCE SHEET
    (sheet-window "Secuencia completa" "Full sequence")
    (sheet-title "Título" "Title")
    (sheet-tuning "Afinación: ~a" "Tuning: ~a")
    (sheet-title-placeholder "Título (opcional)" "Title (optional)")
    (sheet-save-png "Guardar como imagen" "Save as image")
    (sheet-save-pdf "Guardar como PDF" "Save as PDF")
    (sheet-saved "Se guardó «~a»." "“~a” was saved.")

    ; DIALOGS
    (ok "Aceptar" "OK")
    (cancel "Cancelar" "Cancel")
    (close "Cerrar" "Close")
    (save "Guardar" "Save")
    (dont-save "No guardar" "Don't save")
    (unsaved-title "Cambios sin guardar" "Unsaved changes")
    (unsaved-question "La secuencia «~a» tiene cambios sin guardar. ¿Querés guardarlos?"
                      "The sequence “~a” has unsaved changes. Do you want to save them?")
    (changed-outside-title "El archivo cambió" "The file has changed")
    (changed-outside "«~a» cambió fuera del programa. Si guardás, esos cambios se pierden."
                     "“~a” was changed outside the program. If you save, those changes will be lost.")
    (save-anyway "Guardar igual" "Save anyway")
    (overwrite-question "Ya existe «~a». ¿Querés reemplazarlo?"
                        "“~a” already exists. Do you want to replace it?")
    (open-dialog "Abrir una secuencia" "Open a sequence")
    (save-dialog "Guardar la secuencia" "Save the sequence")
    (png-dialog "Guardar la secuencia como imagen" "Save the sequence as an image")
    (pdf-dialog "Guardar la secuencia como PDF" "Save the sequence as a PDF")
    (files-sequence "Secuencias" "Sequences")
    (files-png "Imágenes PNG" "PNG images")
    (files-pdf "Documentos PDF" "PDF documents")
    (files-all "Todos los archivos" "All files")
    (default-file-name "secuencia" "sequence")

    ; ERRORS
    (error-title "Algo salió mal" "Something went wrong")
    (error-open "No se pudo abrir «~a»." "“~a” could not be opened.")
    (error-save "No se pudo guardar «~a»." "“~a” could not be saved.")
    (error-settings "No se pudieron guardar los ajustes." "The settings could not be saved.")
    (error-last-sequence "La última secuencia ya no está en «~a»."
                         "The last sequence is no longer at “~a”.")

    ; What is wrong in a sequence file. The first one wraps the others.
    (file-error-line "Línea ~a: ~a" "Line ~a: ~a")
    (file-error-chord-line
     "no entiendo «~a». Cada acorde va con su nombre y sus trastes, por ejemplo «Am x02210»."
     "I don't understand “~a”. Each chord needs a name and its frets, for example “Am x02210”.")
    (file-error-chord-name "no conozco el acorde «~a». Si no tiene nombre, poné «?»."
                           "I don't know the chord “~a”. If it has no name, write “?”.")
    (file-error-string-count "la posición tiene ~a cuerdas y la afinación tiene ~a."
                             "the shape has ~a strings and the tuning has ~a.")
    (file-error-fret "el traste ~a no existe: el último es el ~a."
                     "there is no fret ~a: the last one is ~a.")
    (file-error-tuning
     "no entiendo la afinación «~a». Van de 3 a 10 números de nota MIDI, por ejemplo «40 45 50 55 59 64»."
     "I don't understand the tuning “~a”. It takes 3 to 10 MIDI note numbers, for example “40 45 50 55 59 64”.")
    (file-error-capo "no entiendo el capo «~a». Va un número de 0 a ~a."
                     "I don't understand the capo “~a”. It takes a number from 0 to ~a.")
    (file-error-setting "no conozco el dato «~a». Se puede usar «title», «tuning» y «capo»."
                        "I don't know the setting “~a”. You can use “title”, “tuning” and “capo”.")

    ; SETTINGS
    (settings-title "Ajustes" "Settings")
    (settings-general "General" "General")
    (settings-chords "Acordes" "Chords")
    (settings-instrument "Instrumento" "Instrument")
    (settings-sound "Sonido" "Sound")
    (settings-reset "Volver a los valores iniciales" "Restore defaults")
    (settings-reset-confirm "Vas a perder la afinación que armaste. ¿Querés volver a los valores iniciales?"
                            "You will lose the tuning you made. Do you want to restore the defaults?")

    (language "Idioma" "Language")
    (language-es "Español" "Español")
    (language-en "English" "English")
    (notation "Nombres de los acordes" "Chord names")
    (notation-both "Los dos (Am · Lam)" "Both (Am · Lam)")
    (notation-american "Cifrado americano (Am)" "Letters (Am)")
    (notation-latin "Notación latina (Lam)" "Do Re Mi (Lam)")
    (variant-mode "Cómo se ven las variantes" "How variants are shown")
    (variant-mode-position "Una por una, por lugar en el mástil" "One by one, along the neck")
    (variant-mode-ease "Una por una, las más fáciles primero" "One by one, easiest first")
    (variant-mode-grid "Todas juntas, en diagramas chicos" "All together, as small diagrams")
    (inversions "Mostrar inversiones" "Show inversions")
    (dot-label "Texto de los puntos" "Text on the dots")
    (dot-label-note "Nombre de la nota" "Note name")
    (dot-label-function "Función en el acorde (T, 3, 5…)" "Role in the chord (T, 3, 5…)")
    (theme "Tema" "Theme")
    (theme-light "Claro" "Light")
    (theme-dark "Oscuro" "Dark")
    (diagram-style "Dibujo de los acordes guardados" "Saved chord diagrams")
    (diagram-style-classic "Clásico, vertical" "Classic, vertical")
    (diagram-style-horizontal "Mástil horizontal" "Horizontal neck")
    (left-handed "Guitarra para zurdos" "Left-handed guitar")
    (capo "Capotraste" "Capo")
    (capo-none "Sin capotraste" "No capo")
    (capo-fret "Traste ~a" "Fret ~a")
    (sound "Tocar los acordes con sonido" "Play chords aloud")
    (volume "Volumen" "Volume")

    ; TUNINGS
    (tuning "Afinación" "Tuning")
    (tuning-strings "Cantidad de cuerdas" "Number of strings")
    (tuning-fewer "Sacar una cuerda" "Remove a string")
    (tuning-more "Agregar una cuerda" "Add a string")
    (tuning-custom "Personalizada" "Custom")
    (tuning-standard "Estándar" "Standard")
    (tuning-drop-d "Drop D (sexta en Re)" "Drop D")
    (tuning-half-step-down "Medio tono abajo" "Half step down")
    (tuning-whole-step-down "Un tono abajo" "Whole step down")
    (tuning-open-g "Sol abierto" "Open G")
    (tuning-dadgad "DADGAD" "DADGAD")
    (tuning-seven-string "Guitarra de siete cuerdas" "Seven-string guitar")
    (tuning-bass-4 "Bajo de cuatro cuerdas" "Four-string bass")
    (tuning-bass-5 "Bajo de cinco cuerdas" "Five-string bass")
    (tuning-ukulele "Ukelele" "Ukulele")

    ; HOW TO USE IT
    (how-to-title "Cómo se usa" "How to use it")
    (how-to-search
     "Escribí un acorde en el buscador (Am, lam, F#m7, Do/Sol) para ver sus variantes en el mástil. Las flechas pasan de una a otra; Inicio y Fin van a la primera y a la última."
     "Type a chord in the search box (Am, F#m7, Bb, C/G) to see its variants on the neck. The arrow keys move through them; Home and End go to the first and the last one.")
    (how-to-pin
     "Con un acorde escrito, un clic en el mástil fija esa cuerda y quedan solo las variantes que la respetan. Otro clic la suelta."
     "With a chord in the search box, a click on the neck pins that string and leaves only the variants that fit it. Another click releases it.")
    (how-to-build
     "Con el buscador vacío, los clics arman una posición y aparecen los nombres que puede tener. Un clic en un nombre lo pasa al buscador."
     "With the search box empty, clicks build a shape and the names it can have appear. Click a name to move it to the search box.")
    (how-to-nut
     "Un clic en la cejuela deja la cuerda al aire; un clic en la X la deja muda."
     "Click the nut to leave a string open; click the X to mute it.")
    (how-to-sequence
     "«Guardar acorde» lo suma a la secuencia. «Ver secuencia» la muestra completa, para guardarla como imagen o PDF. Ctrl+Z (Cmd+Z en Mac) deshace el último cambio en sus acordes."
     "“Save chord” adds it to the sequence. “View sequence” shows all of it, to save as an image or a PDF. Ctrl+Z (Cmd+Z on a Mac) undoes the last change to its chords.")

    ; ABOUT
    (about-title "Acerca de racketarra" "About racketarra")
    (about-description "Un programa en Racket para buscar, nombrar y guardar acordes de guitarra."
                       "A Racket program to find, name and save guitar chords.")
    (about-version "Versión ~a" "Version ~a")
    (about-license "Software libre, con licencia GPL versión 3 o posterior."
                   "Free software under the GPL, version 3 or later.")
    (about-samples "Sonido: Spanish classical guitar, de FreePats (CC0)."
                   "Sound: Spanish classical guitar, by FreePats (CC0).")))

; LANGUAGE
;;;;;;;;;;;

(define LANGUAGES '(es en))

(define TEXTS_BY_KEY
  (for/hasheq ([row (in-list TEXTS)])
    (values (car row) (cdr row))))

; A plain variable and not a parameter: every thread has to see the change.
(define language 'es)

(define (current-language) language)

(define (set-language! new)
  (unless (memq new LANGUAGES)
    (raise-argument-error 'set-language! "'es or 'en" new))
  (set! language new))

; The text in the current language, with its ~a filled in.
(define (tr key . args)
  (let ([texts (hash-ref TEXTS_BY_KEY key #f)])
    (unless texts
      (raise-arguments-error 'tr "there is no text with that key" "key" key))
    (apply format (if (eq? language 'es) (car texts) (cadr texts)) args)))

; The name of a value of a setting: (tr-option 'theme 'dark) -> "Oscuro".
; Presets are options of 'tuning.
(define (tr-option setting value)
  (tr (string->symbol (format "~a-~a" setting value))))
