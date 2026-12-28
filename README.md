# racketarra

**Guitarra en Racket para guardar acordes.** Buscás un acorde y lo ves en todas sus variantes a lo largo del mástil; o marcás
los dedos y te dice qué acorde es. Los que te sirven los guardás en una secuencia, que podés imprimir.

![Am buscado, con un dedo fijado en la segunda cuerda](docs/capturas/fijar.png)

*A guitar chord finder and chord-sheet maker written in Racket. The interface is available in Spanish and English.*

## Qué hace

- **Buscar un acorde.** Se escribe como lo leés: `Am`, `lam`, `la menor`, `F#m7`, `sib`, `Do/Sol`. Son 16 tipos de acorde, también con otro
  bajo. De fondo se ven todas sus notas en el mástil y encima la digitación elegida; con las flechas pasás a la siguiente.
- **Fijar cuerdas.** Un clic en un traste, en la cejuela (al aire) o en la X (muda) deja esa cuerda fija, y quedan solo las variantes
  que la respetan. Sirve para encontrar cambios de acorde cómodos.
- **El camino inverso.** Con el buscador vacío, los clics arman una posición y el nombre aparece mientras marcás, con todos los que le
  caben: `C6` es también `Am7/C`.
- **Escucharlo.** Cada acorde suena con grabaciones de guitarra, con la afinación y el capotraste que tenga puestos.
- **Guardar una secuencia.** Cada acorde guardado suma su diagrama abajo a la izquierda. Se pueden mover, repetir y borrar, y la
  secuencia completa sale como imagen o PDF.

| De los dedos al nombre | Todas las variantes juntas, con capotraste |
| --- | --- |
| ![Cinco dedos marcados en el mástil y su nombre, C6, que también es Am7/C](docs/capturas/inverso.png) | ![Grilla de variantes en el tema oscuro](docs/capturas/grilla.png) |

![La secuencia completa, lista para imprimir](docs/capturas/secuencia.png)

En los ajustes se eligen el idioma, el tema claro u oscuro, la notación (`Am`, `Lam` o las dos), la forma de ver las variantes, la guitarra
para zurdos, el capotraste y la afinación, que es libre cuerda por cuerda, de 3 a 10 cuerdas: también sirve para bajo y ukelele.

## Cómo se abre

**Sin instalar nada:** se baja el archivo de tu sistema, se descomprime y se abre `racketarra`. No están firmados, así que Windows y
macOS avisan la primera vez.

- [Linux](https://github.com/bafif/racketarra/releases/latest/download/racketarra-linux-x86_64.tar.gz)
- [Windows](https://github.com/bafif/racketarra/releases/latest/download/racketarra-windows-x86_64.zip)
- macOS: [Apple Silicon](https://github.com/bafif/racketarra/releases/latest/download/racketarra-macos-aarch64.zip) o
  [Intel](https://github.com/bafif/racketarra/releases/latest/download/racketarra-macos-x86_64.zip)

Es siempre la última versión: cada cambio que pasa las pruebas en los tres sistemas se publica solo.

**Desde el código**, con [Racket](https://download.racket-lang.org/) 9.3:

```
git clone https://github.com/bafif/racketarra
cd racketarra
racket src/MAIN.rkt
```

En Linux, el sonido usa `pw-play`, `paplay`, `aplay` o `ffplay`, el que haya.

## Los archivos

Cada secuencia es un archivo de texto que se puede editar a mano:

```
title: Ensayo del sábado
G 320003
D xx0232
Em 022000
C x32010
```

Las cuerdas van de la más grave a la más aguda, con `x` para la que no suena. Los trastes de dos cifras se separan con guiones (`D x-x-12-14-15-14`).
Con `tuning:` y `capo:` se cambian la afinación y el capotraste de los acordes que siguen. La afinación va en números MIDI, de la
cuerda más grave a la más aguda: `tuning: 38 45 50 55 59 64` es la estándar con la sexta en Re.

## Cómo está hecho

La parte musical no sabe nada de ventanas y se prueba sola: `THEORY` entiende y escribe los nombres, `VOICINGS` busca las digitaciones
que una mano puede tocar y `NAMING` va de los dedos al nombre. El mástil y los diagramas se dibujan con `racket/draw`, la ventana es de `racket/gui`
y el sonido se mezcla en Racket a partir de grabaciones.

Una digitación entra si abarca hasta 4 trastes y 4 dedos (la cejilla cuenta como uno), tiene todas las notas del acorde (si hay menos cuerdas que notas,
falta la quinta) y las cuerdas mudas quedan en los bordes. Las cuerdas al aire se combinan solo con los primeros cuatro trastes, salvo que fijes una al aire.

```
raco test tests                      # pruebas; en Linux sin pantalla, con xvfb-run
racket tools/BUILD.rkt --check       # arma el programa para tu sistema en dist/
```

## Licencia

GPL versión 3 o posterior. Las grabaciones de guitarra tienen su propia licencia, en [assets/samples/LICENSE.md](assets/samples/LICENSE.md).
Los programas para bajar llevan en `licenses/` las de Racket y las de las bibliotecas que incluyen.
