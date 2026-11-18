# Importancia de jugar en casa en el fútbol

Cuadro de mando en R (Shiny + shinydashboard) que responde una pregunta:
**¿cuánto pesa jugar en casa?** En la temporada 2020-21 casi todos los partidos
se jugaron sin público. Eso funciona como un experimento natural: si el equipo
local gana menos cuando el estadio está vacío, parte de su ventaja viene de la afición.

Proyecto del curso de Visualización de Información.

## Hallazgos principales

| Periodo | Temporadas | % de partidos que gana el local |
|---|---|---|
| Antes | 2014-15 a 2018-19 | 44.7 % |
| Sin público | 2020-21 | 41.6 % |
| Con público de vuelta | 2022-23 a 2023-24 | 43.7 % |

- Sin público, el local ganó 3.1 puntos porcentuales menos y el visitante pasó de ganar 29.2 % a 32.0 % de los partidos.
- La caída no fue igual en todos lados: Grecia bajó 12.1 puntos, Argentina 8.5, Austria 8.0 y China 7.5.
- En México, Noruega, Finlandia, Japón, Dinamarca y Rusia la victoria local no bajó.
- Con el público de vuelta, la ventaja se recuperó solo en parte: 1.0 punto por debajo de antes.

## El tablero

**Página 1 · La localía**
- Tres cajas con el % de victorias del local antes, sin público y después, y el cambio en puntos contra "antes".
- Mapa de Leaflet con los 27 países, coloreado según cuánto bajó la victoria local sin público. Los botones "Mundo" y "Europa" cambian la vista.
- Gráfica del % de partidos ganados por el local y el visitante en cada temporada, con la temporada sin público marcada.
- Al hacer clic en un país del mapa, las cajas, la gráfica y la tabla de la página 2 muestran solo ese país.

**Página 2 · Los datos**
- Tabla interactiva (DT) con 136,856 partidos de 2014-15 a 2025-26: fecha, temporada, periodo, país, equipos, goles y quién ganó.
- Filtros por columna, buscador y paginación, con los textos en español.

## Datos

| Archivo | Contenido |
|---|---|
| `Matches.csv` | 238,858 partidos de 38 divisiones de 27 países, de julio de 2000 a septiembre de 2026: resultado, goles, Elo de ambos equipos, forma y momios (tiros, tarjetas y córners solo en la mitad de los partidos). |
| `EloRatings.csv` | Rating Elo de 984 clubes de 19 países europeos en 629 fechas. La app actual no lo usa. |

Fuente de los datos: _agregar la referencia del dataset._

**Cobertura que hay que tener en cuenta**
- Hasta 2010-11 solo hay ligas europeas (11 países como máximo); las demás se suman entre 2011-12 y 2014-15.
- En 15 países (Austria, Brasil, China, Dinamarca, Finlandia, Irlanda, Japón, México, Noruega, Polonia, Rumania, Rusia, Suiza, Suecia y Estados Unidos) las temporadas completas llegan hasta 2023-24.
- Grecia no tiene 2022-23 ni 2023-24.

## Metodología

- **Temporadas** de julio a junio para todas las ligas; se nombran como "2020-21".
- **Inglaterra y Escocia** se tratan como países separados, como en sus ligas.
- **Porcentajes de un periodo**: se suman los partidos de todas sus temporadas y luego se calcula el %. No se promedian porcentajes.
- **Temporadas incompletas**: se descarta la temporada de un país si tiene menos de la mitad de los partidos de su temporada típica, y también la temporada 2026-27, que está en curso.
- **Caída por país** = % local antes − % local sin público, en puntos porcentuales.
- **"Todos los países"** usa solo temporadas con al menos 26 de los 27 países (hasta 2023-24), para no comparar conjuntos de países distintos.

## Estructura del repositorio

```
app.R               Interfaz y servidor de la app (shinydashboard)
R/datos.R           Funciones que resumen los partidos (Shiny carga esta carpeta)
preparar_datos.R    Lee Matches.csv y genera los archivos de datos/
datos/              localia.rds, partidos.rds, mapa.rds y mundo.rds (ya generados)
tests/test_datos.R  Pruebas de las funciones de R/datos.R (testthat)
docs/               Decisiones de diseño de la página 1
```

## Cómo correrlo

Se necesita R 4.x. Instala los paquetes una sola vez:

```r
install.packages(c("shiny", "shinydashboard", "leaflet", "DT", "ggplot2", "sf",
                   "readr", "rnaturalearth", "rnaturalearthdata", "testthat"))
```

Desde la carpeta del proyecto:

1. Si cambias los CSV o las funciones de `R/datos.R`, vuelve a generar los datos (tarda unos segundos):
   ```bash
   Rscript preparar_datos.R
   ```
2. Abre el tablero:
   ```r
   shiny::runApp()
   ```
3. Corre las pruebas:
   ```bash
   Rscript -e "source('R/datos.R'); testthat::test_file('tests/test_datos.R')"
   ```

Los archivos de `datos/` ya están en el repositorio, así que para solo abrir el tablero basta el paso 2.

## Decisiones de diseño

El tablero sigue las recomendaciones de la presentación "Cuadros de mando" del curso (Few, 2006):
lo importante arriba a la izquierda, pocos elementos por página, cada uno entendible en unos
segundos, tres tonos con significado (azul = local, gris = visitante, naranja = sin público)
y cada página cabe en una pantalla de 1366×768. El detalle está en
[`docs/diseno-pagina1.md`](docs/diseno-pagina1.md).
