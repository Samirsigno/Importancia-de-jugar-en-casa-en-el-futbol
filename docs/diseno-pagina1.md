# Página 1 — "¿Cuánto pesa jugar en casa?" · Diseño y plan

Fecha: 2026-11-18 · Entrega del cuadro de mando: hoy 1 pm · Avance del proyecto: 2026-11-19

## Intención
Mostrar cuánto cayó la ventaja de jugar en casa cuando los partidos se jugaron sin público
(temporada 2020-21) y si se recuperó después, país por país. Es el primer capítulo de la
historia que contará el cuadro de mando final.

## Preguntas de diseño (diapositiva 9 del profesor)
- **¿Para quién?** Profesor y compañeros; aficionados sin formación estadística.
- **Objetivo:** ver de un vistazo que el local ganó menos sin público, y en qué países más.
- **Información necesaria:** % de partidos que gana el local por país y temporada.
- **Interactividad:** sí (cuadro analítico): clic en un país del mapa → la gráfica y las cajas muestran ese país.
- **Contexto:** comparar contra las 5 temporadas previas y contra las temporadas posteriores.
- **Visualizaciones:** 3 cajas de valor, mapa coroplético, gráfica de líneas por temporada.

## Decisiones
- Herramienta: Shiny + shinydashboard (como en la presentación del profesor); mapa con leaflet; gráfica con ggplot2.
- Métrica única: % de partidos que gana el local (también se dibuja el % del visitante en gris como referencia).
- Temporada = julio a junio para todas las ligas (etiqueta "2020-21").
- Periodos: **Antes** = 2014-15 a 2018-19 · **Sin público** = 2020-21 · **Después** = 2022-23 a 2025-26
  (2021-22 se excluye porque varios países aún tuvieron restricciones de aforo).
- Los porcentajes de un periodo se calculan sumando partidos (no promediando porcentajes).
- Se descartan temporadas incompletas de un país (menos de 50 % de los partidos de su temporada típica) y la temporada 2026-27 en curso.
- Mapa: 27 países; Inglaterra y Escocia por separado. Color = puntos porcentuales que cayó la victoria local (antes − sin público).
- Colores: azul = local, gris = visitante / neutro, naranja = efecto de jugar sin público (mapa, franja de la gráfica, caja "Sin público").
- Máximo 5 elementos en la página: texto guía, 3 cajas, mapa, gráfica (+ enlace "ver todos los países").

## Ajustes hechos al probar
- El fondo del mapa son polígonos propios de Natural Earth (`datos/mundo.rds`): los mosaicos de CARTO ahora piden clave.
- La leyenda del mapa va arriba a la derecha (abajo a la izquierda tapaba España y Portugal).
- El enlace "ver todos los países" quedó junto a "Mostrando: …", arriba de las cajas, en lugar de dentro de la gráfica.
- El promedio "antes" se explica en una nota al pie de la gráfica (como etiqueta chocaba con la línea).
- Mapa y gráfica de 340 px de alto para que la página quepa en una pantalla de 1366×768.

## Bosquejo
```
┌ Barra lateral ┬──────────────────────────────────────────────────────────┐
│ La localía    │ Texto guía: qué pasó y "haz clic en un país"             │
│ Los datos     ├──────────────────┬──────────────────┬────────────────────┤
│               │ Antes   xx%      │ Sin público xx%  │ Después xx%        │
│               ├──────────────────┴─────────┬────────┴────────────────────┤
│               │ MAPA (caída por país)      │ GRÁFICA (% local por temp.) │
└───────────────┴────────────────────────────┴─────────────────────────────┘
```

## Archivos
- `R/datos.R` — funciones puras: país de cada división, temporada, resumen por país-temporada, resumen de un periodo.
- `tests/test_datos.R` — pruebas de esas funciones (testthat).
- `preparar_datos.R` — lee `Matches.csv`, resume y guarda `datos/localia.rds` y `datos/mapa.rds`. Se corre una vez.
- `app.R` — la app de shinydashboard (página 1 completa; página 2 como pestaña reservada para la tabla DT).

## Plan
1. Instalar shiny, shinydashboard, DT, rnaturalearth, rnaturalearthdata.
2. Escribir pruebas de `R/datos.R`, verlas fallar, implementar, verlas pasar.
3. `preparar_datos.R`: generar los `.rds` y revisar que los números coincidan con el análisis exploratorio (p. ej. Grecia ≈ 49 % → 37 %).
4. `app.R`: cajas, mapa, gráfica y clic mapa → gráfica.
5. Correr la app y probarla en el navegador: carga, clic en un país, botón "Ver todos".
