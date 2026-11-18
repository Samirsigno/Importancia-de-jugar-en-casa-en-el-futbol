# Pruebas de las funciones de R/datos.R
# Correr desde la carpeta del proyecto:
#   Rscript -e "source('R/datos.R'); testthat::test_file('tests/test_datos.R')"

library(testthat)

test_that("la temporada va de julio a junio", {
  fechas <- as.Date(c("2020-06-30", "2020-07-01", "2021-01-15"))
  expect_equal(temporada_inicio(fechas), c(2019L, 2020L, 2020L))
})

test_that("la etiqueta de temporada tiene el formato 2020-21", {
  expect_equal(etiqueta_temporada(c(2020L, 1999L)), c("2020-21", "1999-00"))
})

test_that("cada división se asigna a su país y todas tienen nombre", {
  expect_equal(unname(DIVISION_A_PAIS[c("E0", "SC1", "SP2", "JAP")]),
               c("ENG", "SCO", "ESP", "JAP"))
  expect_true(all(unique(DIVISION_A_PAIS) %in% PAISES$codigo))
  expect_equal(nrow(PAISES), 27)
})

partidos_prueba <- function() {
  data.frame(
    Division  = c("E0", "E1", "SP1", "XX", "E0"),
    MatchDate = as.Date(c("2020-09-01", "2021-03-01", "2020-10-01", "2020-10-01", "2020-11-01")),
    FTResult  = c("H", "A", "D", "H", ""),
    stringsAsFactors = FALSE
  )
}

test_that("resumir_localia cuenta resultados por país y temporada", {
  r <- resumir_localia(partidos_prueba(), temporada_max = 2025L, min_fraccion = 0)
  eng <- r[r$pais == "ENG", ]
  expect_equal(eng$temporada, 2020L)
  expect_equal(c(eng$n, eng$local, eng$empate, eng$visita), c(2, 1, 0, 1))
  esp <- r[r$pais == "ESP", ]
  expect_equal(c(esp$n, esp$empate), c(1, 1))
  expect_false("XX" %in% r$pais)          # división desconocida
  expect_equal(sum(r$n), 3)               # el partido sin resultado se descarta
})

test_that("resumir_localia descarta temporadas incompletas y la temporada en curso", {
  p <- data.frame(
    Division  = "SP1",
    MatchDate = as.Date(c(rep("2018-09-01", 10), rep("2019-09-01", 10),
                          rep("2020-09-01", 2), rep("2026-08-01", 10))),
    FTResult  = "H",
    stringsAsFactors = FALSE
  )
  r <- resumir_localia(p, temporada_max = 2025L, min_fraccion = 0.5)
  expect_equal(r$temporada, c(2018L, 2019L))
})

tabla_prueba <- function() {
  data.frame(
    pais      = c(rep("ENG", 6), "ESP"),
    temporada = c(2014:2018, 2020L, 2020L),
    n         = c(rep(100, 5), 10, 30),
    local     = c(rep(50, 5), 5, 9),
    empate    = c(rep(20, 5), 2, 10),
    visita    = c(rep(30, 5), 3, 11)
  )
}

test_that("resumen_periodo suma partidos en vez de promediar porcentajes", {
  t <- tabla_prueba()
  expect_equal(resumen_periodo(t, 2020L)$pct_local, 100 * 14 / 40)
  expect_equal(resumen_periodo(t, 2020L, pais = "ESP")$pct_local, 30)
  expect_equal(resumen_periodo(t, 2020L, pais = "ESP")$n, 30)
  expect_true(is.na(resumen_periodo(t, 2030L)$pct_local))
})

test_that("caida_por_pais resta sin público a antes", {
  periodos <- list(antes = 2014:2018, sin_publico = 2020L, despues = 2022:2025)
  c <- caida_por_pais(tabla_prueba(), periodos)
  eng <- c[c$pais == "ENG", ]
  expect_equal(eng$antes, 50)
  expect_equal(eng$sin_publico, 50)
  expect_equal(eng$caida, 0)
  expect_true(is.na(c$antes[c$pais == "ESP"]))
})

test_that("temporadas_con_datos deja solo las temporadas del periodo con datos", {
  t <- tabla_prueba()
  expect_equal(temporadas_con_datos(t, 2014:2020, pais = "ENG"), c(2014:2018, 2020L))
  expect_equal(temporadas_con_datos(t, 2019:2020, pais = "ESP"), 2020L)
  expect_equal(temporadas_con_datos(t, 2014:2020), c(2014:2018, 2020L))   # todos los países
  expect_equal(temporadas_con_datos(t, 2022:2025), integer(0))
})

test_that("texto_temporadas describe las temporadas como rango", {
  expect_equal(texto_temporadas(2022:2023), "2022-23 a 2023-24")
  expect_equal(texto_temporadas(c(2023L, 2022L)), "2022-23 a 2023-24")
  expect_equal(texto_temporadas(2024L), "2024-25")
  expect_equal(texto_temporadas(integer(0)), "sin datos")
  expect_equal(texto_temporadas(c(2014L, 2015L, 2017L)), "2014-15 a 2015-16, 2017-18")
})

test_that("paises_por_temporada cuenta países distintos en cada temporada", {
  p <- paises_por_temporada(tabla_prueba())
  expect_equal(p$temporada, c(2014:2018, 2020L))
  expect_equal(p$paises, c(rep(1L, 5), 2L))
})

test_that("periodo_de nombra el periodo de cada temporada", {
  expect_equal(periodo_de(c(2013L, 2014L, 2019L, 2020L, 2021L, 2025L)),
               c("Otra", "Antes", "Otra", "Sin público", "Otra", "Después"))
})

test_that("tabla_partidos deja una versión reducida y en español", {
  p <- data.frame(
    Division = c("SP1", "E0", "SP1"), MatchDate = as.Date(c("2020-10-01", "2016-09-01", "2010-09-01")),
    HomeTeam = c("Sevilla", "Arsenal", "Betis"), AwayTeam = c("Celta", "Chelsea", "Getafe"),
    FTHome = c(2, 0, 1), FTAway = c(1, 0, 3), FTResult = c("H", "D", "A"),
    stringsAsFactors = FALSE
  )
  t <- tabla_partidos(p, desde = 2014L)
  expect_equal(names(t), c("Fecha", "Temporada", "Periodo", "País", "Local", "Visitante",
                           "Goles local", "Goles visitante", "Ganó", "pais"))
  expect_equal(nrow(t), 2)                       # 2010 queda fuera
  expect_equal(t$Fecha, as.Date(c("2020-10-01", "2016-09-01")))  # más reciente primero
  expect_equal(t$Ganó, c("Local", "Empate"))
  expect_equal(t$País, c("España", "Inglaterra"))
  expect_equal(t$Periodo, c("Sin público", "Antes"))
})

test_that("serie_temporal junta todos los países cuando no se elige uno", {
  s <- serie_temporal(tabla_prueba())
  s20 <- s[s$temporada == 2020L, ]
  expect_equal(s20$pct_local, 100 * 14 / 40)
  expect_equal(s20$pct_visita, 100 * 14 / 40)
  expect_equal(nrow(serie_temporal(tabla_prueba(), pais = "ESP")), 1)
})
