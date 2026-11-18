# Funciones para resumir la ventaja de local.
# Las usan preparar_datos.R (una sola vez) y app.R (Shiny carga la carpeta R/ sola).

# Cada división del CSV pertenece a un país (código del propio dataset)
DIVISION_A_PAIS <- c(
  E0 = "ENG", E1 = "ENG", E2 = "ENG", E3 = "ENG", EC = "ENG",
  SC0 = "SCO", SC1 = "SCO", SC2 = "SCO", SC3 = "SCO",
  D1 = "GER", D2 = "GER", I1 = "ITA", I2 = "ITA", SP1 = "ESP", SP2 = "ESP",
  F1 = "FRA", F2 = "FRA", N1 = "NED", B1 = "BEL", P1 = "POR", T1 = "TUR", G1 = "GRE",
  ARG = "ARG", AUT = "AUT", BRA = "BRA", CHN = "CHN", DEN = "DEN", FIN = "FIN",
  IRL = "IRL", JAP = "JAP", MEX = "MEX", NOR = "NOR", POL = "POL", ROM = "ROM",
  RUS = "RUS", SUI = "SUI", SWE = "SWE", USA = "USA"
)

# Nombre en español y código del mapa (Natural Earth: adm0_a3, o la unidad
# "England"/"Scotland" para separar Inglaterra y Escocia)
PAISES <- data.frame(
  codigo = c("ENG", "SCO", "GER", "ITA", "ESP", "FRA", "NED", "BEL", "POR", "TUR",
             "GRE", "ARG", "AUT", "BRA", "CHN", "DEN", "FIN", "IRL", "JAP", "MEX",
             "NOR", "POL", "ROM", "RUS", "SUI", "SWE", "USA"),
  nombre = c("Inglaterra", "Escocia", "Alemania", "Italia", "España", "Francia",
             "Países Bajos", "Bélgica", "Portugal", "Turquía", "Grecia", "Argentina",
             "Austria", "Brasil", "China", "Dinamarca", "Finlandia", "Irlanda", "Japón",
             "México", "Noruega", "Polonia", "Rumania", "Rusia", "Suiza", "Suecia",
             "Estados Unidos"),
  mapa = c("England", "Scotland", "DEU", "ITA", "ESP", "FRA", "NLD", "BEL", "PRT", "TUR",
           "GRC", "ARG", "AUT", "BRA", "CHN", "DNK", "FIN", "IRL", "JPN", "MEX",
           "NOR", "POL", "ROU", "RUS", "CHE", "SWE", "USA"),
  stringsAsFactors = FALSE
)

# Temporadas (año en que empiezan) que forman cada periodo de la historia
PERIODOS <- list(antes = 2014:2018, sin_publico = 2020L, despues = 2022:2025)

# Las temporadas van de julio a junio; se identifican por el año en que empiezan
temporada_inicio <- function(fecha) {
  anio <- as.integer(format(fecha, "%Y"))
  mes  <- as.integer(format(fecha, "%m"))
  anio - as.integer(mes < 7)
}

etiqueta_temporada <- function(inicio) {
  sprintf("%d-%02d", as.integer(inicio), (as.integer(inicio) + 1L) %% 100L)
}

# partidos: data.frame con Division, MatchDate (Date) y FTResult ("H", "D", "A").
# Devuelve una fila por país y temporada con el conteo de resultados.
# Descarta temporadas posteriores a temporada_max y las que tienen menos de
# min_fraccion de los partidos de una temporada típica (mediana) de ese país.
resumir_localia <- function(partidos, temporada_max = 2025L, min_fraccion = 0.5) {
  p <- partidos[partidos$FTResult %in% c("H", "D", "A") &
                  partidos$Division %in% names(DIVISION_A_PAIS), ]
  p$pais <- unname(DIVISION_A_PAIS[p$Division])
  p$temporada <- temporada_inicio(p$MatchDate)
  p <- p[p$temporada <= temporada_max, ]

  r <- aggregate(
    cbind(n = 1, local = p$FTResult == "H", empate = p$FTResult == "D",
          visita = p$FTResult == "A") ~ pais + temporada,
    data = p, FUN = sum
  )
  tipica <- ave(r$n, r$pais, FUN = stats::median)
  r <- r[r$n >= min_fraccion * tipica, ]
  r <- r[order(r$pais, r$temporada), ]
  rownames(r) <- NULL
  r
}

# % de victorias locales de un periodo, sumando partidos de las temporadas dadas.
# pais = NULL junta todos los países.
resumen_periodo <- function(tabla, temporadas, pais = NULL) {
  t <- tabla[tabla$temporada %in% temporadas, ]
  if (!is.null(pais)) t <- t[t$pais == pais, ]
  n <- sum(t$n)
  list(n = n, pct_local = if (n > 0) 100 * sum(t$local) / n else NA_real_)
}

# Temporadas de `temporadas` que sí tienen datos para un país (o para alguno, si pais = NULL).
# Sirve para que las etiquetas de las cajas digan el rango real y no el teórico.
temporadas_con_datos <- function(tabla, temporadas, pais = NULL) {
  t <- if (is.null(pais)) tabla else tabla[tabla$pais == pais, ]
  sort(intersect(as.integer(temporadas), as.integer(t$temporada)))
}

# Texto para unas temporadas: "2022-23 a 2023-24", "2024-25" o "sin datos".
# Si no son seguidas, cada tramo se separa con comas: "2014-15 a 2015-16, 2017-18".
texto_temporadas <- function(temporadas) {
  t <- sort(unique(as.integer(temporadas)))
  if (length(t) == 0) return("sin datos")
  tramo <- cumsum(c(1L, diff(t) != 1L))
  partes <- vapply(split(t, tramo), function(x) {
    if (length(x) == 1) etiqueta_temporada(x)
    else paste(etiqueta_temporada(min(x)), "a", etiqueta_temporada(max(x)))
  }, character(1))
  paste(partes, collapse = ", ")
}

# Cuántos países tienen datos en cada temporada (no todos llegan a 2025-26)
paises_por_temporada <- function(tabla) {
  r <- aggregate(pais ~ temporada, data = tabla, FUN = function(x) length(unique(x)))
  names(r)[2] <- "paises"
  r$paises <- as.integer(r$paises)
  r[order(r$temporada), ]
}

# Una fila por país: % local antes, sin público y después, y cuánto cayó
# (antes - sin público, en puntos porcentuales).
caida_por_pais <- function(tabla, periodos = PERIODOS) {
  paises <- sort(unique(tabla$pais))
  pct <- function(temporadas) {
    vapply(paises, function(p) resumen_periodo(tabla, temporadas, p)$pct_local, numeric(1))
  }
  r <- data.frame(pais = paises,
                  antes = pct(periodos$antes),
                  sin_publico = pct(periodos$sin_publico),
                  despues = pct(periodos$despues),
                  stringsAsFactors = FALSE)
  r$caida <- r$antes - r$sin_publico
  rownames(r) <- NULL
  r
}

# Nombre del periodo de la historia al que pertenece cada temporada
periodo_de <- function(temporada, periodos = PERIODOS) {
  ifelse(temporada %in% periodos$antes, "Antes",
         ifelse(temporada %in% periodos$sin_publico, "Sin público",
                ifelse(temporada %in% periodos$despues, "Después", "Otra")))
}

# Versión reducida de los partidos para la tabla de la página 2: desde la temporada
# `desde`, con columnas en español, ordenada del partido más reciente al más antiguo.
# La columna `pais` (código) se conserva para filtrar por el país elegido en el mapa.
tabla_partidos <- function(partidos, desde = 2014L, temporada_max = 2025L) {
  p <- partidos[partidos$FTResult %in% c("H", "D", "A") &
                  partidos$Division %in% names(DIVISION_A_PAIS), ]
  temporada <- temporada_inicio(p$MatchDate)
  p <- p[temporada >= desde & temporada <= temporada_max, ]
  temporada <- temporada[temporada >= desde & temporada <= temporada_max]
  pais <- unname(DIVISION_A_PAIS[p$Division])
  t <- data.frame(
    Fecha = p$MatchDate,
    Temporada = etiqueta_temporada(temporada),
    Periodo = periodo_de(temporada),
    `País` = PAISES$nombre[match(pais, PAISES$codigo)],
    Local = p$HomeTeam,
    Visitante = p$AwayTeam,
    `Goles local` = as.integer(p$FTHome),
    `Goles visitante` = as.integer(p$FTAway),
    `Ganó` = c(H = "Local", D = "Empate", A = "Visitante")[p$FTResult],
    pais = pais,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  t <- t[order(t$Fecha, decreasing = TRUE), ]
  rownames(t) <- NULL
  t$`Ganó` <- unname(t$`Ganó`)
  t
}

# % local y % visitante por temporada, de un país o de todos juntos.
serie_temporal <- function(tabla, pais = NULL) {
  t <- if (is.null(pais)) tabla else tabla[tabla$pais == pais, ]
  s <- aggregate(cbind(n, local, visita) ~ temporada, data = t, FUN = sum)
  s$pct_local  <- 100 * s$local / s$n
  s$pct_visita <- 100 * s$visita / s$n
  s[order(s$temporada), c("temporada", "n", "pct_local", "pct_visita")]
}
