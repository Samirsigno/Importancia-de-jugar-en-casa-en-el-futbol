# Prepara los datos que usa la app. Se corre una sola vez desde la carpeta del proyecto:
#   Rscript preparar_datos.R
# Genera:
#   datos/localia.rds  -> resultados (local / empate / visita) por país y temporada
#   datos/mapa.rds     -> polígonos de los 27 países (Inglaterra y Escocia por separado)
#   datos/mundo.rds    -> polígonos de todo el mundo, para el fondo del mapa
#   datos/partidos.rds -> versión reducida de los partidos para la tabla (página 2)

suppressPackageStartupMessages({
  library(readr)
  library(sf)
  library(rnaturalearth)
})
source("R/datos.R")
dir.create("datos", showWarnings = FALSE)

# 1. Resultados por país y temporada ------------------------------------------
partidos <- read_csv(
  "Matches.csv",
  col_select = c(Division, MatchDate, HomeTeam, AwayTeam, FTHome, FTAway, FTResult),
  col_types = cols(Division = col_character(), MatchDate = col_date(),
                   HomeTeam = col_character(), AwayTeam = col_character(),
                   FTHome = col_double(), FTAway = col_double(), FTResult = col_character())
)
partidos <- as.data.frame(partidos)
localia <- resumir_localia(partidos)
saveRDS(localia, "datos/localia.rds")

# Tabla reducida para la página 2: temporadas 2014-15 a 2025-26, 9 columnas
saveRDS(tabla_partidos(partidos, desde = 2014L), "datos/partidos.rds")

# 2. Polígonos de los países ----------------------------------------------------
sf_use_s2(FALSE)
paises_mundo <- ne_countries(scale = 50, returnclass = "sf")
paises_mundo$mapa <- paises_mundo$adm0_a3
reino_unido <- ne_countries(scale = 50, type = "map_units", returnclass = "sf")
reino_unido$mapa <- reino_unido$geounit

geo <- rbind(
  paises_mundo[paises_mundo$mapa %in% PAISES$mapa, "mapa"],
  reino_unido[reino_unido$mapa %in% c("England", "Scotland"), "mapa"]
)
# Francia sin sus territorios de ultramar (si no, la Guayana Francesa se pinta en Sudamérica)
francia <- suppressWarnings(
  st_crop(geo[geo$mapa == "FRA", ], xmin = -6, xmax = 10, ymin = 41, ymax = 52)
)
geo <- rbind(geo[geo$mapa != "FRA", ], francia)
geo <- suppressWarnings(st_simplify(geo, dTolerance = 0.02, preserveTopology = TRUE))
geo <- merge(geo, PAISES, by = "mapa")[, c("codigo", "nombre")]
saveRDS(geo, "datos/mapa.rds")

# Fondo: todos los países del mundo en gris (así el mapa no depende de un servidor de mosaicos)
mundo <- ne_countries(scale = 110, returnclass = "sf")
mundo <- mundo[mundo$adm0_a3 != "ATA", "adm0_a3"]
saveRDS(mundo, "datos/mundo.rds")

# 3. Revisión rápida --------------------------------------------------------------
stopifnot(nrow(geo) == nrow(PAISES), setequal(geo$codigo, unique(localia$pais)))
caidas <- caida_por_pais(localia)
caidas <- caidas[order(-caidas$caida), ]
cat("Temporadas por país:", nrow(localia), "filas\n")
print(format(caidas, digits = 3), row.names = FALSE)
cat("\nTodos los países:\n")
print(sapply(PERIODOS, function(t) round(resumen_periodo(localia, t)$pct_local, 1)))
s <- serie_temporal(localia)
cat("\nRango de % por país-temporada: local",
    paste(round(range(100 * localia$local / localia$n), 1), collapse = "-"),
    "| visita", paste(round(range(100 * localia$visita / localia$n), 1), collapse = "-"), "\n")
