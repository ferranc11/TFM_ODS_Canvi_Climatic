# 01_cobertura.R
# Cobertura de dades dels indicadors ambientals dels ODS.
# Descarrega les sèries dels ODS 6, 7, 12, 13, 14 i 15 de la Global SDG
# Indicators Database i calcula, per a cada sèrie, el nombre de països i
# d'anys amb dades, per seleccionar els indicadors amb cobertura suficient.
#
# Font    : API de la Global SDG Indicators Database (UNSD)
# Sortides: data/raw/sdg/<serie>.rds
#           outputs/tables/cobertura_series.csv
#           outputs/figures/cobertura_series.png
#           outputs/figures/cobertura_anys.png


# Paquets
paquets <- c("jsonlite", "dplyr", "tidyr", "purrr", "countrycode",
             "ggplot2", "readr")
nous <- paquets[!paquets %in% rownames(installed.packages())]
if (length(nous) > 0) install.packages(nous)
invisible(lapply(paquets, library, character.only = TRUE))


# Paràmetres
URL_BASE       <- "https://unstats.un.org/SDGAPI/v1/sdg"
ODS_AMBIENTALS <- c(6, 7, 12, 13, 14, 15)
ANY_INICI      <- 2000
ANY_FI         <- 2023
MIN_ANYS       <- 10    # anys mínims perquè un país es consideri cobert
PAUSA_SEG      <- 0.5   # pausa entre peticions a l'API
options(timeout = 300)
DIR_RAW        <- "data/raw/sdg"

dir.create(DIR_RAW, recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)


# Llista de sèries (jerarquia objectiu > fita > indicador > sèrie)
llista_series <- function(ods) {
  url <- paste0(URL_BASE, "/Goal/List?includechildren=true")
  goals <- jsonlite::fromJSON(url, simplifyVector = FALSE)

  purrr::map_dfr(goals, function(g) {
    if (!as.integer(g$code) %in% ods) return(NULL)
    purrr::map_dfr(g$targets, function(t) {
      purrr::map_dfr(t$indicators, function(i) {
        purrr::map_dfr(i$series, function(s) {
          tibble::tibble(
            ods        = as.integer(g$code),
            indicador  = i$code,
            serie      = s$code,
            descripcio = s$description
          )
        })
      })
    })
  }) |>
    # Una sèrie compartida per diversos indicadors es conserva una vegada
    dplyr::distinct(serie, .keep_all = TRUE)
}

series <- llista_series(ODS_AMBIENTALS)
message("Sèries trobades: ", nrow(series))


# Descàrrega paginada de cada sèrie; si ja existeix el .rds, es llegeix
descarrega_serie <- function(codi) {
  fitxer <- file.path(DIR_RAW, paste0(codi, ".rds"))
  if (file.exists(fitxer)) return(readRDS(fitxer))

  resultat <- tryCatch({
    pagina <- 1
    total_pagines <- 1
    trossos <- list()
    while (pagina <= total_pagines) {
      url <- sprintf("%s/Series/Data?seriesCode=%s&pageSize=5000&page=%d",
                     URL_BASE, codi, pagina)
      resp <- jsonlite::fromJSON(url)
      total_pagines <- resp$totalPages
      if (length(resp$data) > 0) {
        trossos[[pagina]] <- resp$data[, c("series", "geoAreaCode",
                                           "geoAreaName", "timePeriodStart",
                                           "value")]
      }
      pagina <- pagina + 1
      Sys.sleep(PAUSA_SEG)
    }
    dplyr::bind_rows(trossos)
  }, error = function(e) {
    warning("No s'ha pogut descarregar ", codi, ": ", conditionMessage(e))
    NULL
  })

  if (!is.null(resultat)) saveRDS(resultat, fitxer)
  resultat
}

dades <- purrr::map(series$serie, function(codi) {
  message("Descarregant ", codi, "...")
  descarrega_serie(codi)
}) |>
  dplyr::bind_rows()


# Filtratge de països i període (els agregats regionals no tenen codi ISO3)
dades_pais <- dades |>
  dplyr::mutate(
    any  = as.integer(timePeriodStart),
    iso3 = countrycode::countrycode(as.integer(geoAreaCode),
                                    origin = "un", destination = "iso3c",
                                    warn = FALSE)
  ) |>
  dplyr::filter(!is.na(iso3),
                any >= ANY_INICI, any <= ANY_FI,
                !is.na(value), value != "") |>
  # Les sèries desagregades tenen diverses files per país i any
  dplyr::distinct(series, iso3, any)

n_paisos_total <- dplyr::n_distinct(dades_pais$iso3)
n_anys_total   <- ANY_FI - ANY_INICI + 1


# Indicadors de cobertura per sèrie
cobertura <- dades_pais |>
  dplyr::group_by(series, iso3) |>
  dplyr::mutate(anys_pais = dplyr::n()) |>
  dplyr::group_by(series) |>
  dplyr::summarise(
    n_paisos        = dplyr::n_distinct(iso3),
    n_anys          = dplyr::n_distinct(any),
    any_min         = min(any),
    any_max         = max(any),
    paisos_min_anys = dplyr::n_distinct(iso3[anys_pais >= MIN_ANYS]),
    cobertura_pct   = round(100 * dplyr::n() /
                              (n_paisos_total * n_anys_total), 1),
    .groups = "drop"
  ) |>
  dplyr::left_join(series, by = c("series" = "serie")) |>
  dplyr::relocate(ods, indicador, series, descripcio) |>
  dplyr::arrange(dplyr::desc(cobertura_pct))

readr::write_csv(cobertura, "outputs/tables/cobertura_series.csv")
print(cobertura, n = 30)


# Visualitzacions
# 30 sèries amb més cobertura
top <- cobertura |> dplyr::slice_head(n = 30)

g1 <- ggplot2::ggplot(top, ggplot2::aes(x = reorder(series, cobertura_pct),
                                        y = cobertura_pct,
                                        fill = factor(ods))) +
  ggplot2::geom_col() +
  ggplot2::coord_flip() +
  ggplot2::labs(x = NULL, y = "Cobertura país-any (%)", fill = "ODS",
                title = "Sèries ambientals dels ODS amb més cobertura",
                subtitle = paste0(ANY_INICI, "-", ANY_FI, ", ",
                                  n_paisos_total, " països")) +
  ggplot2::theme_minimal()
ggplot2::ggsave("outputs/figures/cobertura_series.png", g1,
                width = 8, height = 7, dpi = 300)

# Països amb dades per any de les 15 sèries amb més cobertura
paisos_any <- dades_pais |>
  dplyr::filter(series %in% top$series[1:15]) |>
  dplyr::count(series, any, name = "n_paisos")

g2 <- ggplot2::ggplot(paisos_any, ggplot2::aes(x = any, y = series,
                                               fill = n_paisos)) +
  ggplot2::geom_tile() +
  ggplot2::scale_fill_viridis_c() +
  ggplot2::labs(x = "Any", y = NULL, fill = "Països",
                title = "Països amb dades per any") +
  ggplot2::theme_minimal()
ggplot2::ggsave("outputs/figures/cobertura_anys.png", g2,
                width = 9, height = 6, dpi = 300)
