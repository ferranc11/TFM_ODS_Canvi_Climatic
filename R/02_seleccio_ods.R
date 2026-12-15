# 02_seleccio_ods.R
# Selecció, depuració i integració dels indicadors dels ODS.
# Descarrega amb totes les dimensions les sèries seleccionades a partir de
# 01_cobertura.R, en conserva el valor agregat, les restringeix als 193 estats
# membres de l'ONU i al període 2000-2023, i les integra en una taula país-any.
#
# Font    : API de la Global SDG Indicators Database (UNSD)
# Sortides: data/raw/sdg_dim/<serie>.rds
#           data/processed/ods_pais_any.rds / .csv
#           outputs/tables/seleccio_indicadors.csv
#           outputs/tables/dimensions_series.csv
#           outputs/tables/cobertura_seleccio.csv
#           outputs/figures/absents_indicador_any.png


# Paquets
paquets <- c("jsonlite", "dplyr", "tidyr", "purrr", "countrycode",
             "readr", "ggplot2")
nous <- paquets[!paquets %in% rownames(installed.packages())]
if (length(nous) > 0) install.packages(nous)
invisible(lapply(paquets, library, character.only = TRUE))


# Paràmetres
URL_BASE  <- "https://unstats.un.org/SDGAPI/v1/sdg"
ANY_INICI <- 2000
ANY_FI    <- 2023
PAUSA_SEG <- 0.5
options(timeout = 300)
DIR_RAW   <- "data/raw/sdg_dim"

dir.create(DIR_RAW, recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)


# Indicadors seleccionats
# tipus : "principal" (objecte d'estudi) o "control" (accés a serveis)
# sentit: +1 si un augment és una millora, -1 si és un empitjorament
seleccio <- tibble::tribble(
  ~serie,           ~indicador, ~ods, ~variable,                  ~tipus,      ~sentit,
  "EG_FEC_RNEW",    "7.2.1",    7,    "renovables",               "principal",  1,
  "EG_EGY_PRIM",    "7.3.1",    7,    "intensitat_energetica",    "principal", -1,
  "EN_MAT_DOMCMPC", "12.2.2",   12,   "consum_material_pc",       "principal", -1,
  "ER_H2O_STRESS",  "6.4.2",    6,    "estres_hidric",            "principal", -1,
  "ER_H2O_WUEYST",  "6.4.1",    6,    "eficiencia_aigua",         "principal",  1,
  "EN_LKRV_PWAC",   "6.6.1",    6,    "aigua_superficial_var",    "principal",  1,
  "EN_MAR_CHLDEV",  "14.1.1",   14,   "clorofila_desviacio",      "principal", -1,
  "ER_MRN_MPA",     "14.5.1",   14,   "arees_marines_protegides", "principal",  1,
  "SH_H2O_SAFE",    "6.1.1",    6,    "aigua_potable",            "control",    1,
  "SH_SAN_DEFECT",  "6.2.1",    6,    "defecacio_aire_lliure",    "control",   -1,
  "EG_ACS_ELEC",    "7.1.1",    7,    "electricitat",             "control",    1,
  "EG_EGY_CLEAN",   "7.1.2",    7,    "combustibles_nets",        "control",    1
)


# Estats membres de l'ONU (ISO 3166-1 alfa-3)
ESTATS_ONU <- c(
  "AFG","ALB","DZA","AND","AGO","ATG","ARG","ARM","AUS","AUT","AZE","BHS",
  "BHR","BGD","BRB","BLR","BEL","BLZ","BEN","BTN","BOL","BIH","BWA","BRA",
  "BRN","BGR","BFA","BDI","CPV","KHM","CMR","CAN","CAF","TCD","CHL","CHN",
  "COL","COM","COG","CRI","CIV","HRV","CUB","CYP","CZE","PRK","COD","DNK",
  "DJI","DMA","DOM","ECU","EGY","SLV","GNQ","ERI","EST","SWZ","ETH","FJI",
  "FIN","FRA","GAB","GMB","GEO","DEU","GHA","GRC","GRD","GTM","GIN","GNB",
  "GUY","HTI","HND","HUN","ISL","IND","IDN","IRN","IRQ","IRL","ISR","ITA",
  "JAM","JPN","JOR","KAZ","KEN","KIR","KWT","KGZ","LAO","LVA","LBN","LSO",
  "LBR","LBY","LIE","LTU","LUX","MDG","MWI","MYS","MDV","MLI","MLT","MHL",
  "MRT","MUS","MEX","FSM","MCO","MNG","MNE","MAR","MOZ","MMR","NAM","NRU",
  "NPL","NLD","NZL","NIC","NER","NGA","MKD","NOR","OMN","PAK","PLW","PAN",
  "PNG","PRY","PER","PHL","POL","PRT","QAT","KOR","MDA","ROU","RUS","RWA",
  "KNA","LCA","VCT","WSM","SMR","STP","SAU","SEN","SRB","SYC","SLE","SGP",
  "SVK","SVN","SLB","SOM","ZAF","SSD","ESP","LKA","SDN","SUR","SWE","CHE",
  "SYR","TJK","THA","TLS","TGO","TON","TTO","TUN","TUR","TKM","TUV","UGA",
  "UKR","ARE","GBR","TZA","USA","URY","UZB","VUT","VEN","VNM","YEM","ZMB",
  "ZWE"
)
stopifnot(length(unique(ESTATS_ONU)) == 193)


# Descàrrega amb dimensions (sexe, zona, tipus de producte, tipus d'informe...)
descarrega_serie_dim <- function(codi) {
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
        # flatten converteix les dimensions niades en columnes
        pag <- jsonlite::flatten(resp$data)
        cols <- c("series", "geoAreaCode", "geoAreaName", "timePeriodStart",
                  "value", grep("^dimensions\\.", names(pag), value = TRUE))
        trossos[[pagina]] <- pag[, intersect(cols, names(pag)), drop = FALSE]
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

dades_dim <- purrr::map(seleccio$serie, function(codi) {
  message("Descarregant ", codi, "...")
  descarrega_serie_dim(codi)
})
names(dades_dim) <- seleccio$serie


# Diagnòstic: dimensions amb més d'un valor per sèrie
resum_dimensions <- function(df, codi) {
  if (is.null(df)) return(NULL)
  cols <- grep("^dimensions\\.", names(df), value = TRUE)
  purrr::map_dfr(cols, function(col) {
    valors <- sort(unique(stats::na.omit(df[[col]])))
    if (length(valors) <= 1) return(NULL)
    tibble::tibble(serie = codi,
                   dimensio = sub("^dimensions\\.", "", col),
                   valors = paste(valors, collapse = " | "))
  })
}

dimensions <- purrr::imap_dfr(dades_dim, resum_dimensions)
readr::write_csv(dimensions, "outputs/tables/dimensions_series.csv")
print(dimensions, n = Inf, width = Inf)


# Selecció del valor agregat
# Reporting Type: es conserva "G" (estimació global comparable entre països).
# Resta de dimensions: es conserva la categoria total (_T, ALLAREA, ALP...).
CODIS_TOTAL <- c("_T", "ALLAREA", "BOTHSEX", "ALLAGE", "ALL", "TOTAL", "_Z",
                 "ALP")

tria_agregat <- function(df) {
  cols <- grep("^dimensions\\.", names(df), value = TRUE)
  for (col in cols) {
    valors <- unique(stats::na.omit(df[[col]]))
    if (length(valors) <= 1) next
    if (grepl("Reporting", col) && "G" %in% valors) {
      df <- df[df[[col]] %in% "G", ]
      next
    }
    total <- valors[toupper(valors) %in% CODIS_TOTAL]
    if (length(total) >= 1) df <- df[df[[col]] %in% total[1], ]
  }
  df
}

# Format llarg país-any; n_files > 1 indica una desagregació no resolta
prepara_serie <- function(df, codi) {
  if (is.null(df)) return(NULL)
  tria_agregat(df) |>
    dplyr::distinct() |>
    dplyr::mutate(
      any   = as.integer(timePeriodStart),
      iso3  = countrycode::countrycode(as.integer(geoAreaCode),
                                       origin = "un", destination = "iso3c",
                                       warn = FALSE),
      # "NaN" es tracta com a absent; parse_number elimina ">" o "<"
      valor = readr::parse_number(dplyr::na_if(as.character(value), "NaN"))
    ) |>
    dplyr::filter(iso3 %in% ESTATS_ONU,
                  any >= ANY_INICI, any <= ANY_FI,
                  !is.na(valor)) |>
    dplyr::group_by(iso3, any) |>
    dplyr::summarise(valor = mean(valor), n_files = dplyr::n(),
                     .groups = "drop") |>
    dplyr::mutate(serie = codi)
}

llarg <- purrr::imap_dfr(dades_dim, prepara_serie) |>
  dplyr::left_join(seleccio, by = "serie")

no_resoltes <- llarg |>
  dplyr::filter(n_files > 1) |>
  dplyr::distinct(serie)
if (nrow(no_resoltes) > 0) {
  warning("Sèries amb més d'una fila per país-any després de triar l'agregat: ",
          paste(no_resoltes$serie, collapse = ", "),
          ". Revisa outputs/tables/dimensions_series.csv.")
}


# Taula país-any sobre la graella completa de 193 estats x 24 anys
graella <- tidyr::expand_grid(iso3 = ESTATS_ONU,
                              any = ANY_INICI:ANY_FI)

ods_pais_any <- llarg |>
  dplyr::select(iso3, any, variable, valor) |>
  tidyr::pivot_wider(names_from = variable, values_from = valor) |>
  dplyr::right_join(graella, by = c("iso3", "any")) |>
  dplyr::mutate(pais = countrycode::countrycode(iso3, "iso3c", "country.name",
                                                warn = FALSE)) |>
  dplyr::relocate(iso3, pais, any) |>
  dplyr::arrange(iso3, any)

saveRDS(ods_pais_any, "data/processed/ods_pais_any.rds")
readr::write_csv(ods_pais_any, "data/processed/ods_pais_any.csv")
readr::write_csv(seleccio, "outputs/tables/seleccio_indicadors.csv")


# Cobertura sobre els 193 estats
n_cel <- length(ESTATS_ONU) * (ANY_FI - ANY_INICI + 1)

cobertura_sel <- llarg |>
  dplyr::group_by(variable, serie, indicador, tipus) |>
  dplyr::summarise(
    n_estats       = dplyr::n_distinct(iso3),
    any_min        = min(any),
    any_max        = max(any),
    cobertura_pct  = round(100 * dplyr::n() / n_cel, 1),
    max_files      = max(n_files),
    .groups = "drop"
  ) |>
  dplyr::arrange(tipus, dplyr::desc(cobertura_pct))

readr::write_csv(cobertura_sel, "outputs/tables/cobertura_seleccio.csv")
print(cobertura_sel, n = Inf, width = Inf)


# Patró de valors absents per indicador i any
absents <- ods_pais_any |>
  tidyr::pivot_longer(cols = dplyr::any_of(seleccio$variable),
                      names_to = "variable", values_to = "valor") |>
  dplyr::group_by(variable, any) |>
  dplyr::summarise(absents_pct = 100 * mean(is.na(valor)), .groups = "drop")

g <- ggplot2::ggplot(absents, ggplot2::aes(x = any, y = variable,
                                           fill = absents_pct)) +
  ggplot2::geom_tile() +
  ggplot2::scale_fill_viridis_c(direction = -1, limits = c(0, 100)) +
  ggplot2::labs(x = "Any", y = NULL, fill = "Absents (%)",
                title = "Valors absents per indicador i any",
                subtitle = "193 estats membres de l'ONU, 2000-2023") +
  ggplot2::theme_minimal()
ggplot2::ggsave("outputs/figures/absents_indicador_any.png", g,
                width = 9, height = 5, dpi = 300)
