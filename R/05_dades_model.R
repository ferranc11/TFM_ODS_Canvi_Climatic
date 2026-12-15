# 05_dades_model.R
# Construcció del conjunt de dades per a la modelització.
# Exclou de l'indicador de clorofil·la els estats de la mar Caspi, afegeix el
# PIB per càpita en PPA del Banc Mundial, calcula la transformació within de
# dues vies, compara les correlacions de Spearman amb totes les observacions i
# within, i comprova la caiguda de la mediana de renovables el 2019.
#
# Font    : World Development Indicators (Banc Mundial), NY.GDP.PCAP.PP.KD
# Entrades: data/processed/dades_imputades.rds
#           data/processed/dades_sense_imputar.rds
#           outputs/tables/seleccio_indicadors.csv
# Sortides: data/raw/wdi/pib_pc.rds
#           data/processed/dades_model.rds
#           data/processed/dades_model_sense_imp.rds
#           outputs/tables/cobertura_pib.csv
#           outputs/tables/comparacio_correlacions.csv
#           outputs/tables/renovables_2015_2022.csv
#           outputs/figures/correlacions_within.png


# Paquets
paquets <- c("dplyr", "tidyr", "purrr", "readr", "ggplot2", "zoo", "WDI")
nous <- paquets[!paquets %in% rownames(installed.packages())]
if (length(nous) > 0) install.packages(nous)
invisible(lapply(paquets, library, character.only = TRUE))


# Paràmetres
ANY_INICI <- 2005
ANY_FI    <- 2022
IND_PIB   <- "NY.GDP.PCAP.PP.KD"
DIR_WDI   <- "data/raw/wdi"
dir.create(DIR_WDI, recursive = TRUE, showWarnings = FALSE)

# Estats sense litoral de la mar Caspi (fora de l'àmbit de l'indicador 14.1.1)
ESTATS_CASPI <- c("AZE", "KAZ", "TKM")


# Dades
seleccio   <- readr::read_csv("outputs/tables/seleccio_indicadors.csv",
                              show_col_types = FALSE)
principals <- seleccio$variable[seleccio$tipus == "principal"]
sentit     <- rlang::set_names(seleccio$sentit, seleccio$variable)

dades_imp  <- readRDS("data/processed/dades_imputades.rds")
dades_brut <- readRDS("data/processed/dades_sense_imputar.rds")
ESTATS     <- unique(dades_imp$iso3)


# Exclusió dels estats de la Caspi
excloure_caspi <- function(df) {
  df$clorofila_desviacio[df$iso3 %in% ESTATS_CASPI] <- NA
  df
}
dades_imp  <- excloure_caspi(dades_imp)
dades_brut <- excloure_caspi(dades_brut)


# PIB per càpita (PPA, preus constants); es descarrega una vegada
fitxer_pib <- file.path(DIR_WDI, "pib_pc.rds")
if (!file.exists(fitxer_pib)) {
  pib_brut <- WDI::WDI(country = "all", indicator = IND_PIB,
                       start = ANY_INICI, end = ANY_FI, extra = FALSE)
  saveRDS(pib_brut, fitxer_pib)
}
pib_brut <- readRDS(fitxer_pib)

# Interpolació lineal dels buits interiors, com als indicadors dels ODS
interpola <- function(x, t) {
  if (sum(!is.na(x)) < 2) return(x)
  zoo::na.approx(x, x = t, na.rm = FALSE, rule = 1)
}

pib <- pib_brut |>
  dplyr::transmute(iso3 = iso3c, any = as.integer(year),
                   pib_pc = .data[[IND_PIB]]) |>
  dplyr::filter(iso3 %in% ESTATS) |>
  tidyr::complete(iso3 = ESTATS, any = ANY_INICI:ANY_FI) |>
  dplyr::arrange(iso3, any) |>
  dplyr::group_by(iso3) |>
  dplyr::mutate(pib_pc = interpola(pib_pc, any)) |>
  dplyr::ungroup() |>
  # El logaritme redueix l'asimetria i dona una interpretació relativa
  dplyr::mutate(log_pib_pc = log(pib_pc))

cobertura_pib <- pib |>
  dplyr::group_by(iso3) |>
  dplyr::summarise(anys_amb_dades = sum(!is.na(pib_pc)), .groups = "drop") |>
  dplyr::arrange(anys_amb_dades)
readr::write_csv(cobertura_pib, "outputs/tables/cobertura_pib.csv")

sense_pib <- cobertura_pib$iso3[cobertura_pib$anys_amb_dades == 0]
message("Estats amb PIB: ", sum(cobertura_pib$anys_amb_dades > 0), " de ",
        length(ESTATS))
message("Estats sense cap dada de PIB: ",
        ifelse(length(sense_pib) == 0, "cap", paste(sense_pib, collapse = ", ")))

dades_imp  <- dplyr::left_join(dades_imp,  pib, by = c("iso3", "any"))
dades_brut <- dplyr::left_join(dades_brut, pib, by = c("iso3", "any"))


# Transformació within de dues vies:
# x_w = x - mitjana de l'estat - mitjana de l'any + mitjana global
VARS_WITHIN <- c(principals, "anomalia_temperatura", "anomalia_precipitacio",
                 "temperatura", "precipitacio", "ghg_pc", "log_pib_pc")

within <- function(df, vars) {
  for (v in vars) {
    df <- df |>
      dplyr::group_by(iso3) |>
      dplyr::mutate(.m_estat = mean(.data[[v]], na.rm = TRUE)) |>
      dplyr::group_by(any) |>
      dplyr::mutate(.m_any = mean(.data[[v]], na.rm = TRUE)) |>
      dplyr::ungroup() |>
      dplyr::mutate(!!paste0(v, "_w") := .data[[v]] - .m_estat - .m_any +
                      mean(.data[[v]], na.rm = TRUE)) |>
      dplyr::select(-.m_estat, -.m_any)
  }
  df
}

dades_model <- within(dades_imp, VARS_WITHIN)
dades_model_sense_imp <- within(dades_brut, VARS_WITHIN)

saveRDS(dades_model, "data/processed/dades_model.rds")
saveRDS(dades_model_sense_imp, "data/processed/dades_model_sense_imp.rds")


# Correlacions de Spearman amb totes les observacions i within
EXPLICATIVES <- c("anomalia_temperatura", "anomalia_precipitacio", "ghg_pc",
                  "log_pib_pc")

orienta <- function(df, sufix = "") {
  for (v in principals) {
    col <- paste0(v, sufix)
    df[[col]] <- df[[col]] * sentit[[v]]
  }
  df
}

cor_spearman <- function(df, ys, xs) {
  purrr::map_dfr(ys, function(y) {
    purrr::map_dfr(xs, function(x) {
      ok <- stats::complete.cases(df[[y]], df[[x]])
      tibble::tibble(indicador = y, explicativa = x,
                     rho = stats::cor(df[[y]][ok], df[[x]][ok],
                                      method = "spearman"),
                     n = sum(ok))
    })
  })
}

d_or <- orienta(dades_model)
d_or <- orienta(d_or, "_w")

comparacio <- dplyr::bind_rows(
  cor_spearman(d_or, principals, EXPLICATIVES) |>
    dplyr::mutate(tipus = "totes les observacions"),
  cor_spearman(d_or, paste0(principals, "_w"), paste0(EXPLICATIVES, "_w")) |>
    dplyr::mutate(tipus = "within",
                  indicador = sub("_w$", "", indicador),
                  explicativa = sub("_w$", "", explicativa))
) |>
  dplyr::mutate(rho = round(rho, 2))

readr::write_csv(comparacio, "outputs/tables/comparacio_correlacions.csv")
print(tidyr::pivot_wider(comparacio, id_cols = c(indicador, explicativa),
                         names_from = tipus, values_from = rho), n = Inf)

g <- ggplot2::ggplot(comparacio,
                     ggplot2::aes(x = explicativa, y = indicador, fill = rho)) +
  ggplot2::geom_tile(colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", rho)), size = 3) +
  ggplot2::facet_wrap(~ tipus) +
  ggplot2::scale_fill_gradient2(low = "#B2182B", mid = "white",
                                high = "#2166AC", limits = c(-1, 1)) +
  ggplot2::labs(x = NULL, y = NULL, fill = "rho",
                title = "Correlacions de Spearman: totes les observacions i within",
                subtitle = "Indicadors orientats (un augment indica millora), 2005-2022") +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
ggplot2::ggsave("outputs/figures/correlacions_within.png", g,
                width = 10, height = 5.5, dpi = 300)


# Renovables 2015-2022: mediana de tots els estats i d'un conjunt fix d'estats
fix <- dades_brut |>
  dplyr::filter(any >= 2015) |>
  dplyr::group_by(iso3) |>
  dplyr::filter(all(!is.na(renovables))) |>
  dplyr::pull(iso3) |>
  unique()

renovables <- dades_brut |>
  dplyr::filter(any >= 2015) |>
  dplyr::group_by(any) |>
  dplyr::summarise(
    n_estats        = sum(!is.na(renovables)),
    mediana_tots    = stats::median(renovables, na.rm = TRUE),
    mediana_fix     = stats::median(renovables[iso3 %in% fix], na.rm = TRUE),
    .groups = "drop"
  )
readr::write_csv(renovables, "outputs/tables/renovables_2015_2022.csv")
message("Estats amb dades de renovables tots els anys 2015-2022: ", length(fix))
print(renovables)
