# 04_preparacio.R
# Preparació de les dades i anàlisi exploratòria inicial.
# Limita el període al 2005-2022, comprova que els absents dels indicadors
# marins corresponen als estats sense litoral, imputa els absents esporàdics
# (interpolació lineal i missForest), orienta els indicadors i genera
# l'evolució dels indicadors i les correlacions de Spearman.
#
# Entrades: data/processed/dades_integrades.rds
#           outputs/tables/seleccio_indicadors.csv
# Sortides: data/processed/dades_sense_imputar.rds
#           data/processed/dades_imputades.rds
#           data/processed/metode_imputacio.rds
#           outputs/tables/absents_litoral.csv
#           outputs/tables/resum_imputacio.csv
#           outputs/figures/evolucio_indicadors.png
#           outputs/figures/correlacions.png


# Paquets
paquets <- c("dplyr", "tidyr", "purrr", "readr", "ggplot2", "zoo",
             "missForest", "countrycode")
nous <- paquets[!paquets %in% rownames(installed.packages())]
if (length(nous) > 0) install.packages(nous)
invisible(lapply(paquets, library, character.only = TRUE))


# Paràmetres
ANY_INICI    <- 2005
ANY_FI       <- 2022
MIN_OBS_PROP <- 0.5   # proporció mínima d'anys observats per imputar
LLAVOR       <- 2025

# Estats membres de l'ONU sense litoral (43)
SENSE_LITORAL <- c(
  "AFG","AND","ARM","AUT","AZE","BDI","BFA","BLR","BOL","BTN","BWA","CAF",
  "CHE","CZE","ETH","HUN","KAZ","KGZ","LAO","LIE","LSO","LUX","MDA","MKD",
  "MLI","MNG","MWI","NER","NPL","PRY","RWA","SMR","SRB","SSD","SVK","SWZ",
  "TCD","TJK","TKM","UGA","UZB","ZMB","ZWE"
)
stopifnot(length(SENSE_LITORAL) == 43)


# Dades
seleccio <- readr::read_csv("outputs/tables/seleccio_indicadors.csv",
                            show_col_types = FALSE)

VARS_ODS     <- seleccio$variable
VARS_MARINES <- c("clorofila_desviacio", "arees_marines_protegides")
VARS_CLIMA   <- c("temperatura", "precipitacio", "anomalia_temperatura",
                  "anomalia_precipitacio")
VARS_EMIS    <- c("ghg_total", "ghg_pc")
VARS_TOTES   <- c(VARS_ODS, VARS_CLIMA, VARS_EMIS)

dades <- readRDS("data/processed/dades_integrades.rds") |>
  dplyr::filter(any >= ANY_INICI, any <= ANY_FI) |>
  dplyr::arrange(iso3, any)

saveRDS(dades, "data/processed/dades_sense_imputar.rds")
n_anys <- ANY_FI - ANY_INICI + 1


# Percentatge d'absents dels indicadors marins segons si l'estat té litoral
absents_litoral <- dades |>
  dplyr::mutate(litoral = ifelse(iso3 %in% SENSE_LITORAL,
                                 "Sense litoral", "Amb litoral")) |>
  tidyr::pivot_longer(dplyr::all_of(VARS_MARINES), names_to = "variable",
                      values_to = "valor") |>
  dplyr::group_by(variable, litoral) |>
  dplyr::summarise(absents_pct = round(100 * mean(is.na(valor)), 1),
                   .groups = "drop")

readr::write_csv(absents_litoral, "outputs/tables/absents_litoral.csv")
print(absents_litoral)


# Cel·les imputables: estat amb prou anys observats i absent no estructural
proporcio_obs <- dades |>
  dplyr::group_by(iso3) |>
  dplyr::summarise(dplyr::across(dplyr::all_of(VARS_TOTES),
                                 ~ mean(!is.na(.x))),
                   .groups = "drop")

es_imputable <- function(var) {
  ok <- proporcio_obs$iso3[proporcio_obs[[var]] >= MIN_OBS_PROP]
  if (var %in% VARS_MARINES) ok <- setdiff(ok, SENSE_LITORAL)
  dades$iso3 %in% ok & is.na(dades[[var]])
}
imputable <- purrr::map_dfc(rlang::set_names(VARS_TOTES), es_imputable)


# Pas 1: interpolació lineal dels buits interiors (sense extrapolar)
interpola <- function(x, t) {
  if (sum(!is.na(x)) < 2) return(x)
  zoo::na.approx(x, x = t, na.rm = FALSE, rule = 1)
}

interpolades <- dades |>
  dplyr::group_by(iso3) |>
  dplyr::mutate(dplyr::across(dplyr::all_of(VARS_TOTES),
                              ~ interpola(.x, any))) |>
  dplyr::ungroup()


# Pas 2: missForest per als absents dels extrems, amb any i continent
set.seed(LLAVOR)
entrada_mf <- interpolades |>
  dplyr::mutate(continent = factor(countrycode::countrycode(
    iso3, "iso3c", "continent", warn = FALSE))) |>
  dplyr::select(any, continent, dplyr::all_of(VARS_TOTES)) |>
  as.data.frame()

mf <- missForest::missForest(entrada_mf, verbose = FALSE)
message("Error out-of-bag de missForest (NRMSE): ", round(mf$OOBerror[1], 3))


# Combinació: observat > interpolat > missForest; es registra l'origen
dades_imputades <- dades
metode <- dades |> dplyr::select(iso3, any)

for (v in VARS_TOTES) {
  obs  <- dades[[v]]
  intp <- interpolades[[v]]
  mfv  <- mf$ximp[[v]]
  imp  <- imputable[[v]]

  dades_imputades[[v]] <- dplyr::case_when(
    !is.na(obs)          ~ obs,
    imp & !is.na(intp)   ~ intp,
    imp                  ~ mfv,
    TRUE                 ~ NA_real_
  )
  metode[[v]] <- dplyr::case_when(
    !is.na(obs)          ~ "observat",
    imp & !is.na(intp)   ~ "interpolat",
    imp                  ~ "missForest",
    TRUE                 ~ "absent"
  )
}

saveRDS(dades_imputades, "data/processed/dades_imputades.rds")
saveRDS(metode, "data/processed/metode_imputacio.rds")

resum_imputacio <- metode |>
  tidyr::pivot_longer(-c(iso3, any), names_to = "variable",
                      values_to = "metode") |>
  dplyr::count(variable, metode) |>
  tidyr::pivot_wider(names_from = metode, values_from = n, values_fill = 0) |>
  dplyr::mutate(variable = factor(variable, levels = VARS_TOTES)) |>
  dplyr::arrange(variable)

readr::write_csv(resum_imputacio, "outputs/tables/resum_imputacio.csv")
print(resum_imputacio, n = Inf)


# Orientació (només per a l'exploració): un augment indica millora
sentit <- rlang::set_names(seleccio$sentit, seleccio$variable)
principals <- seleccio$variable[seleccio$tipus == "principal"]

orientades <- dades_imputades
for (v in VARS_ODS) orientades[[v]] <- orientades[[v]] * sentit[[v]]


# Evolució: mediana anual dels estats en unitats originals
evolucio <- dades_imputades |>
  tidyr::pivot_longer(dplyr::all_of(principals), names_to = "variable",
                      values_to = "valor") |>
  dplyr::group_by(variable, any) |>
  dplyr::summarise(mediana = stats::median(valor, na.rm = TRUE),
                   .groups = "drop")

g1 <- ggplot2::ggplot(evolucio, ggplot2::aes(x = any, y = mediana)) +
  ggplot2::geom_line(colour = "#2C7FB8", linewidth = 0.9) +
  ggplot2::facet_wrap(~ variable, scales = "free_y", ncol = 4) +
  ggplot2::labs(x = "Any", y = "Mediana dels estats",
                title = "Evolució dels indicadors ambientals principals",
                subtitle = "Mediana anual dels estats, 2005-2022 (unitats originals)") +
  ggplot2::theme_minimal()
ggplot2::ggsave("outputs/figures/evolucio_indicadors.png", g1,
                width = 11, height = 5.5, dpi = 300)


# Correlacions de Spearman amb els indicadors orientats
vars_cor <- c(principals, "anomalia_temperatura", "anomalia_precipitacio",
              "ghg_pc")

matriu <- stats::cor(orientades[, vars_cor], method = "spearman",
                     use = "pairwise.complete.obs")

cor_llarg <- as.data.frame(as.table(matriu)) |>
  stats::setNames(c("var1", "var2", "rho"))

g2 <- ggplot2::ggplot(cor_llarg, ggplot2::aes(x = var1, y = var2, fill = rho)) +
  ggplot2::geom_tile(colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", rho)), size = 3) +
  ggplot2::scale_fill_gradient2(low = "#B2182B", mid = "white",
                                high = "#2166AC", limits = c(-1, 1)) +
  ggplot2::labs(x = NULL, y = NULL, fill = "rho",
                title = "Correlacions de Spearman",
                subtitle = "Indicadors orientats (un augment indica millora), 2005-2022") +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
ggplot2::ggsave("outputs/figures/correlacions.png", g2,
                width = 9, height = 8, dpi = 300)
