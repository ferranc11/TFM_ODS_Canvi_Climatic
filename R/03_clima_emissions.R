# 03_clima_emissions.R
# Integració de les variables climàtiques i d'emissions.
# Afegeix a la taula país-any dels ODS la temperatura i la precipitació anuals
# d'ERA5 (CCKP del Banc Mundial), les seves anomalies respecte de 1991-2020 i
# les emissions de gasos d'efecte hivernacle totals i per càpita d'EDGAR.
#
# Fonts   : CCKP API, https://cckpapi.worldbank.org (ERA5 0.25°, 1950-2022)
#           EDGAR, https://edgar.jrc.ec.europa.eu/report_2025
# Entrades: data/processed/ods_pais_any.rds
# Sortides: data/raw/clima/<variable>.json
#           data/raw/edgar/EDGAR_2025_GHG_booklet_2025.xlsx
#           data/processed/dades_integrades.rds / .csv
#           outputs/tables/cobertura_clima_emissions.csv
#           outputs/figures/anomalia_temperatura.png


# Paquets
paquets <- c("jsonlite", "dplyr", "tidyr", "purrr", "readr", "readxl",
             "ggplot2")
nous <- paquets[!paquets %in% rownames(installed.packages())]
if (length(nous) > 0) install.packages(nous)
invisible(lapply(paquets, library, character.only = TRUE))


# Paràmetres
options(timeout = 300)
DIR_CLIMA  <- "data/raw/clima"
DIR_EDGAR  <- "data/raw/edgar"
REF_INICI  <- 1991   # període de referència climàtic (normal OMM)
REF_FI     <- 2020

# Sèries anuals d'ERA5 a l'API del CCKP (%s = variable)
URL_CCKP <- paste0(
  "https://cckpapi.worldbank.org/cckp/v1/",
  "era5-x0.25_timeseries_%s_timeseries_annual_1950-2022_mean_",
  "historical_era5_x0.25_mean/all_countries?_format=json"
)
URL_EDGAR  <- "https://edgar.jrc.ec.europa.eu/booklet/EDGAR_2025_GHG_booklet_2025.xlsx"
FITX_EDGAR <- file.path(DIR_EDGAR, "EDGAR_2025_GHG_booklet_2025.xlsx")

dir.create(DIR_CLIMA, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_EDGAR, recursive = TRUE, showWarnings = FALSE)


# Dades dels ODS
ods_pais_any <- readRDS("data/processed/ods_pais_any.rds")
ESTATS <- unique(ods_pais_any$iso3)


# Variables climàtiques: tas (temperatura, °C) i pr (precipitació, mm)
obte_cckp <- function(variable) {
  fitxer <- file.path(DIR_CLIMA, paste0(variable, ".json"))
  if (!file.exists(fitxer)) {
    url <- sprintf(URL_CCKP, variable)
    ok <- tryCatch({
      utils::download.file(url, fitxer, mode = "wb", quiet = TRUE)
      TRUE
    }, error = function(e) FALSE)
    if (!ok) {
      unlink(fitxer)
      stop("No s'ha pogut descarregar '", variable, "' del CCKP. URL: ", url)
    }
  }

  resp <- jsonlite::fromJSON(fitxer, simplifyVector = FALSE)
  if (is.null(resp$data) || length(resp$data) == 0) {
    utils::str(resp, max.level = 2)
    stop("La resposta del CCKP per a '", variable,
         "' no té l'estructura esperada (vegeu l'estructura impresa).")
  }

  # Un element per país; la clau de cada valor comença amb l'any
  purrr::imap_dfr(resp$data, function(valors, iso3) {
    tibble::tibble(
      iso3  = iso3,
      any   = as.integer(substr(names(valors), 1, 4)),
      valor = as.numeric(unlist(valors))
    )
  })
}

clima <- dplyr::full_join(
  obte_cckp("tas") |> dplyr::rename(temperatura = valor),
  obte_cckp("pr")  |> dplyr::rename(precipitacio = valor),
  by = c("iso3", "any")
) |>
  dplyr::filter(iso3 %in% ESTATS)

# Anomalies respecte de 1991-2020: temperatura en °C, precipitació en %
clima <- clima |>
  dplyr::group_by(iso3) |>
  dplyr::mutate(
    ref_temp = mean(temperatura[any >= REF_INICI & any <= REF_FI], na.rm = TRUE),
    ref_prec = mean(precipitacio[any >= REF_INICI & any <= REF_FI], na.rm = TRUE),
    anomalia_temperatura  = temperatura - ref_temp,
    anomalia_precipitacio = 100 * (precipitacio - ref_prec) / ref_prec
  ) |>
  dplyr::ungroup() |>
  dplyr::select(-ref_temp, -ref_prec)


# Emissions (EDGAR): un full per indicador, una fila per país i una columna per any
if (!file.exists(FITX_EDGAR)) {
  ok <- tryCatch({
    utils::download.file(URL_EDGAR, FITX_EDGAR, mode = "wb", quiet = TRUE)
    TRUE
  }, error = function(e) FALSE)
  if (!ok) {
    unlink(FITX_EDGAR)
    stop("No s'ha pogut descarregar el fitxer d'EDGAR. Descarrega'l des de ",
         URL_EDGAR, " i desa'l a ", FITX_EDGAR)
  }
}

fulls <- readxl::excel_sheets(FITX_EDGAR)
message("Fulls del fitxer d'EDGAR: ", paste(fulls, collapse = ", "))

llegeix_edgar <- function(patro, nom) {
  full <- grep(patro, fulls, value = TRUE, ignore.case = TRUE)[1]
  if (is.na(full)) stop("No s'ha trobat cap full que coincideixi amb '",
                        patro, "'.")
  # La capçalera es localitza per la cel·la "Country Code"
  brut <- readxl::read_excel(FITX_EDGAR, sheet = full, col_names = FALSE,
                             .name_repair = "minimal")
  fila_cap <- which(apply(brut, 1, function(r) any(grepl("Country Code", r))))[1]
  taula <- readxl::read_excel(FITX_EDGAR, sheet = full, skip = fila_cap - 1)
  col_iso <- grep("Country Code", names(taula), value = TRUE)[1]
  cols_any <- grep("^[0-9]{4}$", names(taula), value = TRUE)

  taula |>
    dplyr::select(iso3 = dplyr::all_of(col_iso), dplyr::all_of(cols_any)) |>
    tidyr::pivot_longer(-iso3, names_to = "any", values_to = nom) |>
    dplyr::mutate(any = as.integer(any)) |>
    dplyr::filter(iso3 %in% ESTATS)
}

# ghg_total en Mt CO2eq (sense LULUCF); ghg_pc en t CO2eq per habitant
emissions <- dplyr::full_join(
  llegeix_edgar("totals", "ghg_total"),
  llegeix_edgar("per_capita", "ghg_pc"),
  by = c("iso3", "any")
)


# Integració pel codi ISO3
dades_integrades <- ods_pais_any |>
  dplyr::left_join(clima, by = c("iso3", "any")) |>
  dplyr::left_join(emissions, by = c("iso3", "any"))

saveRDS(dades_integrades, "data/processed/dades_integrades.rds")
readr::write_csv(dades_integrades, "data/processed/dades_integrades.csv")


# Cobertura de les noves variables i estats sense correspondència
vars_noves <- c("temperatura", "precipitacio", "anomalia_temperatura",
                "anomalia_precipitacio", "ghg_total", "ghg_pc")

cobertura <- dades_integrades |>
  tidyr::pivot_longer(dplyr::all_of(vars_noves), names_to = "variable",
                      values_to = "valor") |>
  dplyr::filter(!is.na(valor)) |>
  dplyr::group_by(variable) |>
  dplyr::summarise(n_estats = dplyr::n_distinct(iso3),
                   any_min = min(any), any_max = max(any),
                   .groups = "drop")

readr::write_csv(cobertura, "outputs/tables/cobertura_clima_emissions.csv")
print(cobertura)

sense_clima <- setdiff(ESTATS, clima$iso3)
sense_emissions <- setdiff(ESTATS, emissions$iso3)
message("Estats sense dades climàtiques: ",
        ifelse(length(sense_clima) == 0, "cap", paste(sense_clima, collapse = ", ")))
message("Estats sense dades d'emissions: ",
        ifelse(length(sense_emissions) == 0, "cap", paste(sense_emissions, collapse = ", ")))


# Evolució de l'anomalia de temperatura (mediana i interval interquartílic)
evolucio <- clima |>
  dplyr::filter(any >= 2000) |>
  dplyr::group_by(any) |>
  dplyr::summarise(
    mediana = stats::median(anomalia_temperatura, na.rm = TRUE),
    p25 = stats::quantile(anomalia_temperatura, 0.25, na.rm = TRUE),
    p75 = stats::quantile(anomalia_temperatura, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

g <- ggplot2::ggplot(evolucio, ggplot2::aes(x = any)) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey50") +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = p25, ymax = p75),
                       fill = "#E8A33D", alpha = 0.3) +
  ggplot2::geom_line(ggplot2::aes(y = mediana), colour = "#C0392B",
                     linewidth = 1) +
  ggplot2::labs(x = "Any", y = "Anomalia de temperatura (°C)",
                title = "Anomalia de temperatura respecte de 1991-2020",
                subtitle = "Mediana dels estats i interval interquartílic (ERA5)") +
  ggplot2::theme_minimal()
ggplot2::ggsave("outputs/figures/anomalia_temperatura.png", g,
                width = 8, height = 5, dpi = 300)
