# 09_models_addicionals.R
# Models addicionals: Elastic Net i màquina de vectors de suport (SVR).
# Ajusta els hiperparàmetres dels dos models amb la mateixa validació temporal
# interna que 07_ajust_interpretacio.R (2005-2014 / 2015-2018), els reentrena
# amb 2005-2018 i els avalua amb 2019-2022. Compara els resultats amb els
# models de l'script 07 i desa els coeficients estandarditzats de l'Elastic
# Net. Els indicadors s'orienten (valor alt = millora).
#
# Entrades: data/processed/dades_model.rds
#           data/processed/dades_integrades.rds
#           outputs/tables/metriques_models_ajustats.csv
# Sortides: outputs/tables/ajust_models_addicionals.csv
#           outputs/tables/hiperparametres_models_addicionals.csv
#           outputs/tables/metriques_models_addicionals.csv
#           outputs/tables/metriques_tots_models.csv
#           outputs/tables/coeficients_elastic_net.csv
#           outputs/figures/metriques_tots_models.png
#           outputs/figures/coeficients_elastic_net.png


# Paquets
paquets <- c("dplyr", "tidyr", "tibble", "purrr", "readr", "ggplot2",
             "glmnet", "e1071")
falten <- paquets[!vapply(paquets, requireNamespace, logical(1), quietly = TRUE)]
if (length(falten) > 0) {
  stop("Falten paquets: ", paste(falten, collapse = ", "),
       ". Es poden instal·lar amb renv::install().")
}

dir.create("outputs/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

FITX_METR_07 <- "outputs/tables/metriques_models_ajustats.csv"
if (!file.exists(FITX_METR_07)) {
  stop("No es troba ", FITX_METR_07, ". Cal executar abans 07_ajust_interpretacio.R.")
}


# Paràmetres (els mateixos que a 07_ajust_interpretacio.R)
ANY_INICI       <- 2005
ANY_TALL_INTERN <- 2014
ANY_TALL        <- 2018
ANY_FI          <- 2022
LLAVOR          <- 2025
LLINDAR_R2      <- 0.05

SENTIT <- c(renovables               =  1,
            intensitat_energetica    = -1,
            consum_material_pc       = -1,
            estres_hidric            = -1,
            eficiencia_aigua         =  1,
            aigua_superficial_var    =  1,
            clorofila_desviacio      = -1,
            arees_marines_protegides =  1)
principals <- names(SENTIT)

EXPLICATIVES <- c("anomalia_temperatura", "anomalia_temperatura_lag1",
                  "anomalia_temperatura_m3",
                  "anomalia_precipitacio", "anomalia_precipitacio_lag1",
                  "anomalia_precipitacio_m3",
                  "ghg_pc", "log_pib_pc")

# Elastic Net: proporció de penalització L1 (alpha); per a cada alpha, glmnet
# recorre una seqüència de 100 valors de lambda (intensitat de la penalització)
GRAELLA_ALPHA <- c(0.1, 0.25, 0.5, 0.75, 0.9, 1)

# SVR amb nucli radial: cost, amplada del nucli (gamma) i marge epsilon
GRAELLA_SVR <- tidyr::expand_grid(cost    = c(0.1, 1, 10, 100),
                                  gamma   = c(0.001, 0.005, 0.01, 0.05, 0.125, 0.5),
                                  epsilon = c(0.1, 0.5))

# Models finals de l'script 07 que entren a la comparació
MODELS_07    <- c("Nul", "Lineal", "RF ajustat", "XGBoost ajustat")
ORDRE_MODELS <- c("Nul", "Lineal", "Elastic Net", "SVR",
                  "RF ajustat", "XGBoost ajustat")


# Dades (mateix procediment que a l'script 07)
clima <- readRDS("data/processed/dades_integrades.rds") |>
  dplyr::select(iso3, any, anomalia_temperatura, anomalia_precipitacio) |>
  dplyr::arrange(iso3, any) |>
  dplyr::group_by(iso3) |>
  dplyr::mutate(
    anomalia_temperatura_lag1  = dplyr::lag(anomalia_temperatura),
    anomalia_precipitacio_lag1 = dplyr::lag(anomalia_precipitacio),
    anomalia_temperatura_m3  = (anomalia_temperatura +
                                  dplyr::lag(anomalia_temperatura) +
                                  dplyr::lag(anomalia_temperatura, 2)) / 3,
    anomalia_precipitacio_m3 = (anomalia_precipitacio +
                                  dplyr::lag(anomalia_precipitacio) +
                                  dplyr::lag(anomalia_precipitacio, 2)) / 3
  ) |>
  dplyr::ungroup() |>
  dplyr::select(iso3, any, dplyr::ends_with("_lag1"), dplyr::ends_with("_m3"))

dades <- readRDS("data/processed/dades_model.rds") |>
  dplyr::select(iso3, any, dplyr::all_of(principals),
                anomalia_temperatura, anomalia_precipitacio,
                ghg_pc, log_pib_pc) |>
  dplyr::left_join(clima, by = c("iso3", "any")) |>
  dplyr::filter(any >= ANY_INICI, any <= ANY_FI)

for (v in principals) dades[[v]] <- SENTIT[[v]] * dades[[v]]


# Funcions auxiliars (transformació, mostra i mètriques com a l'script 07)
transforma <- function(df, vars, tall) {
  entrenament <- df$any <= tall
  any_c <- df$any - mean(df$any[entrenament])
  for (v in vars) {
    mitjanes <- tapply(df[[v]][entrenament], df$iso3[entrenament], mean, na.rm = TRUE)
    centrada <- df[[v]] - unname(mitjanes[df$iso3])
    ok <- entrenament & !is.na(centrada)
    pendent <- if (sum(ok) > 2) stats::coef(stats::lm(centrada[ok] ~ any_c[ok]))[2] else 0
    df[[paste0(v, "_t")]] <- as.numeric(centrada - pendent * any_c)
  }
  df
}

conjunt <- function(tall, fins) {
  dades |>
    dplyr::filter(any <= fins) |>
    transforma(c(principals, EXPLICATIVES), tall)
}

mostra <- function(df_t, v) {
  cols <- c(paste0(v, "_t"), paste0(EXPLICATIVES, "_t"))
  out <- as.data.frame(df_t)[, c("iso3", "any", cols)]
  names(out) <- c("iso3", "any", "y", EXPLICATIVES)
  out[stats::complete.cases(out), ]
}

metriques <- function(y, pred) {
  tibble::tibble(RMSE = sqrt(mean((y - pred)^2)),
                 MAE  = mean(abs(y - pred)),
                 R2   = 1 - sum((y - pred)^2) / sum((y - mean(y))^2))
}

rmse <- function(y, pred) if (is.null(pred)) NA_real_ else sqrt(mean((y - pred)^2))

segur <- function(expr, context = "") {
  tryCatch(expr, error = function(e) {
    warning("Error a ", context, ": ", conditionMessage(e), call. = FALSE)
    NULL
  })
}

# Elastic Net; glmnet estandarditza les explicatives abans d'ajustar
ajusta_en <- function(tr, alpha, lambda = NULL) {
  glmnet::glmnet(x = as.matrix(tr[, EXPLICATIVES]), y = as.numeric(tr$y),
                 family = "gaussian", alpha = alpha, lambda = lambda,
                 standardize = TRUE)
}

# Reentrenament amb una seqüència decreixent que acaba en la lambda triada
prediu_en <- function(tr, te, alpha, lambda) {
  segur({
    m <- ajusta_en(tr, alpha, lambda = lambda * c(100, 30, 10, 3, 1))
    as.numeric(stats::predict(m, newx = as.matrix(te[, EXPLICATIVES]), s = lambda))
  }, "Elastic Net")
}

# SVR d'èpsilon amb nucli radial; svm() estandarditza explicatives i objectiu
ajusta_svr <- function(tr, cost, gamma, epsilon) {
  e1071::svm(y ~ ., data = tr[, c("y", EXPLICATIVES)],
             type = "eps-regression", kernel = "radial",
             cost = cost, gamma = gamma, epsilon = epsilon)
}

prediu_svr <- function(tr, te, cost, gamma, epsilon) {
  segur({
    m <- ajusta_svr(tr, cost, gamma, epsilon)
    as.numeric(stats::predict(m, newdata = te[, EXPLICATIVES]))
  }, "SVR")
}


# Ajust d'hiperparàmetres (entrenament 2005-2014, validació 2015-2018)
intern <- conjunt(tall = ANY_TALL_INTERN, fins = ANY_TALL)

ajust <- purrr::map_dfr(principals, function(v) {
  m  <- mostra(intern, v)
  tr <- m[m$any <= ANY_TALL_INTERN, ]
  va <- m[m$any >  ANY_TALL_INTERN, ]

  # Per a cada alpha s'avaluen totes les lambdes de la seqüència
  en <- purrr::map_dfr(GRAELLA_ALPHA, function(alpha) {
    f <- segur(ajusta_en(tr, alpha), "Elastic Net")
    if (is.null(f)) return(NULL)
    pred <- stats::predict(f, newx = as.matrix(va[, EXPLICATIVES]))
    tibble::tibble(model = "Elastic Net", alpha = alpha, lambda = f$lambda,
                   RMSE_validacio = sqrt(colMeans((va$y - pred)^2)))
  })

  svr <- purrr::pmap_dfr(GRAELLA_SVR, function(cost, gamma, epsilon) {
    tibble::tibble(model = "SVR", cost = cost, gamma = gamma, epsilon = epsilon,
                   RMSE_validacio = rmse(va$y, prediu_svr(tr, va, cost, gamma, epsilon)))
  })

  dplyr::bind_rows(en, svr) |>
    dplyr::mutate(indicador = v, n_entrenament = nrow(tr), n_validacio = nrow(va),
                  .before = 1)
})
readr::write_csv(ajust, "outputs/tables/ajust_models_addicionals.csv")

# Millor combinació (RMSE de validació mínim) per indicador i model
seleccionats <- ajust |>
  dplyr::filter(!is.na(RMSE_validacio)) |>
  dplyr::group_by(indicador, model) |>
  dplyr::slice_min(RMSE_validacio, n = 1, with_ties = FALSE) |>
  dplyr::ungroup()
readr::write_csv(seleccionats, "outputs/tables/hiperparametres_models_addicionals.csv")

parametres <- function(v, nom_model) {
  p <- seleccionats[seleccionats$indicador == v & seleccionats$model == nom_model, ]
  if (nrow(p) == 0) NULL else p
}


# Reentrenament (2005-2018) i avaluació (2019-2022)
final <- conjunt(tall = ANY_TALL, fins = ANY_FI)

metr <- purrr::map_dfr(principals, function(v) {
  m  <- mostra(final, v)
  tr <- m[m$any <= ANY_TALL, ]
  te <- m[m$any >  ANY_TALL, ]
  pen <- parametres(v, "Elastic Net")
  psv <- parametres(v, "SVR")

  preds <- list(
    "Elastic Net" = if (!is.null(pen)) prediu_en(tr, te, pen$alpha, pen$lambda),
    "SVR"         = if (!is.null(psv)) prediu_svr(tr, te, psv$cost, psv$gamma, psv$epsilon)
  ) |> purrr::compact()

  purrr::imap_dfr(preds, function(p, nom) {
    metriques(te$y, p) |>
      dplyr::mutate(indicador = v, model = nom, n_entrenament = nrow(tr),
                    n_test = nrow(te), .before = 1)
  })
})
readr::write_csv(metr, "outputs/tables/metriques_models_addicionals.csv")

# Comparació amb els models finals de l'script 07
tots <- readr::read_csv(FITX_METR_07, show_col_types = FALSE) |>
  dplyr::filter(model %in% MODELS_07) |>
  dplyr::bind_rows(metr) |>
  dplyr::mutate(model = factor(model, levels = ORDRE_MODELS)) |>
  dplyr::arrange(indicador, model)
readr::write_csv(tots, "outputs/tables/metriques_tots_models.csv")

g_metr <- tots |>
  dplyr::filter(model != "Nul") |>
  dplyr::mutate(model = factor(model, levels = rev(ORDRE_MODELS[-1])),
                indicador = stats::reorder(indicador, R2, FUN = max)) |>
  ggplot2::ggplot(ggplot2::aes(x = indicador, y = R2, fill = model)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.85), width = 0.8) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.3) +
  ggplot2::geom_hline(yintercept = LLINDAR_R2, linetype = "dashed", linewidth = 0.3) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("Lineal" = "#9E9E9E",
                                        "Elastic Net" = "#66C2A5",
                                        "SVR" = "#8DA0CB",
                                        "RF ajustat" = "#2C7FB8",
                                        "XGBoost ajustat" = "#E6550D"),
                             guide = ggplot2::guide_legend(reverse = TRUE)) +
  ggplot2::labs(x = NULL, y = expression(R^2 ~ "de prova (2019-2022)"), fill = "Model",
                title = "Rendiment de tots els models ajustats",
                subtitle = paste0("Línia discontínua: llindar d'interpretació (R2 = ",
                                  LLINDAR_R2, ")")) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave("outputs/figures/metriques_tots_models.png", g_metr,
                width = 9, height = 7, dpi = 300, bg = "white")


# Coeficients de l'Elastic Net reentrenat (2005-2018); beta = canvi de
# l'indicador, en desviacions típiques, per un augment d'1 DT de l'explicativa
coefs <- purrr::map_dfr(principals, function(v) {
  pen <- parametres(v, "Elastic Net")
  if (is.null(pen)) return(NULL)
  m  <- mostra(final, v)
  tr <- m[m$any <= ANY_TALL, ]
  f  <- ajusta_en(tr, pen$alpha, lambda = pen$lambda * c(100, 30, 10, 3, 1))
  b  <- as.matrix(stats::coef(f, s = pen$lambda))[EXPLICATIVES, 1]
  tibble::tibble(indicador  = v,
                 alpha      = pen$alpha,
                 lambda     = pen$lambda,
                 variable   = EXPLICATIVES,
                 coeficient = unname(b),
                 beta       = unname(b) * vapply(EXPLICATIVES, function(x) stats::sd(tr[[x]]),
                                                 numeric(1)) / stats::sd(tr$y),
                 eliminada  = unname(b) == 0)
})
readr::write_csv(coefs, "outputs/tables/coeficients_elastic_net.csv")

# Indicadors interpretables: algun model final supera el llindar de R2
interpretables <- tots |>
  dplyr::filter(model != "Nul") |>
  dplyr::group_by(indicador) |>
  dplyr::summarise(R2_max = max(R2), .groups = "drop") |>
  dplyr::filter(R2_max >= LLINDAR_R2)

g_coef <- coefs |>
  dplyr::filter(indicador %in% interpretables$indicador) |>
  dplyr::mutate(variable = factor(variable, levels = rev(EXPLICATIVES)),
                estat = ifelse(eliminada, "Coeficient zero", "Coeficient no nul")) |>
  ggplot2::ggplot(ggplot2::aes(x = beta, y = variable, colour = estat)) +
  ggplot2::geom_vline(xintercept = 0, linewidth = 0.3) +
  ggplot2::geom_segment(ggplot2::aes(x = 0, xend = beta, yend = variable)) +
  ggplot2::geom_point(size = 2) +
  ggplot2::facet_wrap(~ indicador, scales = "free_x") +
  ggplot2::scale_colour_manual(values = c("Coeficient no nul" = "#1f78b4",
                                          "Coeficient zero" = "grey60")) +
  ggplot2::labs(x = "Coeficient estandarditzat (beta, indicador orientat)",
                y = NULL, colour = NULL,
                title = "Coeficients de l'Elastic Net",
                subtitle = "Valors positius: l'explicativa s'associa a una millora de l'indicador") +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave("outputs/figures/coeficients_elastic_net.png", g_coef,
                width = 10, height = 6, dpi = 300, bg = "white")


# Resum de resultats
cat("\n=== Hiperparàmetres seleccionats (validació 2015-2018) ===\n")
print(seleccionats |>
        dplyr::select(indicador, model, alpha, lambda, cost, gamma, epsilon,
                      RMSE_validacio),
      n = Inf, width = Inf)

cat("\n=== R2 de prova (2019-2022) de tots els models ===\n")
print(tots |>
        dplyr::select(indicador, model, R2) |>
        dplyr::mutate(R2 = round(R2, 3)) |>
        tidyr::pivot_wider(names_from = model, values_from = R2),
      n = Inf, width = Inf)

cat("\n=== Coeficients estandarditzats de l'Elastic Net (indicadors interpretables) ===\n")
print(coefs |>
        dplyr::filter(indicador %in% interpretables$indicador) |>
        dplyr::select(indicador, variable, beta) |>
        dplyr::mutate(beta = round(beta, 3)) |>
        tidyr::pivot_wider(names_from = indicador, values_from = beta),
      n = Inf, width = Inf)
