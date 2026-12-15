# 06_models.R
# Entrenament i avaluació dels models.
# Per a cada indicador principal, compara una referència nul·la, una regressió
# lineal, un bosc aleatori (ranger) i XGBoost sobre la variació dins de cada
# estat, amb validació temporal (entrenament 2005-2018, prova 2019-2022), amb
# les dades imputades i sense imputar.
#
# Entrades: data/processed/dades_model.rds
#           data/processed/dades_model_sense_imp.rds
#           data/processed/dades_integrades.rds
#           outputs/tables/seleccio_indicadors.csv
# Sortides: outputs/tables/metriques_models.csv
#           outputs/tables/coeficients_lineal.csv
#           outputs/tables/importancia_shap.csv
#           outputs/tables/mostra_models.csv
#           outputs/figures/metriques_models.png
#           outputs/figures/importancia_shap.png


# Paquets
paquets <- c("dplyr", "tidyr", "purrr", "readr", "ggplot2", "ranger",
             "xgboost")
nous <- paquets[!paquets %in% rownames(installed.packages())]
if (length(nous) > 0) install.packages(nous)
invisible(lapply(paquets, library, character.only = TRUE))


# Paràmetres
ANY_INICI <- 2005
ANY_TALL  <- 2018   # darrer any d'entrenament
ANY_FI    <- 2022
LLAVOR    <- 2025

# Hiperparàmetres fixos i moderats (l'ajust es fa a 07_ajust_interpretacio.R)
PARAM_RF  <- list(num.trees = 500, min.node.size = 5)
PARAM_XGB <- list(objective = "reg:squarederror", eta = 0.05, max_depth = 4,
                  subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 5)
NROUNDS   <- 300


# Dades
seleccio   <- readr::read_csv("outputs/tables/seleccio_indicadors.csv",
                              show_col_types = FALSE)
principals <- seleccio$variable[seleccio$tipus == "principal"]

# Anomalies climàtiques amb retard (_lag1) i mitjana de tres anys (_m3)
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

EXPLICATIVES <- c("anomalia_temperatura", "anomalia_temperatura_lag1",
                  "anomalia_temperatura_m3", "anomalia_precipitacio",
                  "anomalia_precipitacio_lag1", "anomalia_precipitacio_m3",
                  "ghg_pc", "log_pib_pc")

prepara <- function(df) {
  df |>
    dplyr::select(iso3, any, dplyr::all_of(principals), anomalia_temperatura,
                  anomalia_precipitacio, ghg_pc, log_pib_pc) |>
    dplyr::left_join(clima, by = c("iso3", "any")) |>
    dplyr::filter(any >= ANY_INICI, any <= ANY_FI)
}

conjunts <- list(
  imputades     = prepara(readRDS("data/processed/dades_model.rds")),
  sense_imputar = prepara(readRDS("data/processed/dades_model_sense_imp.rds"))
)


# Transformació within sense fuites: resta la mitjana de l'estat i una
# tendència lineal comuna, estimades només amb els anys d'entrenament
transforma <- function(df, vars) {
  entrenament <- df$any <= ANY_TALL
  for (v in vars) {
    mitjanes <- tapply(df[[v]][entrenament], df$iso3[entrenament],
                       mean, na.rm = TRUE)
    centrada <- df[[v]] - unname(mitjanes[df$iso3])
    any_c    <- df$any - mean(df$any[entrenament])
    ok       <- entrenament & !is.na(centrada)
    pendent  <- if (sum(ok) > 2) stats::coef(stats::lm(centrada[ok] ~ any_c[ok]))[2] else 0
    df[[paste0(v, "_t")]] <- centrada - pendent * any_c
  }
  df
}


# Mètriques sobre la variable transformada (R2 negatiu: pitjor que la mitjana)
metriques <- function(y, pred) {
  tibble::tibble(
    RMSE = sqrt(mean((y - pred)^2)),
    MAE  = mean(abs(y - pred)),
    R2   = 1 - sum((y - pred)^2) / sum((y - mean(y))^2)
  )
}


# Entrena i avalua els quatre models per a un indicador i un conjunt de dades
entrena_indicador <- function(df, indicador, conjunt) {
  y_col <- paste0(indicador, "_t")
  x_col <- paste0(EXPLICATIVES, "_t")

  d <- df[stats::complete.cases(df[, c(y_col, x_col)]), ]
  tr <- d[d$any <= ANY_TALL, ]
  te <- d[d$any >  ANY_TALL, ]
  if (nrow(tr) < 50 || nrow(te) < 20) return(NULL)

  x_tr <- as.matrix(as.data.frame(tr)[, x_col]); colnames(x_tr) <- EXPLICATIVES
  x_te <- as.matrix(as.data.frame(te)[, x_col]); colnames(x_te) <- EXPLICATIVES
  y_tr <- as.numeric(tr[[y_col]])
  y_te <- as.numeric(te[[y_col]])
  df_tr <- data.frame(y = y_tr, x_tr)
  df_te <- data.frame(x_te)

  # Si un model falla, es registra l'avís i les prediccions queden com a NA
  segur <- function(expr, nom_model) {
    tryCatch(expr, error = function(e) {
      warning(nom_model, " (", indicador, ", ", conjunt, "): ",
              conditionMessage(e))
      NULL
    })
  }

  # Referència nul·la
  pred_nul <- rep(0, length(y_te))

  # Regressió lineal
  lineal <- stats::lm(y ~ ., data = df_tr)
  pred_lin <- stats::predict(lineal, newdata = df_te)

  # Bosc aleatori
  rf <- segur(ranger::ranger(y ~ ., data = df_tr,
                             num.trees = PARAM_RF$num.trees,
                             min.node.size = PARAM_RF$min.node.size,
                             importance = "permutation", seed = LLAVOR),
              "Bosc aleatori")
  pred_rf <- if (is.null(rf)) rep(NA_real_, length(y_te)) else
    stats::predict(rf, data = df_te)$predictions

  # XGBoost
  set.seed(LLAVOR)
  xgb <- segur({
    dtr <- xgboost::xgb.DMatrix(data = x_tr, label = y_tr)
    xgboost::xgb.train(params = PARAM_XGB, data = dtr,
                       nrounds = NROUNDS, verbose = 0)
  }, "XGBoost")
  dte <- xgboost::xgb.DMatrix(data = x_te)
  pred_xgb <- if (is.null(xgb)) rep(NA_real_, length(y_te)) else
    stats::predict(xgb, dte)

  # Valors SHAP al conjunt de prova
  if (is.null(xgb)) {
    shap <- matrix(NA_real_, nrow = length(y_te), ncol = length(EXPLICATIVES),
                   dimnames = list(NULL, EXPLICATIVES))
  } else {
    shap <- stats::predict(xgb, dte, predcontrib = TRUE)
    shap <- shap[, colnames(shap) %in% EXPLICATIVES, drop = FALSE]
  }
  imp_rf <- if (is.null(rf)) rep(NA_real_, ncol(shap)) else
    unname(rf$variable.importance[colnames(shap)])

  res_metriques <- dplyr::bind_rows(
    metriques(y_te, pred_nul) |> dplyr::mutate(model = "Referència nul·la"),
    metriques(y_te, pred_lin) |> dplyr::mutate(model = "Regressió lineal"),
    metriques(y_te, pred_rf)  |> dplyr::mutate(model = "Bosc aleatori"),
    metriques(y_te, pred_xgb) |> dplyr::mutate(model = "XGBoost")
  ) |>
    dplyr::mutate(indicador = indicador, conjunt = conjunt)

  coefs <- summary(lineal)$coefficients
  res_coefs <- tibble::tibble(
    indicador = indicador, conjunt = conjunt,
    variable = rownames(coefs), coeficient = coefs[, 1],
    error_estandard = coefs[, 2], p_valor = coefs[, 4]
  ) |>
    dplyr::filter(variable != "(Intercept)")

  res_shap <- tibble::tibble(
    indicador = indicador, conjunt = conjunt,
    variable = colnames(shap),
    shap_mitja_abs = colMeans(abs(shap)),
    importancia_rf = imp_rf
  )

  res_mostra <- tibble::tibble(
    indicador = indicador, conjunt = conjunt,
    estats = dplyr::n_distinct(d$iso3),
    obs_entrenament = nrow(tr), obs_prova = nrow(te)
  )

  list(metriques = res_metriques, coefs = res_coefs, shap = res_shap,
       mostra = res_mostra)
}

resultats <- purrr::imap(conjunts, function(df, nom) {
  df_t <- transforma(df, c(principals, EXPLICATIVES))
  purrr::map(principals, function(ind) {
    message("Entrenant ", ind, " (", nom, ")...")
    entrena_indicador(df_t, ind, nom)
  })
}) |>
  unlist(recursive = FALSE) |>
  purrr::compact()

ajunta <- function(element) purrr::map_dfr(resultats, element)
metr   <- ajunta("metriques")
coefs  <- ajunta("coefs")
shap   <- ajunta("shap")
mostra <- ajunta("mostra")

readr::write_csv(metr,   "outputs/tables/metriques_models.csv")
readr::write_csv(coefs,  "outputs/tables/coeficients_lineal.csv")
readr::write_csv(shap,   "outputs/tables/importancia_shap.csv")
readr::write_csv(mostra, "outputs/tables/mostra_models.csv")


# Resum per pantalla
print(mostra, n = Inf)

metr |>
  dplyr::filter(conjunt == "imputades") |>
  dplyr::select(indicador, model, R2) |>
  dplyr::mutate(R2 = round(R2, 3)) |>
  tidyr::pivot_wider(names_from = model, values_from = R2) |>
  print(n = Inf)

metr |>
  dplyr::select(indicador, model, conjunt, R2) |>
  dplyr::mutate(R2 = round(R2, 3)) |>
  tidyr::pivot_wider(names_from = conjunt, values_from = R2) |>
  dplyr::filter(model != "Referència nul·la") |>
  print(n = Inf)


# Visualitzacions
# R2 de prova per model i indicador (dades imputades)
g1 <- metr |>
  dplyr::filter(conjunt == "imputades", model != "Referència nul·la") |>
  ggplot2::ggplot(ggplot2::aes(x = R2, y = indicador, fill = model)) +
  ggplot2::geom_col(position = "dodge") +
  ggplot2::geom_vline(xintercept = 0, colour = "grey40") +
  ggplot2::scale_fill_manual(values = c("Regressió lineal" = "#9E9E9E",
                                        "Bosc aleatori" = "#2C7FB8",
                                        "XGBoost" = "#E6550D")) +
  ggplot2::labs(x = "R² al conjunt de prova (2019-2022)", y = NULL,
                fill = "Model",
                title = "Capacitat predictiva dels models",
                subtitle = "Variació dins de cada estat, dades imputades") +
  ggplot2::theme_minimal()
ggplot2::ggsave("outputs/figures/metriques_models.png", g1,
                width = 9, height = 5.5, dpi = 300)

# Importància SHAP normalitzada per indicador (XGBoost, dades imputades)
g2 <- shap |>
  dplyr::filter(conjunt == "imputades") |>
  dplyr::group_by(indicador) |>
  dplyr::mutate(importancia = shap_mitja_abs / sum(shap_mitja_abs)) |>
  dplyr::ungroup() |>
  dplyr::mutate(variable = factor(variable, levels = EXPLICATIVES)) |>
  ggplot2::ggplot(ggplot2::aes(x = variable, y = indicador,
                               fill = importancia)) +
  ggplot2::geom_tile(colour = "white") +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", importancia)),
                     size = 3) +
  ggplot2::scale_fill_gradient(low = "white", high = "#2C7FB8") +
  ggplot2::labs(x = NULL, y = NULL, fill = "Importància",
                title = "Importància relativa de les variables (SHAP)",
                subtitle = "XGBoost, mitjana del valor absolut al conjunt de prova") +
  ggplot2::theme_minimal() +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
ggplot2::ggsave("outputs/figures/importancia_shap.png", g2,
                width = 10, height = 5.5, dpi = 300)
