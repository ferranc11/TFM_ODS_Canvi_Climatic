# 08_sensibilitat_estres.R
# Anàlisi de sensibilitat de l'estrès hídric a l'escala de mesura.
# Comprova si el resultat de l'estrès hídric a 07_ajust_interpretacio.R es
# manté amb l'indicador en escala logarítmica, log(1 + x), que redueix el pes
# dels valors extrems. Per a cada versió repeteix l'ajust, el reentrenament i
# l'avaluació, i calcula el R2 de prova amb tots els estats i sense els 12
# estats amb valors SHAP extrems.
#
# Entrades: data/processed/dades_model.rds
#           data/processed/dades_integrades.rds
# Sortides: outputs/tables/sensibilitat_estres_hiperparametres.csv
#           outputs/tables/sensibilitat_estres_metriques.csv
#           outputs/tables/sensibilitat_estres_coeficients.csv
#           outputs/tables/sensibilitat_estres_importancia_shap.csv
#           outputs/figures/sensibilitat_estres_dependencia.png


# Paquets
paquets <- c("dplyr", "tidyr", "tibble", "purrr", "readr", "ggplot2",
             "ranger", "xgboost", "sandwich", "lmtest")
falten <- paquets[!vapply(paquets, requireNamespace, logical(1), quietly = TRUE)]
if (length(falten) > 0) {
  stop("Falten paquets: ", paste(falten, collapse = ", "),
       ". Es poden instal·lar amb renv::install().")
}

dir.create("outputs/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)


# Paràmetres (els mateixos que a 07_ajust_interpretacio.R)
ANY_INICI       <- 2005
ANY_TALL_INTERN <- 2014
ANY_TALL        <- 2018
ANY_FI          <- 2022
LLAVOR          <- 2025

EXPLICATIVES <- c("anomalia_temperatura", "anomalia_temperatura_lag1",
                  "anomalia_temperatura_m3",
                  "anomalia_precipitacio", "anomalia_precipitacio_lag1",
                  "anomalia_precipitacio_m3",
                  "ghg_pc", "log_pib_pc")

# Estats amb |SHAP| > 100 de les emissions a l'estrès hídric (script 07)
ESTATS_EXTREMS <- c("KWT", "QAT", "GNQ", "LUX", "MNG", "TTO",
                    "BHR", "BRN", "EST", "LBY", "GUY", "TKM")

VERSIONS <- c(original = "estres_original", logaritmica = "estres_log")

GRAELLA_RF <- tidyr::expand_grid(mtry          = c(2, 4, 8),
                                 min.node.size = c(5, 20, 50))
GRAELLA_XGB <- tidyr::expand_grid(max_depth        = c(2, 3, 4),
                                  eta              = c(0.03, 0.1),
                                  min_child_weight = c(5, 20),
                                  nrounds          = c(50, 100, 200, 400))


# Dades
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

# Les dues versions s'orienten (x -1): valor alt = millora
dades <- readRDS("data/processed/dades_model.rds") |>
  dplyr::select(iso3, any, estres_hidric, anomalia_temperatura,
                anomalia_precipitacio, ghg_pc, log_pib_pc) |>
  dplyr::left_join(clima, by = c("iso3", "any")) |>
  dplyr::filter(any >= ANY_INICI, any <= ANY_FI) |>
  dplyr::mutate(estres_original = -estres_hidric,
                estres_log      = -log1p(estres_hidric))


# Funcions auxiliars (mateixa implementació que a l'script 07)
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
    transforma(c(unname(VERSIONS), EXPLICATIVES), tall)
}

mostra <- function(df_t, v) {
  cols <- c(paste0(v, "_t"), paste0(EXPLICATIVES, "_t"))
  out <- as.data.frame(df_t)[, c("iso3", "any", cols)]
  names(out) <- c("iso3", "any", "y", EXPLICATIVES)
  out[stats::complete.cases(out), ]
}

r2 <- function(y, pred) 1 - sum((y - pred)^2) / sum((y - mean(y))^2)
rmse <- function(y, pred) if (is.null(pred)) NA_real_ else sqrt(mean((y - pred)^2))

segur <- function(expr, context = "") {
  tryCatch(expr, error = function(e) {
    warning("Error a ", context, ": ", conditionMessage(e), call. = FALSE)
    NULL
  })
}

prediu_lineal <- function(tr, te) {
  f <- stats::lm(y ~ ., data = tr[, c("y", EXPLICATIVES)])
  unname(stats::predict(f, newdata = te))
}

prediu_rf <- function(tr, te, mtry, min.node.size) {
  segur({
    m <- ranger::ranger(y ~ ., data = tr[, c("y", EXPLICATIVES)],
                        num.trees = 500, mtry = mtry,
                        min.node.size = min.node.size,
                        seed = LLAVOR, num.threads = 1)
    stats::predict(m, data = te[, EXPLICATIVES])$predictions
  }, "random forest")
}

ajusta_xgb <- function(tr, max_depth, eta, min_child_weight, nrounds) {
  x_tr <- as.matrix(tr[, EXPLICATIVES])
  y_tr <- as.numeric(tr$y)
  dtr  <- xgboost::xgb.DMatrix(data = x_tr)
  xgboost::setinfo(dtr, "label", y_tr)
  stopifnot(length(xgboost::getinfo(dtr, "label")) == nrow(x_tr))
  set.seed(LLAVOR)
  xgboost::xgb.train(
    params = list(objective = "reg:squarederror", eta = eta,
                  max_depth = max_depth, min_child_weight = min_child_weight,
                  subsample = 0.8, colsample_bytree = 0.8, seed = LLAVOR),
    data = dtr, nrounds = nrounds, verbose = 0)
}

prediu_amb_xgb <- function(model, df, contrib = FALSE) {
  x  <- as.matrix(df[, EXPLICATIVES])
  dx <- xgboost::xgb.DMatrix(data = x)
  stats::predict(model, dx, predcontrib = contrib)
}

prediu_xgb <- function(tr, te, max_depth, eta, min_child_weight, nrounds) {
  segur({
    m <- ajusta_xgb(tr, max_depth, eta, min_child_weight, nrounds)
    prediu_amb_xgb(m, te)
  }, "XGBoost")
}


# Ajust d'hiperparàmetres per a cada versió
intern <- conjunt(tall = ANY_TALL_INTERN, fins = ANY_TALL)

ajust <- purrr::imap_dfr(VERSIONS, function(v, versio) {
  m  <- mostra(intern, v)
  tr <- m[m$any <= ANY_TALL_INTERN, ]
  va <- m[m$any >  ANY_TALL_INTERN, ]
  rf <- purrr::pmap_dfr(GRAELLA_RF, function(mtry, min.node.size) {
    tibble::tibble(model = "Random forest", mtry = mtry, min.node.size = min.node.size,
                   RMSE_validacio = rmse(va$y, prediu_rf(tr, va, mtry, min.node.size)))
  })
  xgb <- purrr::pmap_dfr(GRAELLA_XGB, function(max_depth, eta, min_child_weight, nrounds) {
    tibble::tibble(model = "XGBoost", max_depth = max_depth, eta = eta,
                   min_child_weight = min_child_weight, nrounds = nrounds,
                   RMSE_validacio = rmse(va$y, prediu_xgb(tr, va, max_depth, eta,
                                                          min_child_weight, nrounds)))
  })
  dplyr::bind_rows(rf, xgb) |> dplyr::mutate(versio = versio, .before = 1)
})

seleccionats <- ajust |>
  dplyr::filter(!is.na(RMSE_validacio)) |>
  dplyr::group_by(versio, model) |>
  dplyr::slice_min(RMSE_validacio, n = 1, with_ties = FALSE) |>
  dplyr::ungroup()
readr::write_csv(seleccionats, "outputs/tables/sensibilitat_estres_hiperparametres.csv")

parametres <- function(versio, nom_model) {
  seleccionats[seleccionats$versio == versio & seleccionats$model == nom_model, ]
}


# Avaluació 2019-2022 amb tots els estats i sense els extrems
final <- conjunt(tall = ANY_TALL, fins = ANY_FI)

metr <- purrr::imap_dfr(VERSIONS, function(v, versio) {
  m  <- mostra(final, v)
  tr <- m[m$any <= ANY_TALL, ]
  te <- m[m$any >  ANY_TALL, ]
  prf <- parametres(versio, "Random forest")
  pxg <- parametres(versio, "XGBoost")

  preds <- list(
    "Lineal"          = prediu_lineal(tr, te),
    "RF ajustat"      = prediu_rf(tr, te, prf$mtry, prf$min.node.size),
    "XGBoost ajustat" = prediu_xgb(tr, te, pxg$max_depth, pxg$eta,
                                   pxg$min_child_weight, pxg$nrounds)
  ) |> purrr::compact()

  sense <- !te$iso3 %in% ESTATS_EXTREMS
  purrr::imap_dfr(preds, function(p, nom) {
    tibble::tibble(versio = versio, model = nom,
                   n_test = nrow(te), n_test_sense_extrems = sum(sense),
                   R2_tots = r2(te$y, p),
                   R2_sense_extrems = r2(te$y[sense], p[sense]))
  })
})
readr::write_csv(metr, "outputs/tables/sensibilitat_estres_metriques.csv")


# Coeficients robustos i valors SHAP de la versió logarítmica
m_log  <- mostra(final, VERSIONS[["logaritmica"]])
tr_log <- m_log[m_log$any <= ANY_TALL, ]

f  <- stats::lm(stats::reformulate(EXPLICATIVES, response = "y"), data = tr_log)
ct <- lmtest::coeftest(f, vcov. = sandwich::vcovCL(f, cluster = tr_log$iso3))
coefs <- tibble::tibble(variable   = rownames(ct),
                        coeficient = ct[, 1],
                        ee_robust  = ct[, 2],
                        p_valor    = ct[, 4]) |>
  dplyr::filter(variable != "(Intercept)") |>
  dplyr::mutate(beta = coeficient *
                  vapply(variable, function(x) stats::sd(tr_log[[x]]), numeric(1)) /
                  stats::sd(tr_log$y))
readr::write_csv(coefs, "outputs/tables/sensibilitat_estres_coeficients.csv")

pxg <- parametres("logaritmica", "XGBoost")
xm  <- ajusta_xgb(tr_log, pxg$max_depth, pxg$eta, pxg$min_child_weight, pxg$nrounds)
sh  <- prediu_amb_xgb(xm, m_log, contrib = TRUE)[, EXPLICATIVES, drop = FALSE]
shap <- purrr::map_dfr(EXPLICATIVES, function(x) {
  tibble::tibble(iso3 = m_log$iso3, any = m_log$any,
                 periode = ifelse(m_log$any <= ANY_TALL, "entrenament", "prova"),
                 variable = x, valor = m_log[[x]], shap = sh[, x])
})

importancia <- shap |>
  dplyr::filter(periode == "prova") |>
  dplyr::group_by(variable) |>
  dplyr::summarise(shap_abs_mitja = mean(abs(shap)), .groups = "drop") |>
  dplyr::mutate(percentatge = 100 * shap_abs_mitja / sum(shap_abs_mitja)) |>
  dplyr::arrange(dplyr::desc(shap_abs_mitja))
readr::write_csv(importancia, "outputs/tables/sensibilitat_estres_importancia_shap.csv")

# Dependència SHAP (percentils 1-99) amb els estats extrems destacats
noms_var <- c(ghg_pc = "Emissions GEH per càpita (t CO2eq)",
              log_pib_pc = "log PIB per càpita (PPA)",
              anomalia_temperatura_m3 = "Anomalia de temperatura, mitjana 3 anys (°C)")
g_dep <- shap |>
  dplyr::filter(variable %in% names(noms_var)) |>
  dplyr::group_by(variable) |>
  dplyr::filter(valor >= stats::quantile(valor, 0.01),
                valor <= stats::quantile(valor, 0.99)) |>
  dplyr::ungroup() |>
  dplyr::mutate(extrem = iso3 %in% ESTATS_EXTREMS,
                variable = factor(noms_var[variable], levels = noms_var)) |>
  ggplot2::ggplot(ggplot2::aes(x = valor, y = shap)) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.3) +
  ggplot2::geom_point(ggplot2::aes(colour = extrem), alpha = 0.3, size = 0.7) +
  ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
                       colour = "#e31a1c", linewidth = 0.7) +
  ggplot2::facet_wrap(~ variable, scales = "free_x") +
  ggplot2::scale_colour_manual(values = c(`FALSE` = "#1f78b4", `TRUE` = "#ff7f00"),
                               labels = c(`FALSE` = "Resta d'estats",
                                          `TRUE` = "Estats amb valors extrems (script 07)")) +
  ggplot2::labs(x = "Valor de l'explicativa (desviació respecte de la mitjana de l'estat i la tendència)",
                y = "Valor SHAP (contribució a -log(1 + estrès hídric))", colour = NULL,
                title = "Dependència SHAP de l'estrès hídric en escala logarítmica",
                subtitle = "Valors SHAP positius: contribució a la millora; línia vermella: suavitzat LOESS") +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave("outputs/figures/sensibilitat_estres_dependencia.png", g_dep,
                width = 11, height = 4.5, dpi = 300, bg = "white")


# Resum de resultats
cat("\n=== Hiperparàmetres seleccionats ===\n")
print(seleccionats, n = Inf, width = Inf)

cat("\n=== R2 de prova (2019-2022): amb tots els estats i sense els extrems ===\n")
print(metr |> dplyr::mutate(dplyr::across(dplyr::starts_with("R2"), ~ round(.x, 3))),
      n = Inf, width = Inf)

cat("\n=== Coeficients lineals, versió logarítmica (EE robustos per estat) ===\n")
print(coefs |> dplyr::mutate(dplyr::across(c(coeficient, ee_robust, beta), ~ signif(.x, 3)),
                             p_valor = round(p_valor, 4)),
      n = Inf, width = Inf)

cat("\n=== Importància SHAP, versió logarítmica (prova, %) ===\n")
print(importancia |> dplyr::mutate(percentatge = round(percentatge, 1)), n = Inf)
