# 07_ajust_interpretacio.R
# Ajust d'hiperparàmetres dels models d'arbres i interpretació de les relacions.
# Ajusta el random forest i l'XGBoost amb validació temporal interna
# (2005-2014 / 2015-2018), els reentrena amb 2005-2018 i els avalua amb
# 2019-2022. En els indicadors amb R2 de prova >= 0,05, interpreta les
# relacions amb coeficients lineals amb errors robustos per estat i amb
# gràfics de dependència SHAP. Els indicadors s'orienten (valor alt = millora).
#
# Entrades: data/processed/dades_model.rds
#           data/processed/dades_integrades.rds
# Sortides: outputs/tables/ajust_hiperparametres.csv
#           outputs/tables/hiperparametres_seleccionats.csv
#           outputs/tables/metriques_models_ajustats.csv
#           outputs/tables/coeficients_robustos.csv
#           outputs/tables/importancia_shap_ajustat.csv
#           outputs/tables/dependencia_shap.csv
#           outputs/figures/metriques_ajustats.png
#           outputs/figures/coeficients_robustos.png
#           outputs/figures/dependencia_shap.png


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


# Paràmetres
ANY_INICI       <- 2005
ANY_TALL_INTERN <- 2014   # darrer any d'entrenament de la validació interna
ANY_TALL        <- 2018   # darrer any d'entrenament definitiu
ANY_FI          <- 2022
LLAVOR          <- 2025
LLINDAR_R2      <- 0.05   # R2 mínim per interpretar un indicador

# Sentit de cada indicador principal (+1 millora, -1 empitjorament)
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

# Configuració per defecte de 06_models.R
DEFECTE_RF  <- list(mtry = 2, min.node.size = 5)
DEFECTE_XGB <- list(max_depth = 4, eta = 0.05, min_child_weight = 5, nrounds = 300)

# Graelles petites per limitar el sobreajustament al període de validació
GRAELLA_RF <- tidyr::expand_grid(mtry          = c(2, 4, 8),
                                 min.node.size = c(5, 20, 50))
GRAELLA_XGB <- tidyr::expand_grid(max_depth        = c(2, 3, 4),
                                  eta              = c(0.03, 0.1),
                                  min_child_weight = c(5, 20),
                                  nrounds          = c(50, 100, 200, 400))


# Dades
# Anomalies amb retard i mitjana de tres anys, sobre la sèrie completa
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

# Només dades imputades (la imputació altera el R2 menys de 0,03)
dades <- readRDS("data/processed/dades_model.rds") |>
  dplyr::select(iso3, any, dplyr::all_of(principals),
                anomalia_temperatura, anomalia_precipitacio,
                ghg_pc, log_pib_pc) |>
  dplyr::left_join(clima, by = c("iso3", "any")) |>
  dplyr::filter(any >= ANY_INICI, any <= ANY_FI)

for (v in principals) dades[[v]] <- SENTIT[[v]] * dades[[v]]


# Funcions auxiliars

# Transformació within sense fuites: mitjana de l'estat i tendència lineal
# comuna estimades només amb els anys <= tall
transforma <- function(df, vars, tall) {
  entrenament <- df$any <= tall
  any_c <- df$any - mean(df$any[entrenament])
  for (v in vars) {
    mitjanes <- tapply(df[[v]][entrenament], df$iso3[entrenament], mean, na.rm = TRUE)
    centrada <- df[[v]] - unname(mitjanes[df$iso3])
    ok <- entrenament & !is.na(centrada)
    pendent <- if (sum(ok) > 2) stats::coef(stats::lm(centrada[ok] ~ any_c[ok]))[2] else 0
    # as.numeric() converteix l'array de tapply() en un vector simple
    df[[paste0(v, "_t")]] <- as.numeric(centrada - pendent * any_c)
  }
  df
}

# Conjunt transformat; els anys posteriors a `fins` s'eliminen abans
conjunt <- function(tall, fins) {
  dades |>
    dplyr::filter(any <= fins) |>
    transforma(c(principals, EXPLICATIVES), tall)
}

# Observacions completes d'un indicador amb columnes y i explicatives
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

# Retorna NULL amb un avís si el model falla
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

# Les etiquetes s'assignen amb setinfo() sobre variables pròpies per evitar
# l'error "Invalid shape of labels" d'XGBoost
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

# Prediccions o valors SHAP (contrib = TRUE)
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


# Ajust d'hiperparàmetres (entrenament 2005-2014, validació 2015-2018)
intern <- conjunt(tall = ANY_TALL_INTERN, fins = ANY_TALL)

ajust <- purrr::map_dfr(principals, function(v) {
  m  <- mostra(intern, v)
  tr <- m[m$any <= ANY_TALL_INTERN, ]
  va <- m[m$any >  ANY_TALL_INTERN, ]

  lineal <- tibble::tibble(model = "Lineal",
                           RMSE_validacio = rmse(va$y, prediu_lineal(tr, va)))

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

  dplyr::bind_rows(lineal, rf, xgb) |>
    dplyr::mutate(indicador = v, n_entrenament = nrow(tr), n_validacio = nrow(va),
                  .before = 1)
})
readr::write_csv(ajust, "outputs/tables/ajust_hiperparametres.csv")

# Millor combinació (RMSE de validació mínim) per indicador i model
seleccionats <- ajust |>
  dplyr::filter(model != "Lineal", !is.na(RMSE_validacio)) |>
  dplyr::group_by(indicador, model) |>
  dplyr::slice_min(RMSE_validacio, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::left_join(ajust |> dplyr::filter(model == "Lineal") |>
                     dplyr::select(indicador, RMSE_validacio_lineal = RMSE_validacio),
                   by = "indicador")
readr::write_csv(seleccionats, "outputs/tables/hiperparametres_seleccionats.csv")

parametres <- function(v, nom_model) {
  p <- seleccionats[seleccionats$indicador == v & seleccionats$model == nom_model, ]
  if (nrow(p) == 0) NULL else p
}


# Reentrenament (2005-2018) i avaluació (2019-2022)
final <- conjunt(tall = ANY_TALL, fins = ANY_FI)

ORDRE_MODELS <- c("Nul", "Lineal", "RF per defecte", "RF ajustat",
                  "XGBoost per defecte", "XGBoost ajustat")

metr <- purrr::map_dfr(principals, function(v) {
  m  <- mostra(final, v)
  tr <- m[m$any <= ANY_TALL, ]
  te <- m[m$any >  ANY_TALL, ]
  prf <- parametres(v, "Random forest")
  pxg <- parametres(v, "XGBoost")

  preds <- list(
    "Nul"                 = rep(mean(tr$y), nrow(te)),
    "Lineal"              = prediu_lineal(tr, te),
    "RF per defecte"      = prediu_rf(tr, te, DEFECTE_RF$mtry, DEFECTE_RF$min.node.size),
    "RF ajustat"          = if (!is.null(prf)) prediu_rf(tr, te, prf$mtry, prf$min.node.size),
    "XGBoost per defecte" = prediu_xgb(tr, te, DEFECTE_XGB$max_depth, DEFECTE_XGB$eta,
                                       DEFECTE_XGB$min_child_weight, DEFECTE_XGB$nrounds),
    "XGBoost ajustat"     = if (!is.null(pxg)) prediu_xgb(tr, te, pxg$max_depth, pxg$eta,
                                                          pxg$min_child_weight, pxg$nrounds)
  ) |> purrr::compact()

  purrr::imap_dfr(preds, function(p, nom) {
    metriques(te$y, p) |>
      dplyr::mutate(indicador = v, model = nom, n_entrenament = nrow(tr),
                    n_test = nrow(te), .before = 1)
  })
})
readr::write_csv(metr, "outputs/tables/metriques_models_ajustats.csv")

g_metr <- metr |>
  dplyr::filter(model != "Nul") |>
  dplyr::mutate(model = factor(model, levels = rev(ORDRE_MODELS)),
                indicador = stats::reorder(indicador, R2, FUN = max)) |>
  ggplot2::ggplot(ggplot2::aes(x = indicador, y = R2, fill = model)) +
  ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.85), width = 0.8) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.3) +
  ggplot2::geom_hline(yintercept = LLINDAR_R2, linetype = "dashed", linewidth = 0.3) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_brewer(palette = "Paired", direction = -1,
                             guide = ggplot2::guide_legend(reverse = TRUE)) +
  ggplot2::labs(x = NULL, y = expression(R^2 ~ "de prova (2019-2022)"), fill = "Model",
                title = "Rendiment dels models amb configuració per defecte i ajustada",
                subtitle = paste0("Línia discontínua: llindar d'interpretació (R2 = ",
                                  LLINDAR_R2, ")")) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave("outputs/figures/metriques_ajustats.png", g_metr,
                width = 9, height = 7, dpi = 300, bg = "white")


# Indicadors interpretables: algun model final supera el llindar de R2
interpretables <- metr |>
  dplyr::filter(model %in% c("Lineal", "RF ajustat", "XGBoost ajustat")) |>
  dplyr::group_by(indicador) |>
  dplyr::summarise(R2_max = max(R2), .groups = "drop") |>
  dplyr::filter(R2_max >= LLINDAR_R2) |>
  dplyr::arrange(dplyr::desc(R2_max))


# Coeficients lineals amb errors estàndard robustos agrupats per estat;
# efecte_1dt: canvi de l'indicador per un augment d'1 DT de l'explicativa
coefs <- purrr::map_dfr(interpretables$indicador, function(v) {
  m  <- mostra(final, v)
  tr <- m[m$any <= ANY_TALL, ]
  f  <- stats::lm(stats::reformulate(EXPLICATIVES, response = "y"), data = tr)
  ct <- lmtest::coeftest(f, vcov. = sandwich::vcovCL(f, cluster = tr$iso3))
  ee_classic <- summary(f)$coefficients[, "Std. Error"]
  tibble::tibble(indicador  = v,
                 variable   = rownames(ct),
                 coeficient = ct[, 1],
                 ee_classic = unname(ee_classic[rownames(ct)]),
                 ee_robust  = ct[, 2],
                 t_robust   = ct[, 3],
                 p_valor    = ct[, 4]) |>
    dplyr::filter(variable != "(Intercept)") |>
    dplyr::mutate(dt_x       = vapply(variable, function(x) stats::sd(tr[[x]]), numeric(1)),
                  efecte_1dt = coeficient * dt_x,
                  ic95_inf   = (coeficient - 1.96 * ee_robust) * dt_x,
                  ic95_sup   = (coeficient + 1.96 * ee_robust) * dt_x,
                  beta       = efecte_1dt / stats::sd(tr$y),
                  signif     = dplyr::case_when(p_valor < 0.001 ~ "***",
                                                p_valor < 0.01  ~ "**",
                                                p_valor < 0.05  ~ "*",
                                                p_valor < 0.1   ~ ".",
                                                TRUE            ~ ""))
})
readr::write_csv(coefs, "outputs/tables/coeficients_robustos.csv")

if (nrow(coefs) > 0) {
  g_coef <- coefs |>
    dplyr::mutate(variable = factor(variable, levels = rev(EXPLICATIVES)),
                  significatiu = p_valor < 0.05) |>
    ggplot2::ggplot(ggplot2::aes(x = efecte_1dt, y = variable, colour = significatiu)) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.3) +
    ggplot2::geom_pointrange(ggplot2::aes(xmin = ic95_inf, xmax = ic95_sup), size = 0.3) +
    ggplot2::facet_wrap(~ indicador, scales = "free_x") +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#1f78b4", `FALSE` = "grey60"),
                                 labels = c(`TRUE` = "p < 0,05", `FALSE` = "p >= 0,05")) +
    ggplot2::labs(x = "Efecte d'un augment d'1 DT (indicador orientat; IC 95 % robust)",
                  y = NULL, colour = NULL,
                  title = "Coeficients del model lineal estandarditzats",
                  subtitle = "Valors positius: l'explicativa s'associa a una millora de l'indicador") +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(legend.position = "bottom")
  ggplot2::ggsave("outputs/figures/coeficients_robustos.png", g_coef,
                  width = 10, height = 6, dpi = 300, bg = "white")
}


# Dependència SHAP de l'XGBoost ajustat: valors per a 2005-2022 amb el model
# entrenat en 2005-2018; la importància es calcula només sobre la prova
VARS_DEPENDENCIA <- c("ghg_pc", "log_pib_pc", "anomalia_temperatura_m3")

shap <- purrr::map_dfr(interpretables$indicador, function(v) {
  pxg <- parametres(v, "XGBoost")
  if (is.null(pxg)) return(NULL)
  m  <- mostra(final, v)
  tr <- m[m$any <= ANY_TALL, ]
  xm <- ajusta_xgb(tr, pxg$max_depth, pxg$eta, pxg$min_child_weight, pxg$nrounds)
  sh <- prediu_amb_xgb(xm, m, contrib = TRUE)[, EXPLICATIVES, drop = FALSE]
  purrr::map_dfr(EXPLICATIVES, function(x) {
    tibble::tibble(indicador = v, iso3 = m$iso3, any = m$any,
                   periode = ifelse(m$any <= ANY_TALL, "entrenament", "prova"),
                   variable = x, valor = m[[x]], shap = sh[, x])
  })
})
readr::write_csv(shap, "outputs/tables/dependencia_shap.csv")

importancia <- NULL
if (nrow(shap) > 0) {
  importancia <- shap |>
    dplyr::filter(periode == "prova") |>
    dplyr::group_by(indicador, variable) |>
    dplyr::summarise(shap_abs_mitja = mean(abs(shap)), .groups = "drop_last") |>
    dplyr::mutate(percentatge = 100 * shap_abs_mitja / sum(shap_abs_mitja)) |>
    dplyr::ungroup() |>
    dplyr::arrange(indicador, dplyr::desc(shap_abs_mitja))
  readr::write_csv(importancia, "outputs/tables/importancia_shap_ajustat.csv")

  noms_var <- c(ghg_pc = "Emissions GEH per càpita (t CO2eq)",
                log_pib_pc = "log PIB per càpita (PPA)",
                anomalia_temperatura_m3 = "Anomalia de temperatura, mitjana 3 anys (°C)")

  # Es representen els valors entre els percentils 1 i 99 per evitar que
  # els extrems allarguin l'eix i distorsionin el suavitzat LOESS
  g_dep <- shap |>
    dplyr::filter(variable %in% VARS_DEPENDENCIA) |>
    dplyr::group_by(indicador, variable) |>
    dplyr::filter(valor >= stats::quantile(valor, 0.01),
                  valor <= stats::quantile(valor, 0.99)) |>
    dplyr::ungroup() |>
    dplyr::mutate(variable = factor(noms_var[variable], levels = noms_var)) |>
    ggplot2::ggplot(ggplot2::aes(x = valor, y = shap)) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.3) +
    ggplot2::geom_point(alpha = 0.15, size = 0.6, colour = "#1f78b4") +
    ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
                         colour = "#e31a1c", linewidth = 0.7) +
    ggplot2::facet_grid(indicador ~ variable, scales = "free") +
    ggplot2::labs(x = "Valor de l'explicativa (desviació respecte de la mitjana de l'estat i la tendència)",
                  y = "Valor SHAP (contribució a l'indicador orientat)",
                  title = "Gràfics de dependència SHAP de l'XGBoost ajustat",
                  subtitle = "Valors SHAP positius: contribució a la millora de l'indicador; línia vermella: suavitzat LOESS; valors entre els percentils 1 i 99") +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(strip.text.y = ggplot2::element_text(angle = 0))
  ggplot2::ggsave("outputs/figures/dependencia_shap.png", g_dep,
                  width = 11, height = 2.6 * max(1, dplyr::n_distinct(shap$indicador)) + 1,
                  dpi = 300, bg = "white", limitsize = FALSE)
}


# Resum de resultats
cat("\n=== Hiperparàmetres seleccionats (validació 2015-2018) ===\n")
print(seleccionats |>
        dplyr::select(indicador, model, mtry, min.node.size, max_depth, eta,
                      min_child_weight, nrounds, RMSE_validacio, RMSE_validacio_lineal),
      n = Inf, width = Inf)

cat("\n=== R2 de prova (2019-2022) ===\n")
print(metr |>
        dplyr::select(indicador, model, R2) |>
        dplyr::mutate(R2 = round(R2, 3)) |>
        tidyr::pivot_wider(names_from = model, values_from = R2) |>
        dplyr::select(indicador, dplyr::any_of(ORDRE_MODELS)),
      n = Inf, width = Inf)

cat("\n=== Coeficients lineals (EE robustos per estat; objectiu orientat) ===\n")
print(coefs |>
        dplyr::select(indicador, variable, coeficient, ee_classic, ee_robust,
                      p_valor, beta, signif) |>
        dplyr::mutate(dplyr::across(c(coeficient, ee_classic, ee_robust, beta), ~ signif(.x, 3)),
                      p_valor = round(p_valor, 4)),
      n = Inf, width = Inf)

if (!is.null(importancia)) {
  cat("\n=== Importància SHAP de l'XGBoost ajustat (prova, %) ===\n")
  print(importancia |>
          dplyr::select(indicador, variable, percentatge) |>
          dplyr::mutate(percentatge = round(percentatge, 1)) |>
          tidyr::pivot_wider(names_from = indicador, values_from = percentatge),
        n = Inf, width = Inf)
}
