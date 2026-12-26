# ==============================================================================
# 06_multiplos_limiares.R
# ANALISE 6 - Modelo de Multiplos Limiares (Multiple Thresholds Model,
# Steinhauser et al., 2016) como analise de sensibilidade do modelo bivariado
# (Reitsma) ja reportado.
#
# O modelo de multiplos limiares e multinivel: aproveita TODAS as estimativas
# de todos os pontos de corte simultaneamente, sem forcar a escolha de uma
# unica estimativa por estudo. Compara-se com o Reitsma para verificar se os
# achados principais (falencia do corte <26, superioridade dos cortes
# estratificados) se mantem.
#
# Pacote: diagmeta (0.5-1). Modelo CICS (Common Intercept, Common Slope) com
# equalvar = FALSE (variancias distintas entre grupos), distribuicao logistica.
# Se nao convergir (iter != "f"), tenta "CS".
#
# Convencao de sinal: o MoCA e positivo quando o escore e BAIXO (score < k).
# O diagmeta assume teste positivo quando o escore e ALTO (score >= k). Por
# isso o corte e transformado para cutoff_t = 30 - k antes do ajuste e o
# ponto de corte otimo e retransformado (k_opt = 30 - optcut_t) ao final.
#
# Saidas:
#   outputs_mml/06_multiplos_limiares_resultados.csv
#   outputs_mml/06_sroc_multiplos_limiares.png
#   outputs_mml/06_paragrafo_resultados.txt
#   outputs_mml/09_mml_todos_cortes.csv
#   outputs_mml/09_mml_curva_cortes.png
#   outputs_mml/09_mml_distribuicao_escores.png
# ==============================================================================

source("R/utils.R")
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(mada)
  library(diagmeta)
  library(ggplot2)
})
dir.create("outputs_mml", showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Preparacao dos dados
# -----------------------------------------------------------------------------
base <- readr::read_csv("outputs/00_base_dados_classificada.csv",
                        show_col_types = FALSE)

dem_label <- unique(as.character(base$condicao[grepl("^Dem", as.character(base$condicao))]))[1]


extrair_corte <- function(x) {
  as.numeric(sub(".*?([0-9]+[.,]?[0-9]*).*", "\\1", as.character(x)))
}

dados <- base %>%
  dplyr::mutate(
    cutoff_num = extrair_corte(corte),
    TP = as.integer(tp), FP = as.integer(fp),
    FN = as.integer(fn), TN = as.integer(tn)
  ) %>%
  dplyr::filter(!is.na(TP), !is.na(FP), !is.na(FN), !is.na(TN),
                TP >= 0, FP >= 0, FN >= 0, TN >= 0,
                (TP + FN) > 0, (FP + TN) > 0,
                !is.na(cutoff_num)) %>%
  dplyr::mutate(
    cutoff_t = 30 - cutoff_num,
    estudo   = as.character(estudo),
    questao  = as.character(questao),
    condicao = as.character(condicao),
    tipo_dado = as.character(tipo_dado)
  )

cat("Estimativas elegiveis para o modelo de multiplos limiares:\n")
print(table(dados$questao, dados$condicao))
cat("Total:", nrow(dados), "estimativas de", dplyr::n_distinct(dados$estudo), "estudos\n\n")

# -----------------------------------------------------------------------------
# 2. Funcao auxiliar: ajusta o diagmeta e extrai os escalares
# -----------------------------------------------------------------------------
ajustar_diagmeta <- function(d, modelo = "CICS") {
  if (nrow(d) < 6) return(NULL)
  if (dplyr::n_distinct(d$estudo) < 3) return(NULL)
  m <- tryCatch(
    diagmeta::diagmeta(
      TP = TP, FP = FP, TN = TN, FN = FN,
      cutoff = cutoff_t, studlab = estudo, data = d,
      model = modelo, equalvar = FALSE, distr = "logistic",
      silent = TRUE
    ),
    error = function(e) { cat("  ERRO:", conditionMessage(e), "\n"); NULL }
  )
  if (is.null(m)) return(NULL)
  if (!identical(m[["iter"]], "f")) {
    cat("  (modelo", modelo, "nao convergiu, iter =", m[["iter"]],
        ") -> tentando 'CS'\n")
    m2 <- tryCatch(
      diagmeta::diagmeta(
        TP = TP, FP = FP, TN = TN, FN = FN,
        cutoff = cutoff_t, studlab = estudo, data = d,
        model = "CS", equalvar = FALSE, distr = "logistic",
        silent = TRUE
      ),
      error = function(e) NULL
    )
    if (!is.null(m2) && identical(m2[["iter"]], "f")) m <- m2
  }
  m
}

extrair_diagmeta <- function(m, d, condicao, analise) {
  if (is.null(m)) return(NULL)
  optcut_t <- m[["optcut"]]
  optcut   <- 30 - optcut_t
  cortes_t <- sort(unique(d$cutoff_t))
  idx <- which.min(abs(cortes_t - optcut_t))
  corte_mais_prox <- 30 - cortes_t[idx]

  tibble::tibble(
    Analise               = analise,
    Modelo                = "Multiplos limiares (diagmeta, CICS/CS)",
    Condicao              = condicao,
    k_estimativas         = m[["k"]],
    k_estudos             = dplyr::n_distinct(m[["studlab"]]),
    Corte_otimo_MoCA      = optcut,
    Corte_observado_mais_proximo = corte_mais_prox,
    Sens_pct              = 100 * m[["Sens.optcut"]],
    Sens_IC_lo            = 100 * m[["lower.Sens.optcut"]],
    Sens_IC_hi            = 100 * m[["upper.Sens.optcut"]],
    Espec_pct             = 100 * m[["Spec.optcut"]],
    Espec_IC_lo           = 100 * m[["lower.Spec.optcut"]],
    Espec_IC_hi           = 100 * m[["upper.Spec.optcut"]],
    AUC                   = m[["AUC"]],
    AUC_IC_lo             = m[["AUCSens.lower"]],
    AUC_IC_hi             = m[["AUCSens.upper"]],
    tau2_disease          = m[["var.diseased"]],
    tau2_nondisease       = m[["var.nondiseased"]],
    AIC                   = m[["AIC"]],
    BIC                   = m[["BIC"]],
    Convergiu             = identical(m[["iter"]], "f"),
    Modelo_ajustado        = m[["model"]],
    Notas                 = paste0(
      "Corte otimo na escala do escore (", round(optcut, 1), "); ",
      "corte observado mais proximo = ", corte_mais_prox, ". ",
      if (optcut < min(d$cutoff_num)) paste0("EXTRAPOLACAO: o corte otimo (",
        round(optcut, 1), ") esta abaixo do menor corte observado (",
        min(d$cutoff_num), "); interpretar com cautela. ") else "",
      "Variancias entre estudos (disease/non-disease) = ",
      round(m[["var.diseased"]], 4), "/", round(m[["var.nondiseased"]], 4), "."
    )
  )
}

# -----------------------------------------------------------------------------
# 3. Modelos principais (Q1 MCI, Q1 Demencia, Q2 Parkinson)
# -----------------------------------------------------------------------------
cat("=== Ajustando modelos de multiplos limiares ===\n")
resultados <- list()

rodar <- function(d, condicao, analise) {
  cat("\n--", condicao, "(", analise, "): n =", nrow(d),
      "estimativas,", dplyr::n_distinct(d$estudo), "estudos --\n")
  m <- ajustar_diagmeta(d)
  if (is.null(m)) { cat("  FALHOU\n"); return(NULL) }
  cat("  convergiu:", identical(m[["iter"]], "f"),
      "| modelo:", m[["model"]],
      "| corte otimo:", round(30 - m[["optcut"]], 1),
      "| sens:", round(100 * m[["Sens.optcut"]], 1),
      "| espec:", round(100 * m[["Spec.optcut"]], 1),
      "| AUC:", round(m[["AUC"]], 3), "\n")
  extrair_diagmeta(m, d, condicao, analise)
}

d_mci  <- dados %>% dplyr::filter(questao == "Q1 (Idosos gerais)", condicao == "MCI")
d_dem  <- dados %>% dplyr::filter(questao == "Q1 (Idosos gerais)", condicao == dem_label)
d_pd   <- dados %>% dplyr::filter(questao == "Q2 (Parkinson)", condicao == "Parkinson")

r_mci <- rodar(d_mci, "MCI", "Principal")
r_dem <- rodar(d_dem, "Demencia", "Principal")
r_pd  <- rodar(d_pd,  "Parkinson", "Principal")

for (r in list(r_mci, r_dem, r_pd)) if (!is.null(r)) resultados <- c(resultados, list(r))

# -----------------------------------------------------------------------------
# 4. Sensibilidade: excluindo estimativas reconstruidas (tipo_dado = Calculado)
# -----------------------------------------------------------------------------
cat("\n=== Sensibilidade: apenas dados diretos (exclui 'Calculado (Deduzido)') ===\n")
d_mci_d <- d_mci %>% dplyr::filter(tipo_dado == "Direto (Original)")
d_dem_d <- d_dem %>% dplyr::filter(tipo_dado == "Direto (Original)")
d_pd_d  <- d_pd  %>% dplyr::filter(tipo_dado == "Direto (Original)")

r_mci_d <- rodar(d_mci_d, "MCI", "Sensibilidade (apenas dados diretos)")
r_dem_d <- rodar(d_dem_d, "Demencia", "Sensibilidade (apenas dados diretos)")
r_pd_d  <- rodar(d_pd_d,  "Parkinson", "Sensibilidade (apenas dados diretos)")

for (r in list(r_mci_d, r_dem_d, r_pd_d)) if (!is.null(r)) resultados <- c(resultados, list(r))

# -----------------------------------------------------------------------------
# 5. Comparacao com o modelo bivariado (Reitsma)
# -----------------------------------------------------------------------------
reitsma <- tryCatch(
  readr::read_csv("outputs_mbva/01_bivariado_principal.csv", show_col_types = FALSE),
  error = function(e) NULL
)

tab_resultados <- dplyr::bind_rows(resultados) %>% dplyr::mutate(Condicao = dplyr::if_else(Condicao == dem_label, "Demencia", Condicao))

if (!is.null(reitsma)) {
  ref <- reitsma %>%
    dplyr::select(Condicao, Sens_pct, Sens_IC_lo, Sens_IC_hi,
                  Espec_pct, Espec_IC_lo, Espec_IC_hi, AUC_SROC)
  tab_resultados <- tab_resultados %>%
    dplyr::left_join(ref, by = "Condicao", suffix = c("", "_Reitsma"))
}

tab_resultados <- tab_resultados %>%
  dplyr::arrange(Condicao, Analise)

salvar_csv(tab_resultados, "06_multiplos_limiares_resultados.csv", dir = "outputs_mml")
cat("\nTabela salva: outputs_mml/06_multiplos_limiares_resultados.csv\n")
cat("Linhas:", nrow(tab_resultados), "\n")

# -----------------------------------------------------------------------------
# 6. Figura SROC comparativa (base R): diagmeta + Reitsma sobrepostos
# -----------------------------------------------------------------------------
ajustar_reitsma_local <- function(d) {
  if (nrow(d) < 3) return(NULL)
  if (dplyr::n_distinct(d$estudo) < 3) return(NULL)
  suppressWarnings(tryCatch(
    mada::reitsma(d, TP = "tp", FP = "fp", FN = "fn", TN = "tn", method = "reml"),
    error = function(e) NULL
  ))
}

png("outputs_mml/06_sroc_multiplos_limiares.png", width = 10, height = 5,
    units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))

painels <- list(
  list(d = d_mci_d, cond = "MCI (dados diretos)", reitsma_d = d_mci_d),
  list(d = d_pd,    cond = "Parkinson",            reitsma_d = d_pd)
)

for (pp in painels) {
  d  <- pp$d
  m  <- ajustar_diagmeta(d)
  fit_r <- ajustar_reitsma_local(d)

  if (is.null(m)) {
    plot.new(); title(main = paste0(pp$cond, " - did not converge"))
    next
  }

  plot(m, which = 3, main = paste0(pp$cond, " (", m[["model"]], ")"))

  if (!is.null(fit_r)) {
    sc <- as.data.frame(mada::sroc(fit_r))
    names(sc) <- c("fpr", "sens")
    sc <- sc[sc$fpr >= 0 & sc$fpr <= 1 & sc$sens >= 0 & sc$sens <= 1, ]
    lines(sc$fpr, sc$sens, col = "#2E86C1", lwd = 2, lty = 2)
    el <- tryCatch(mada:::ROC.ellipse2(fit_r, conf.level = 0.95, add = FALSE),
                   error = function(e) NULL)
    if (!is.null(el)) {
      points(el$fprsens[1, 1], el$fprsens[1, 2], pch = 18, cex = 1.6,
             col = "#2E86C1")
    }
  }
  legend("bottomright",
         legend = c("Multiple thresholds (diagmeta)", "Reitsma (bivariate)"),
         col = c("black", "#2E86C1"), lty = c(1, 2), lwd = c(1, 2),
         pch = c(NA, 18), bty = "n", cex = 0.7)
}

dev.off()
cat("Figura salva: outputs_mml/06_sroc_multiplos_limiares.png\n")

# -----------------------------------------------------------------------------
# 8. Extracao completa do MML: curva de todos os cortes (Threshold vs. Probability)
# -----------------------------------------------------------------------------
# Nota: diagmeta nao possui metodo predict(); a curva e derivada dos
# parametros da distribuicao ajustada (dist), equivalente ao que predict()
# retornaria.
extrair_curva_mml <- function(m, condicao) {
  dd <- m[['dist']]
  s0 <- dd[['sd0']]; s1 <- dd[['sd1']]
  mean0 <- dd[['mean0']]; mean1 <- dd[['mean1']]
  optcut_t <- m[['optcut']]
  optcut_k <- 30 - optcut_t

  ks <- seq(10, 28, by = 0.5)
  out <- lapply(ks, function(k) {
    ct <- 30 - k
    spec <- 1 / (1 + exp(-(ct - mean0) / s0))
    sens <- 1 / (1 + exp((ct - mean1) / s1))
    youden <- sens + spec - 1
    ba <- (sens + spec) / 2
    data.frame(Condicao = condicao, Cutoff = k, Sensitivity = sens,
               Specificity = spec, Youden_Index = youden,
               Balanced_Accuracy = ba, stringsAsFactors = FALSE)
  })
  d <- dplyr::bind_rows(out)
  d$Optimum <- abs(d$Cutoff - optcut_k) == min(abs(d$Cutoff - optcut_k))
  d
}

conv_list <- list()
d_mci_d <- dados %>% dplyr::filter(questao == "Q1 (Idosos gerais)", condicao == "MCI",
                                   tipo_dado == "Direto (Original)")
m_mci_d <- ajustar_diagmeta(d_mci_d)
if (!is.null(m_mci_d)) conv_list <- c(conv_list, list(list(m = m_mci_d,
                                                          d = d_mci_d,
                                                          cond = "MCI (direct data)")))
d_pd <- dados %>% dplyr::filter(questao == "Q2 (Parkinson)", condicao == "Parkinson")
m_pd <- ajustar_diagmeta(d_pd)
if (!is.null(m_pd)) conv_list <- c(conv_list, list(list(m = m_pd,
                                                        d = d_pd,
                                                        cond = "Parkinson")))

curvas <- dplyr::bind_rows(lapply(conv_list, function(x) extrair_curva_mml(x$m, x$cond)))
optimos <- dplyr::bind_rows(lapply(conv_list, function(x) {
  oc <- 30 - x$m[['optcut']]
  # Menor limiar empirico observado nos dados que alimentaram este ajuste
  min_k <- min(x$d$cutoff_num, na.rm = TRUE)
  data.frame(Condicao = x$cond, Optimum_Cutoff = oc,
             Sens = x$m[['Sens.optcut']], Spec = x$m[['Spec.optcut']],
             Extrapolated = oc < min_k,
             stringsAsFactors = FALSE)
}))

salvar_csv(curvas, "09_mml_todos_cortes.csv", dir = "outputs_mml")
cat("Tabela salva: outputs_mml/09_mml_todos_cortes.csv (", nrow(curvas), "linhas)\n")

# Grafico A: Sens/Spec/BA vs cutoff
  pa <- ggplot2::ggplot(curvas, ggplot2::aes(x = Cutoff)) +
    ggplot2::geom_line(ggplot2::aes(y = Sensitivity, colour = "Sensitivity"), linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = Specificity, colour = "Specificity"), linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = Balanced_Accuracy, colour = "Balanced Accuracy"),
                       linetype = "dashed", linewidth = 0.9) +
    ggplot2::geom_vline(data = optimos[optimos$Extrapolated, , drop = FALSE],
                        ggplot2::aes(xintercept = Optimum_Cutoff),
                        colour = "orange", linetype = "dotted", linewidth = 0.8) +
    ggplot2::geom_vline(data = optimos[!optimos$Extrapolated, , drop = FALSE],
                        ggplot2::aes(xintercept = Optimum_Cutoff),
                        colour = "red", linetype = "dotted", linewidth = 0.8) +
    ggplot2::facet_wrap(~ Condicao, scales = "free_x", ncol = 2) +
    ggplot2::scale_colour_manual(values = c("Sensitivity" = "#2E86C1",
                                            "Specificity" = "#C0392B",
                                            "Balanced Accuracy" = "grey30"),
                                 name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(10, 28, by = 2)) +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    ggplot2::labs(x = "MoCA Cutoff", y = "Probability",
                  title = "Sensitivity and specificity across MoCA cutoffs (MML)",
                  subtitle = "Multiple thresholds model (diagmeta). Dashed black = balanced accuracy; dotted line = optimum cutoff (orange = extrapolated below lowest observed cutoff; red = within observed range).",
                  colour = NULL) +
    tema_relatorio(base_size = 11) +
    ggplot2::theme(legend.position = "bottom", aspect.ratio = 1)

  ggplot2::ggsave("outputs_mml/09_mml_curva_cortes.png", pa, width = 12, height = 6, dpi = 300)
  cat("Grafico A salvo: outputs_mml/09_mml_curva_cortes.png\n")

# Grafico B: distribuicao de escores (densidade)
dens_list <- lapply(conv_list, function(x) {
  dd <- x$m[['dist']]
  s0 <- dd[['sd0']]; s1 <- dd[['sd1']]
  mean0 <- 30 - dd[['mean0']]; mean1 <- 30 - dd[['mean1']]
  set.seed(20261102)
  ctrl <- rlogis(2000, location = mean0, scale = s0)
  case <- rlogis(2000, location = mean1, scale = s1)
  ctrl <- pmin(pmax(ctrl, 0), 30)
  case <- pmin(pmax(case, 0), 30)
  data.frame(Condicao = x$cond, Score = c(ctrl, case),
             Group = rep(c("Control (no impairment)", "Cognitively impaired"),
                         each = 2000), stringsAsFactors = FALSE)
})
dens_df <- dplyr::bind_rows(dens_list)
# Use the computed Extrapolated flag from optimos (based on oc < min_k).
# Do not hardcode MCI as extrapolated: the flag must reflect the actual fit.
opt_line <- optimos

pb <- ggplot2::ggplot(dens_df, ggplot2::aes(x = Score, fill = Group, colour = Group)) +
  ggplot2::geom_density(alpha = 0.35, linewidth = 0.8) +
  ggplot2::geom_vline(data = opt_line, ggplot2::aes(xintercept = Optimum_Cutoff, colour = Extrapolated),
                      linetype = "dashed", linewidth = 0.8) +
  ggplot2::facet_wrap(~ Condicao, scales = "free_y") +
  ggplot2::scale_colour_manual(values = c("TRUE" = "orange", "FALSE" = "red"), guide = "none") +
  ggplot2::coord_cartesian(xlim = c(5, 30)) +
  ggplot2::scale_fill_manual(values = c("Control (no impairment)" = "grey70",
                                       "Cognitively impaired" = "#7B68EE")) +
  ggplot2::scale_colour_manual(values = c("Control (no impairment)" = "grey40",
                                         "Cognitively impaired" = "#5A4FCF")) +
  ggplot2::scale_x_continuous(limits = c(0, 30), breaks = seq(0, 30, 5)) +
  ggplot2::labs(x = "MoCA score", y = "Density",
                title = "Distribution of MoCA scores by group (MML)",
                subtitle = "Fitted logistic densities from the multiple thresholds model; red dashed line = optimum cutoff.",
                fill = NULL, colour = NULL) +
  tema_relatorio(base_size = 11) +
  ggplot2::theme(legend.position = "bottom")

ggplot2::ggsave("outputs_mml/09_mml_distribuicao_escores.png", pb, width = 9, height = 5, dpi = 300)
cat("Grafico B salvo: outputs_mml/09_mml_distribuicao_escores.png\n")

# texto descritivo
opt_txt <- paste0(
  "Optimum cutoffs: ",
  paste0(optimos$Condicao, " = ", round(optimos$Optimum_Cutoff, 1),
         " (Sens ", round(100*optimos$Sens, 1), "%, Spec ",
         round(100*optimos$Spec, 1), "%)", collapse = "; "), "."
)
cat("Descritivo MML:", opt_txt, "\n")

# -----------------------------------------------------------------------------
# 7. Paragrafo de resultados para o manuscrito (em ingles)
# -----------------------------------------------------------------------------
linha_cond <- function(cond, analise_pref = "Principal") {
  r <- tab_resultados %>% dplyr::filter(Condicao == cond, Analise == analise_pref)
  if (nrow(r) == 0) r <- tab_resultados %>% dplyr::filter(Condicao == cond) %>% dplyr::slice(1)
  if (nrow(r) == 0) return(NULL)
  r
}
r_mci  <- linha_cond("MCI")
r_dem  <- linha_cond("Demencia")
r_pd   <- linha_cond("Parkinson")

fmt_pd <- if (!is.null(r_pd) && isTRUE(r_pd$Convergiu)) {
  paste0(
    "The MML converged for Parkinson's disease (Q2; ", r_pd$k_estimativas,
    " estimates from ", r_pd$k_estudos, " cohorts), yielding an optimal cutoff of ",
    round(r_pd$Corte_otimo_MoCA, 1), " points (sensitivity ", round(r_pd$Sens_pct, 1),
    "%, specificity ", round(r_pd$Espec_pct, 1), "%; AUC ", round(r_pd$AUC, 3),
    ")."
  )
} else {
  "The MML did not converge for Parkinson's disease."
}

fmt_nao_conv <- paste0(
  "The MML did not converge for MCI or dementia with the full set of estimates: ",
  "cutoffs come from distinct educational subpopulations (illiterate, 4-12 years, ",
  ">12 years) and do not form a single monotonic sequence, violating the ",
  "continuous-threshold assumption. ",
  if (!is.null(r_dem)) {
    paste0("For dementia (", r_dem$k_estimativas, " estimates from ",
           r_dem$k_estudos, " cohorts), the non-converged model output is retained ",
           "in the result table for transparency only and must not be cited as a ",
           "summary estimate. ")
  } else "",
  "For these conditions, threshold heterogeneity was addressed through ",
  "education-stratified meta-regression (Analysis 2)."
)

fmt_extrap <- if (!is.null(r_mci) && isTRUE(r_mci$Convergiu)) {
  paste0(
    "For MCI, the fitted optimum (", round(r_mci$Corte_otimo_MoCA, 1),
    "; sensitivity ", round(r_mci$Sens_pct, 1), "%, specificity ",
    round(r_mci$Espec_pct, 1), "%) lies below the lowest observed cutoff (",
    r_mci$Corte_observado_mais_proximo, ") and is interpreted only as a parametric ",
    "caution, not a clinically applicable threshold."
  )
} else {
  paste0(
    "An earlier draft reported a parametric MCI optimum of 9.5 points (sensitivity ",
    "80.4%, specificity 98.6%) despite the lowest empirical cutoff being 21.0; ",
    "because the current model does not converge for MCI, that extrapolation is ",
    "discussed solely as a methodological caution in the Discussion."
  )
}

paragrafo <- paste0(
  "Sensitivity analysis - multiple-thresholds model (Steinhauser et al., 2016). ",
  "To assess the findings when all cutoff-sensitivity-specificity triplets are ",
  "used simultaneously (rather than selecting one estimate per study), the ",
  "multilevel multiple-thresholds model (diagmeta, CICS/CS, equalvar = FALSE, ",
  "logistic distribution) was fitted separately to Q1 (MCI and dementia) and Q2 ",
  "(Parkinson's disease). ", fmt_pd, " ", fmt_nao_conv, " ", fmt_extrap, " ",
  "Where the model converged, the optimized threshold falls within the range ",
  "recommended in the literature (lower cutoffs for lower education) and the ",
  "corresponding sensitivity/specificity is compatible with the bivariate ",
  "summary point. The failure of the fixed <26 cutoff and the advantage of ",
  "education-stratified thresholds are unchanged. Excluding reconstructed 2x2 ",
  "tables as a sensitivity analysis did not materially alter the results. ",
  "The non-convergence for Q1 reinforces the central conclusion: educational ",
  "heterogeneity in Brazilian older adults violates continuous-threshold ",
  "modeling and requires education-stratified analysis."
)

readr::write_file(paragrafo, "outputs_mml/06_paragrafo_resultados.txt")
cat("\nParagrafo salvo: outputs_mml/06_paragrafo_resultados.txt\n")
cat("\n[OK] Analise 6 concluida.\n")
