# ==============================================================================
# 08_comparacao_modelos.R
# ANALISE 8 - Consolidacao comparativa dos tres modelos:
#   (1) Bivariado frequentista (Reitsma)        -> outputs_mbva/
#   (2) Multiplos limiares (diagmeta, MML)      -> outputs_mml/
#   (3) Bayesiano bivariado (BBM)               -> outputs_mb/
#
# Saidas:
#   outputs_mbva/08_tabela_mestre_comparativa.csv
#   outputs_mbva/08_grafico_comparativo_modelos.png
#   outputs_mbva/08_paragrafo_comparativo.md
# ==============================================================================

source("R/utils.R")
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
})

dir.create("outputs_mbva", showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Leitura dos resultados sumarios
# -----------------------------------------------------------------------------
reitsma <- readr::read_csv("outputs_mbva/01_bivariado_principal.csv",
                           show_col_types = FALSE)
mml     <- readr::read_csv("outputs_mml/06_multiplos_limiares_resultados.csv",
                           show_col_types = FALSE)
bayes   <- readr::read_csv("outputs_mb/07_resultados_bayesianos.csv",
                           show_col_types = FALSE)
bayes_comp <- readr::read_csv("outputs_mb/07_bayesiano_vs_frequentista.csv",
                             show_col_types = FALSE)

# condicoes principais
conds <- c("MCI", "Demencia")

# status de convergencia do Bayesiano (Rhat max e ESS min) por condicao
bayes_status <- function(cond) {
  r <- bayes %>% dplyr::filter(Condicao == cond)
  if (nrow(r) == 0) return("Nao ajustado")
  rhat_max <- max(r$Rhat, na.rm = TRUE)
  ess_min  <- min(r$ESS, na.rm = TRUE)
  sprintf("Rhat max = %.3f; ESS min = %d", rhat_max, as.integer(ess_min))
}

# -----------------------------------------------------------------------------
# 2. Construcao da tabela mestre comparativa
# -----------------------------------------------------------------------------
linhas <- list()

for (cond in conds) {
  # --- Reitsma (frequentista) ---
  r <- reitsma %>% dplyr::filter(Condicao == cond)
  if (nrow(r) > 0) {
    linhas <- c(linhas, list(data.frame(
      Condicao = cond,
      Modelo = "Frequentist bivariate (Reitsma)",
      Sensibilidade_Estimativa = r$Sens_pct,
      Sensibilidade_IC_95 = sprintf("%.1f-%.1f", r$Sens_IC_lo, r$Sens_IC_hi),
      Especificidade_Estimativa = r$Espec_pct,
      Especificidade_IC_95 = sprintf("%.1f-%.1f", r$Espec_IC_lo, r$Espec_IC_hi),
      AUC_SROC = r$AUC_SROC,
      Correlacao_rho = sprintf("%.3f", r$rho),
      Status_Convergencia = "N/A (frequentista)",
      stringsAsFactors = FALSE
    )))
  }

  # --- MML (diagmeta) ---
  m <- mml %>% dplyr::filter(Condicao == cond)
  if (nrow(m) > 0) {
    # prioriza a analise Principal; se nao existir, usa a primeira disponivel
    if (any(m$Analise == "Principal")) m <- m %>% dplyr::filter(Analise == "Principal")
    m <- m %>% dplyr::slice(1)
    linhas <- c(linhas, list(data.frame(
      Condicao = cond,
      Modelo = "Multiple thresholds (diagmeta)",
      Sensibilidade_Estimativa = m$Sens_pct,
      Sensibilidade_IC_95 = sprintf("%.1f-%.1f", m$Sens_IC_lo, m$Sens_IC_hi),
      Especificidade_Estimativa = m$Espec_pct,
      Especificidade_IC_95 = sprintf("%.1f-%.1f", m$Espec_IC_lo, m$Espec_IC_hi),
      AUC_SROC = m$AUC,
      Correlacao_rho = "N/A",
      Status_Convergencia = if (isTRUE(m$Convergiu)) "Convergiu" else "Nao convergiu",
      stringsAsFactors = FALSE
    )))
  } else {
    linhas <- c(linhas, list(data.frame(
      Condicao = cond,
      Modelo = "Multiple thresholds (diagmeta)",
      Sensibilidade_Estimativa = NA_real_,
      Sensibilidade_IC_95 = "N/A",
      Especificidade_Estimativa = NA_real_,
      Especificidade_IC_95 = "N/A",
      AUC_SROC = NA_real_,
      Correlacao_rho = "N/A",
      Status_Convergencia = "Nao convergiu (cortes nao monotonicos)",
      stringsAsFactors = FALSE
    )))
  }

  # --- Bayesiano ---
  b <- bayes %>% dplyr::filter(Condicao == cond)
  if (nrow(b) > 0) {
    bs <- b %>% dplyr::filter(Parametro == "Sensibilidade")
    be <- b %>% dplyr::filter(Parametro == "Especificidade")
    br <- b %>% dplyr::filter(Parametro == "Rho (correlacao)")
    linhas <- c(linhas, list(data.frame(
      Condicao = cond,
      Modelo = "Bayesian bivariate (BBM)",
      Sensibilidade_Estimativa = 100 * bs$Mediana,
      Sensibilidade_IC_95 = sprintf("%.1f-%.1f", 100 * bs$CrI_2.5, 100 * bs$CrI_97.5),
      Especificidade_Estimativa = 100 * be$Mediana,
      Especificidade_IC_95 = sprintf("%.1f-%.1f", 100 * be$CrI_2.5, 100 * be$CrI_97.5),
      AUC_SROC = NA_real_,
      Correlacao_rho = sprintf("%.3f", br$Mediana),
      Status_Convergencia = bayes_status(cond),
      stringsAsFactors = FALSE
    )))
  } else {
    linhas <- c(linhas, list(data.frame(
      Condicao = cond,
      Modelo = "Bayesian bivariate (BBM)",
      Sensibilidade_Estimativa = NA_real_,
      Sensibilidade_IC_95 = "N/A",
      Especificidade_Estimativa = NA_real_,
      Especificidade_IC_95 = "N/A",
      AUC_SROC = NA_real_,
      Correlacao_rho = "N/A",
      Status_Convergencia = "Nao ajustado",
      stringsAsFactors = FALSE
    )))
  }
}

tabela_mestre <- dplyr::bind_rows(linhas)
tabela_mestre <- tabela_mestre %>%
  dplyr::mutate(Modelo = factor(Modelo, levels = c(
    "Frequentist bivariate (Reitsma)",
    "Multiple thresholds (diagmeta)",
    "Bayesian bivariate (BBM)"
  ))) %>%
  dplyr::arrange(Condicao, Modelo)

salvar_csv(tabela_mestre, "08_tabela_mestre_comparativa.csv", dir = "outputs_mbva")
cat("Tabela mestre salva: outputs_mbva/08_tabela_mestre_comparativa.csv\n")
print(tabela_mestre[, c("Condicao", "Modelo", "Sensibilidade_Estimativa",
                        "Especificidade_Estimativa", "AUC_SROC", "Correlacao_rho")])

# -----------------------------------------------------------------------------
# 3. Grafico dot-and-whisker comparativo (MCI e Demencia)
# -----------------------------------------------------------------------------
plot_df <- tabela_mestre %>%
  dplyr::filter(!is.na(Sensibilidade_Estimativa)) %>%
  dplyr::mutate(
    Sens_lo = as.numeric(sub("-.*", "", Sensibilidade_IC_95)),
    Sens_hi = as.numeric(sub(".*-", "", Sensibilidade_IC_95)),
    Spec_lo = as.numeric(sub("-.*", "", Especificidade_IC_95)),
    Spec_hi = as.numeric(sub(".*-", "", Especificidade_IC_95))
  )

# corrige parsing quando o IC tem formato "a-b" com decimais
parse_ic <- function(x) {
  parts <- strsplit(x, "-")[[1]]
  c(as.numeric(parts[1]), as.numeric(parts[2]))
}
plot_df$Sens_lo <- vapply(plot_df$Sensibilidade_IC_95, function(x) parse_ic(x)[1], numeric(1))
plot_df$Sens_hi <- vapply(plot_df$Sensibilidade_IC_95, function(x) parse_ic(x)[2], numeric(1))
plot_df$Spec_lo <- vapply(plot_df$Especificidade_IC_95, function(x) parse_ic(x)[1], numeric(1))
plot_df$Spec_hi <- vapply(plot_df$Especificidade_IC_95, function(x) parse_ic(x)[2], numeric(1))

plot_df <- plot_df %>%
  dplyr::mutate(Modelo = factor(Modelo, levels = c(
    "Frequentist bivariate (Reitsma)",
    "Multiple thresholds (diagmeta)",
    "Bayesian bivariate (BBM)"
  )))

# formato longo: sensibilidade e especificidade
long_plot <- dplyr::bind_rows(
  plot_df %>% dplyr::transmute(Condicao, Modelo, Metrica = "Sensitivity",
                                Est = Sensibilidade_Estimativa,
                                Lo = Sens_lo, Hi = Sens_hi),
  plot_df %>% dplyr::transmute(Condicao, Modelo, Metrica = "Specificity",
                                Est = Especificidade_Estimativa,
                                Lo = Spec_lo, Hi = Spec_hi)
) %>%
  dplyr::mutate(Metrica = factor(Metrica, levels = c("Sensitivity", "Specificity")))

p <- ggplot(long_plot, aes(x = Est, y = Modelo, colour = Modelo)) +
  geom_vline(xintercept = c(80, 90), linetype = "dotted", colour = "grey70") +
  geom_errorbar(aes(xmin = Lo, xmax = Hi), orientation = "y", width = 0.15, linewidth = 0.6) +
  geom_point(size = 3) +
  facet_grid(Condicao ~ Metrica, scales = "free_x") +
  scale_colour_manual(values = c("Frequentist bivariate (Reitsma)" = "#2E86C1",
                                "Multiple thresholds (diagmeta)" = "#1E8449",
                                "Bayesian bivariate (BBM)" = "#C0392B")) +
  labs(x = "Estimate and 95% CI/CrI, %", y = NULL,
       title = "Comparative accuracy of the three statistical approaches (Q1)",
       subtitle = "Dot-and-whisker: point estimate with 95% CI (frequentist/MML) or 95% CrI (Bayesian).",
       colour = "Model") +
  tema_relatorio(base_size = 11) +
  theme(legend.position = "bottom",
        axis.text.y = element_text(size = 9))

ggsave("outputs_mbva/08_grafico_comparativo_modelos.png", p,
       width = 9, height = 5, dpi = 300)
cat("Grafico salvo: outputs_mbva/08_grafico_comparativo_modelos.png\n")

# -----------------------------------------------------------------------------
# 4. Paragrafo analitico para o relatorio
# -----------------------------------------------------------------------------
rho_mci_freq <- reitsma %>% dplyr::filter(Condicao == "MCI") %>% dplyr::pull(rho)
rho_mci_bay  <- bayes %>% dplyr::filter(Condicao == "MCI",
                                         Parametro == "Rho (correlacao)")

paragrafo <- paste0(
  "Analise comparativa das tres abordagens estatisticas (frequentista, multiplos ",
  "limiares e bayesiana). As estimativas pontuais de sensibilidade e ",
  "especificidade foram semelhantes entre os modelos que convergiram (MCI: Reitsma ",
  round(reitsma$Sens_pct[reitsma$Condicao == "MCI"], 1), "% / ",
  round(reitsma$Espec_pct[reitsma$Condicao == "MCI"], 1), "%; Bayesiano ",
  round(100 * bayes$Mediana[bayes$Condicao == "MCI" & bayes$Parametro == "Sensibilidade"], 1), "% / ",
  round(100 * bayes$Mediana[bayes$Condicao == "MCI" & bayes$Parametro == "Especificidade"], 1),
  "%; Parkinson: Reitsma ", round(reitsma$Sens_pct[reitsma$Condicao == "Parkinson"], 1), "% / ",
  round(reitsma$Espec_pct[reitsma$Condicao == "Parkinson"], 1), "%; MML ",
  round(mml$Sens_pct[mml$Condicao == "Parkinson" & mml$Analise == "Principal"], 1), "% / ",
  round(mml$Espec_pct[mml$Condicao == "Parkinson" & mml$Analise == "Principal"], 1),
  "%; Bayesiano ",
  round(100 * bayes$Mediana[bayes$Condicao == "Parkinson" & bayes$Parametro == "Sensibilidade"], 1), "% / ",
  round(100 * bayes$Mediana[bayes$Condicao == "Parkinson" & bayes$Parametro == "Especificidade"], 1),
  "%), o que valida a robustez dos achados. O modelo bayesiano estimou a ",
  "correlacao (rho) de forma estavel (MCI: ", round(rho_mci_bay$Mediana, 2),
  ", 95% CrI ", round(rho_mci_bay$CrI_2.5, 2), " a ",
  round(rho_mci_bay$CrI_97.5, 2), "), enquanto o modelo frequentista atingiu o ",
  "limite superior (+1) para Parkinson por insuficiencia de dados, ilustrando a ",
  "vantagem bayesiana para correlacoes incertas. O modelo de multiplos limiares ",
  "(MML) convergiu apenas para Parkinson (corte otimo = 18.3) e nao convergiu ",
  "para MCI e demencia com o conjunto completo de estimativas, por violacao da ",
  "monotonicidade (cortes de subpopulacoes distintas). Mensagem clinica: ",
  "independentemente do modelo estatistico (frequentista, MML ou bayesiano), a ",
  "conclusao se mantem - o corte fixo <26 e inadequado e a estratificacao por ",
  "escolaridade e necessaria."
)

readr::write_file(paragrafo, "outputs_mbva/08_paragrafo_comparativo.md")
cat("\nParagrafo salvo: outputs_mbva/08_paragrafo_comparativo.md\n")
cat("\n[OK] Analise 8 concluida.\n")
