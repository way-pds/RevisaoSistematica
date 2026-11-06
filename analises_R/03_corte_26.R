# =============================================================================
# 03_corte_26.R
# ANALISE 3 ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â Sensibilidade restrita ao corte fixo <26
#
# Objetivo: isolar o "dano" do padrao internacional <26, sem a contaminacao
# de cortes derivados (que naturalmente otimizam sens/espec na amostra).
#
# ATENCAO (limitacao critica): apenas 4 estimativas usam <26 e uma delas
# (Breder 2017) nao tem controles (FP=0, TN=0), sendo inutil para
# especificidade. Restam k=3 estimativas de 3 estudos. Um modelo bivariado
# com 3 estudos e instavel (a correlacao entre sens e espec atinge o limite
# -1), por isso:
#   (1) o modelo de Reitsma e reportado, mas com aviso explicito;
#   (2) o resultado principal deste subgrupo e o pooling univariado de
#       logit(sens) e logit(espec) com Knapp-Hartung, que nao estima rho;
#   (3) a interpretacao e descritiva/comparativa, nao confirmatoria.
#
# Saidas:
#   outputs/03_corte26_descritivo.csv
#   outputs/03_corte26_modelos.csv
#   outputs/03_corte26_vs_referencia.csv
#   outputs/fig_03_corte26.png
# =============================================================================

source("R/prep_dados.R")
source("R/utils.R")
suppressPackageStartupMessages({library(mada); library(metafor)})

d26 <- corte_26 %>%
  filter(elegivel_bivariado) %>%
  droplevels()

# -----------------------------------------------------------------------------
# 1. Tabela descritiva de TODAS as estimativas <26 (inclui a invalida)
# -----------------------------------------------------------------------------
tab_desc <- corte_26 %>%
  mutate(
    Sens_pct = 100 * sens,
    Espec_pct = if_else(n_controles > 0, 100 * spec, NA_real_),
    Incluida_modelo = elegivel_bivariado,
    Motivo_exclusao = if_else(
      elegivel_bivariado, "",
      "Sem controles (FP=0, TN=0): nÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â£o informa especificidade"
    )
  ) %>%
  select(id, estudo, populacao, corte, tipo_corte_raw, educ_cat,
         tp, fp, fn, tn, n_casos, n_controles,
         Sens_pct, Espec_pct, Incluida_modelo, Motivo_exclusao) %>%
  arrange(estudo)

salvar_csv(tab_desc, "03_corte26_descritivo.csv", dir = "outputs_mbva")

cat("\n================ ANALISE 3 ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€šÃ‚Â CORTE FIXO <26 ================\n")
print(as.data.frame(tab_desc), row.names = FALSE, digits = 1)
cat("\nEstimativas elegiveis:", nrow(d26), "| Estudos:", n_distinct(d26$estudo), "\n")

# -----------------------------------------------------------------------------
# 2. Modelo bivariado (com aviso) e pooling univariado (resultado principal)
# -----------------------------------------------------------------------------
fit_biv <- ajustar_reitsma(d26)
  tab_biv <- if (!is.null(fit_biv)) {
    extrair_reitsma(fit_biv, "Fixed <26 - Reitsma (k=3, unstable)", "MCI/Dementia") %>%
      mutate(Metodo = "Reitsma bivariate (REML)")
  } else {
    tibble::tibble(Modelo = "Fixed <26 - Reitsma (k=3, unstable)",
                   Condicao = "MCI/Dementia", k_estimativas = nrow(d26),
                   k_estudos = n_distinct(d26$estudo),
                   Sens_pct = NA, Espec_pct = NA, AUC_SROC = NA,
                   Metodo = "Reitsma bivariate (REML) - not estimable")
  }
  
  tab_univ <- pool_univariado(d26, "Fixed <26 - univariate pooling (main result)") %>%
    mutate(Condicao = "MCI/Dementia", AUC_SROC = NA_real_, rho = NA_real_,
           I2_Zhou_pct = NA_real_, Metodo = metodo) %>%
    select(-metodo)

# Referencia Q1 (todos os cortes) para comparacao
fit_ref <- ajustar_reitsma(q1_amplo %>% filter(elegivel_bivariado))
  tab_ref <- extrair_reitsma(fit_ref, "Q1 - all cutoffs (reference)", "Combinado") %>%
  mutate(Metodo = "Reitsma bivariado (REML)")

# Empilha com colunas comuns
tab_modelos <- bind_rows(
  tab_biv %>% mutate(across(any_of(c("AUC_SROC","rho","I2_Zhou_pct")), as.numeric)),
  tab_univ,
  tab_ref %>% mutate(across(any_of(c("rho","I2_Zhou_pct")), as.numeric))
) %>%
  mutate(Nota = case_when(
    str_detect(Modelo, "Reitsma") ~ "k=3: rho no limite; usar apenas como sensibilidade.",
    str_detect(Modelo, "univariado") ~ "NÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â£o modela a correlaÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â§ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â£o entre sens e espec; IC de Knapp-Hartung.",
    TRUE ~ "ReferÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Âªncia da Q1 (todos os tipos de corte)."
  ))

salvar_csv(tab_modelos, "03_corte26_modelos.csv", dir = "outputs_mbva")

print(as.data.frame(tab_modelos %>%
  select(Modelo, k_estimativas, k_estudos, Sens_pct, Sens_IC_lo, Sens_IC_hi,
         Espec_pct, Espec_IC_lo, Espec_IC_hi, AUC_SROC)), row.names = FALSE, digits = 1)

# -----------------------------------------------------------------------------
# 3. Diferenca absoluta vs. referencia Q1 (apenas descritiva)
# -----------------------------------------------------------------------------
sens_ref  <- tab_ref$Sens_pct[1]
espec_ref <- tab_ref$Espec_pct[1]
tab_diff <- tab_univ %>%
  transmute(
    Comparacao = "Corte <26 (univariado) vs. Q1 todos os cortes",
    Sens_corte26 = Sens_pct, Sens_Q1 = sens_ref, delta_Sens_pp = Sens_pct - sens_ref,
    Espec_corte26 = Espec_pct, Espec_Q1 = espec_ref, delta_Espec_pp = Espec_pct - espec_ref
  )
salvar_csv(tab_diff, "03_corte26_vs_referencia.csv", dir = "outputs_mbva")

cat("\n--- Diferenca vs. Q1 (todos os cortes) ---\n")
print(as.data.frame(tab_diff), row.names = FALSE, digits = 1)

# -----------------------------------------------------------------------------
# 4. Forest plot do subgrupo <26
# -----------------------------------------------------------------------------
wilson <- function(x, n, conf = 0.95) {
  p <- x / n; z <- qnorm(1 - (1 - conf) / 2); den <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / den
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(max(0, centro - half), min(1, centro + half))
}

d_plot <- d26 %>%
  rowwise() %>%
  mutate(
    s_lo = 100 * wilson(tp, n_casos)[1], s_hi = 100 * wilson(tp, n_casos)[2],
    e_lo = 100 * wilson(tn, n_controles)[1], e_hi = 100 * wilson(tn, n_controles)[2]
  ) %>%
  ungroup() %>%
  mutate(rotulo = paste0(estudo, "\n(", corte, ")"))

longo <- bind_rows(
  d_plot %>% transmute(rotulo, metrica = "Sensibilidade",
                       est = 100 * sens, lo = s_lo, hi = s_hi, n = n_casos),
  d_plot %>% transmute(rotulo, metrica = "Especificidade",
                       est = 100 * spec, lo = e_lo, hi = e_hi, n = n_controles)
) %>%
  mutate(metrica = factor(metrica, levels = c("Sensibilidade", "Especificidade")))

pool_long <- tibble::tibble(
  metrica = factor(c("Sensibilidade", "Especificidade"),
                   levels = c("Sensibilidade", "Especificidade")),
  valor = c(tab_univ$Sens_pct, tab_univ$Espec_pct)
)

p3 <- ggplot(longo, aes(x = est, y = rotulo)) +
  geom_vline(data = pool_long, aes(xintercept = valor), linetype = "dashed",
             colour = "grey30") +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y",
                width = 0.12, colour = "grey35") +
  geom_point(aes(size = n), shape = 18, colour = "#C0392B") +
  facet_wrap(~ metrica, scales = "free_x") +
  scale_size_continuous(range = c(2, 4.5), name = "Total N") +
  labs(x = "Estimate and 95% CI (Wilson), %", y = NULL,
       title = "Fixed <26 cutoff alone (k = 3 estimates)",
       subtitle = paste0("Dashed line: univariate random-effects pooling (Knapp-Hartung).\n",
                         "Point size proportional to group N.")) +
  tema_relatorio()

ggsave("outputs_mbva/fig_03_corte26.png", p3, width = 9.5, height = 5, dpi = 300)

cat("\n[OK] Analise 3 concluida.\n")
