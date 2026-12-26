# =============================================================================
# 02_meta_regressao.R
# ANALISE 2 — Meta-regressao por escolaridade e tipo de corte
#
# Pergunta: a escolaridade da amostra e o tipo de corte predizem a acuracia
# sumaria? Em particular, a especificidade cai quando a amostra inclui
# analfabetos/<4 anos e o corte fixo <26 e usado?
#
# Estrategia (a decisao mais importante deste script):
#  * `mada::reitsma` NAO aceita covariaveis; por isso a meta-regressao e feita
#    com `metafor::rma.mv`, com logit(sens) e logit(espec) como desfechos
#    separados e efeito aleatorio de ESTUDO (~1|estudo), que acomoda a
#    dependencia entre multiplas estimativas do mesmo artigo.
#  * Modela-se logit(ESPECIFICIDADE), e nao logit(FPR): assim o sinal dos
#    coeficientes e diretamente interpretavel (coef negativo = pior espec.).
#  * Escolaridade entra como binaria (incluiu vs. excluiu <4 anos). A categoria
#    "nao reportado" nao existe na Q1 (apenas Breder 2017, Q2), portanto nao e
#    estimavel neste conjunto.
#  * LIMITACAO ESTRUTURAL: na Q1, todas as estimativas que incluíram <4 anos
#    vem do Cesar 2019. O moderador e, portanto, quase um contraste entre
#    estudos. Isso e reportado explicitamente e complementado por contrastes
#    INTRAESTUDO (mesma amostra, cortes diferentes), que nao sofrem esse viés.
#
# Saidas:
#   outputs/02_meta_regressao_coeficientes.csv
#   outputs/02_meta_regressao_modelos.csv
#   outputs/02_predicoes_cenarios.csv
#   outputs/02_contrastes_intraestudo.csv
#   outputs/02_estudos_meta_regressao.csv   (k=5 estudos / 19 estimativas)
#   outputs/fig_02_meta_regressao.png
# =============================================================================

source("R/prep_dados.R")
source("R/utils.R")
suppressPackageStartupMessages(library(metafor))

# -----------------------------------------------------------------------------
# 1. Base da Q1 no formato metafor
#    Variancia de logit(p) pelo metodo delta: 1/x + 1/(n-x), com correcao 0,5
#    ja aplicada em prep_dados.R quando ha celula zero.
# -----------------------------------------------------------------------------
d_q1 <- q1_amplo %>%
  filter(elegivel_bivariado) %>%
  droplevels() %>%
  mutate(
    yi_s = log(tp_c / fn_c), vi_s = 1 / tp_c + 1 / fn_c,
    yi_e = log(tn_c / fp_c), vi_e = 1 / tn_c + 1 / fp_c
  )

# Auditoria do conjunto de estudos/estimativas (comentarios 12 e 30 do revisor)
tab_estudos_mr <- d_q1 %>%
  dplyr::group_by(estudo, condicao, educ_cat, educ_bin) %>%
  dplyr::summarise(k_estimativas = dplyr::n(),
                   ids = paste(id, collapse = "; "), .groups = "drop") %>%
  dplyr::arrange(estudo, condicao)
salvar_csv(tab_estudos_mr, "02_estudos_meta_regressao.csv")
cat("Meta-regressao: k =", dplyr::n_distinct(d_q1$estudo), "estudos /",
    nrow(d_q1), "estimativas (limite convencional: ~10 estudos)\n")

# -----------------------------------------------------------------------------
# 2. Ajuste dos modelos
# -----------------------------------------------------------------------------
ajustar_mv <- function(yi, vi, mods, dados) {
  tryCatch(
    metafor::rma.mv(yi, vi, mods = mods, random = ~ 1 | estudo,
                    data = dados, method = "REML", test = "t", dfs = "contain"),
    error = function(e) NULL
  )
}

espec <- list(
  list(id = "SENS_ajustado",   desfecho = "Sensibilidade",  yi = "yi_s", vi = "vi_s",
       mods = ~ educ_bin + tipo_corte_grupo + condicao),
  list(id = "ESPEC_ajustado",  desfecho = "Especificidade", yi = "yi_e", vi = "vi_e",
       mods = ~ educ_bin + tipo_corte_grupo + condicao),
  list(id = "SENS_bruto",      desfecho = "Sensibilidade",  yi = "yi_s", vi = "vi_s",
       mods = ~ educ_bin + tipo_corte_grupo),
  list(id = "ESPEC_bruto",     desfecho = "Especificidade", yi = "yi_e", vi = "vi_e",
       mods = ~ educ_bin + tipo_corte_grupo)
)

modelos <- list()
for (e in espec) {
  m <- ajustar_mv(d_q1[[e$yi]], d_q1[[e$vi]], e$mods, d_q1)
  if (!is.null(m)) modelos[[e$id]] <- list(fit = m, desfecho = e$desfecho)
}

# Sensibilidade: uma estimativa por estudo x condicao (k = 13).
# Nessa base nao ha nenhum corte fixo <26 (o "principal" de Maduro e o
# ajustado e o de Memoria e o otimo <25), logo o contraste por tipo de corte
# nao e estimavel; o modelo testa apenas escolaridade e condicao.
d_q1_1 <- selecionar_principal(d_q1)
m_s1 <- ajustar_mv(d_q1_1$yi_s, d_q1_1$vi_s, ~ educ_bin + condicao, d_q1_1)
m_s2 <- ajustar_mv(d_q1_1$yi_e, d_q1_1$vi_e, ~ educ_bin + condicao, d_q1_1)
if (!is.null(m_s1)) modelos[["SENS_1porEstudo"]]  <- list(fit = m_s1, desfecho = "Sensibilidade")
if (!is.null(m_s2)) modelos[["ESPEC_1porEstudo"]] <- list(fit = m_s2, desfecho = "Especificidade")

# -----------------------------------------------------------------------------
# 3. Tabela de coeficientes (escala logit + razao de chances)
# -----------------------------------------------------------------------------
extrair_coefs <- function(m, id, desfecho) {
  s <- summary(m)
  tv <- if (!is.null(s$tval)) s$tval else s$zval
  dfv <- if (!is.null(s$ddf)) s$ddf else rep(NA_real_, length(tv))
  tb <- data.frame(
    estimate = as.numeric(m$beta[, 1]),
    se       = as.numeric(s$se),
    tval     = as.numeric(tv),
    df       = as.numeric(dfv),
    pval     = as.numeric(s$pval),
    ci.lb    = as.numeric(s$ci.lb),
    ci.ub    = as.numeric(s$ci.ub),
    row.names = rownames(m$beta),
    stringsAsFactors = FALSE
  )
  tibble::tibble(
    Modelo = id,
    Desfecho = desfecho,
    Termo = rownames(tb),
    Estimativa_logit = tb$estimate,
    EP = tb$se,
    IC95_lo_logit = tb$ci.lb,
    IC95_hi_logit = tb$ci.ub,
    p_valor = tb$pval,
    OR = exp(tb$estimate),
    OR_IC95_lo = exp(tb$ci.lb),
    OR_IC95_hi = exp(tb$ci.ub),
    df = tb$df
  )
}

tab_coefs <- purrr::imap_dfr(modelos, ~ extrair_coefs(.x$fit, .y, .x$desfecho))

# Rotulos mais robustos: usar os nomes reais dos coeficientes
tab_coefs <- tab_coefs %>%
  mutate(Rotulo = case_when(
    Termo == "intrcpt" ~ "Intercepto",
    Termo == "educ_bin" ~ "Incluiu <4 anos / analfabetos (vs. excluiu)",
    str_detect(Termo, "Derivado") ~ "Corte derivado post-hoc (vs. fixo <26)",
    str_detect(Termo, "Estratificado") ~ "Corte estratificado por escolaridade (vs. fixo <26)",
    str_detect(Termo, "condicaoDem") ~ "Condição-alvo: Demência (vs. MCI)",
    TRUE ~ Termo
  ))

salvar_csv(tab_coefs, "02_meta_regressao_coeficientes.csv")

# -----------------------------------------------------------------------------
# 4. Estatisticas globais dos modelos
# -----------------------------------------------------------------------------
tab_modelos <- purrr::imap_dfr(modelos, function(m, id) {
  fit <- m$fit
  tibble::tibble(
    Modelo = id,
    Desfecho = m$desfecho,
    k_estimativas = as.numeric(fit$k)[1],
    k_estudos = dplyr::n_distinct(fit$data$estudo),
    sigma2_estudo = as.numeric(fit$sigma2)[1],
    QE = as.numeric(fit$QE)[1],
    QE_df = as.numeric(fit$QEdf)[1],
    QE_p = as.numeric(fit$QEp)[1],
    QM = as.numeric(fit$QM)[1],
    QM_df = as.numeric(fit$QMdf)[1],
    QM_p = as.numeric(fit$QMp)[1],
    AIC = as.numeric(AIC(fit))[1]
  )
})

salvar_csv(tab_modelos, "02_meta_regressao_modelos.csv")

cat("\n================ ANALISE 2 — META-REGRESSAO ================\n")
print(as.data.frame(tab_modelos), row.names = FALSE, digits = 3)
cat("\n--- Coeficientes (modelo ajustado por condicao) ---\n")
print(as.data.frame(tab_coefs %>%
  filter(Modelo %in% c("SENS_ajustado", "ESPEC_ajustado")) %>%
  select(Modelo, Rotulo, Estimativa_logit, EP, p_valor, OR, OR_IC95_lo, OR_IC95_hi)),
  row.names = FALSE, digits = 3)

# -----------------------------------------------------------------------------
# 5. Predicoes por cenario (usadas na Analise 5)
#    4 cenarios x 2 condicoes-alvo. "Fixo <26" e o nivel de referencia.
# -----------------------------------------------------------------------------
cenarios <- expand.grid(
  educ_bin = c(1, 0),
  tipo_corte_grupo = factor(c("Fixo <26", "Estratificado por escolaridade"),
                            levels = levels(d_q1$tipo_corte_grupo)),
  condicao = factor(c("MCI", "Demência"), levels = levels(d_q1$condicao))
) %>%
  mutate(
    Escolaridade = if_else(educ_bin == 1, "Incluiu <4 anos/analfabetos", "Excluiu <4 anos"),
    .Cenario = paste0(Escolaridade, " + ", tipo_corte_grupo)
  )

X <- model.matrix(~ educ_bin + tipo_corte_grupo + condicao, data = cenarios)[, -1, drop = FALSE]

m_sens  <- modelos[["SENS_ajustado"]]$fit
m_espec <- modelos[["ESPEC_ajustado"]]$fit

pred_s <- predict(m_sens,  newmods = X)
pred_e <- predict(m_espec, newmods = X)

tab_pred <- cenarios %>%
  mutate(
    Sens_pct    = 100 * plogis(pred_s$pred),
    Sens_IC_lo  = 100 * plogis(pred_s$ci.lb),
    Sens_IC_hi  = 100 * plogis(pred_s$ci.ub),
    Espec_pct   = 100 * plogis(pred_e$pred),
    Espec_IC_lo = 100 * plogis(pred_e$ci.lb),
    Espec_IC_hi = 100 * plogis(pred_e$ci.ub)
  ) %>%
  select(Cenario = .Cenario, Escolaridade, tipo_corte_grupo, condicao,
         Sens_pct, Sens_IC_lo, Sens_IC_hi, Espec_pct, Espec_IC_lo, Espec_IC_hi) %>%
  arrange(condicao, desc(Escolaridade), tipo_corte_grupo)

salvar_csv(tab_pred, "02_predicoes_cenarios.csv")

cat("\n--- Predicoes por cenario (projecao model-based) ---\n")
print(as.data.frame(tab_pred), row.names = FALSE, digits = 1)

# -----------------------------------------------------------------------------
# 6. Contrastes INTRAESTUDO (mesma amostra, cortes diferentes)
#    Estes contrastes nao sofrem confundimento entre estudos e sao a evidencia
#    mais direta do "paradoxo educacional".
# -----------------------------------------------------------------------------
extrair_linha <- function(id, rotulo) {
  r <- dados %>% filter(.data$id == !!id)
  if (nrow(r) == 0) return(NULL)
  tibble::tibble(
    Estudo = r$estudo[1], Contraste = rotulo, Estimativa = id,
    Corte = r$corte[1], Sens_pct = 100 * r$sens[1], Espec_pct = 100 * r$spec[1],
    delta_Sens_pp = NA_real_, delta_Espec_pp = NA_real_
  )
}

contrastes <- bind_rows(
  # Maduro 2025: corte fixo <26 vs. corte ajustado por escolaridade
  extrair_linha("Maduro2025_Est43.1", "Fixo <26"),
  extrair_linha("Maduro2025_Est43.2", "Ajustado por escolaridade"),
  # Memoria 2013: mesmo estudo, <26 vs. <25
  extrair_linha("Memoria2013_Est3.1b", "Fixo <26"),
  extrair_linha("Memoria2013_Est3.1a", "Ótimo <25 (Youden)"),
  # Cesar 2019: estratos de escolaridade (cortes derivados por estrato)
  extrair_linha("Cesar2019_Est6.1a", "Estrato 0 anos (corte <8,5)"),
  extrair_linha("Cesar2019_Est6.1b", "Estrato 1–4 anos (corte <15,5)"),
  extrair_linha("Cesar2019_Est6.1c", "Estrato 5–8 anos (corte <16,5)"),
  extrair_linha("Cesar2019_Est6.1d", "Estrato 9–11 anos (corte <19,5)"),
  extrair_linha("Cesar2019_Est6.1e", "Estrato ≥12 anos (corte <21,5)"),
  # Pinto 2019a: MCI em 4–12 vs. >12 anos
  extrair_linha("Pinto2019a_Est7.2", "Estrato 4–12 anos (corte <20)"),
  extrair_linha("Pinto2019a_Est7.5", "Estrato >12 anos (corte <21)")
) %>%
  group_by(Estudo) %>%
  mutate(
    delta_Sens_pp  = Sens_pct  - first(Sens_pct),
    delta_Espec_pp = Espec_pct - first(Espec_pct)
  ) %>%
  ungroup()

salvar_csv(contrastes, "02_contrastes_intraestudo.csv")

cat("\n--- Contrastes intraestudo ---\n")
print(as.data.frame(contrastes %>%
  select(Estudo, Contraste, Corte, Sens_pct, Espec_pct, delta_Sens_pp, delta_Espec_pp)),
  row.names = FALSE, digits = 1)

# -----------------------------------------------------------------------------
# 7. Figura: predicoes por cenario
# -----------------------------------------------------------------------------
longo_pred <- bind_rows(
  tab_pred %>% transmute(Cenario, Escolaridade, tipo_corte_grupo, condicao,
                         metrica = "Sensitivity", est = Sens_pct,
                         lo = Sens_IC_lo, hi = Sens_IC_hi),
  tab_pred %>% transmute(Cenario, Escolaridade, tipo_corte_grupo, condicao,
                         metrica = "Specificity", est = Espec_pct,
                         lo = Espec_IC_lo, hi = Espec_IC_hi)
) %>%
  mutate(
    metrica = factor(metrica, levels = c("Sensitivity", "Specificity")),
    condicao = factor(as.character(condicao),
                      levels = c("MCI", "Demência"),
                      labels = c("MCI", "Dementia")),
    Escolaridade = factor(Escolaridade,
                          levels = c("Incluiu <4 anos/analfabetos", "Excluiu <4 anos"),
                          labels = c("Included\n<4 years", "Excluded\n<4 years"))
  )

p2 <- ggplot(longo_pred, aes(x = Escolaridade, y = est,
                             colour = tipo_corte_grupo, group = tipo_corte_grupo)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.10,
                position = position_dodge(width = 0.35)) +
  geom_point(size = 2.8, position = position_dodge(width = 0.35)) +
  geom_line(position = position_dodge(width = 0.35), linewidth = 0.7, alpha = 0.8) +
  facet_grid(condicao ~ metrica, scales = "free_y") +
  scale_colour_manual(values = c("Fixo <26" = "#C0392B",
                                 "Estratificado por escolaridade" = "#1E8449"),
                      labels = c("Fixo <26" = "Fixed <26",
                                 "Estratificado por escolaridade" = "Education-stratified"),
                      name = "Cutoff type") +
  labs(x = "Education included in the sample",
       y = "Projected summary estimate, % (95% CI)",
       title = "Meta-regression by education and cutoff type",
       subtitle = paste0("Projections from metafor::rma.mv (logit sensitivity and logit specificity), Q1.\n",
                         "Unobserved combinations are extrapolations.")) +
  tema_relatorio()

ggsave("outputs/fig_02_meta_regressao.png", p2, width = 10, height = 7.5, dpi = 300)

cat("\n[OK] Analise 2 concluida.\n")
