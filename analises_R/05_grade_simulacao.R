# =============================================================================
# 05_grade_simulacao.R
# ANALISE 5 — GRADE-DTA: consequencias absolutas por 1.000 testados
#
# Pergunta de sintese (Q3 do protocolo):
#   "Quantos casos sao perdidos e quantos falsos positivos sao gerados por
#    1.000 idosos testados, conforme a escolaridade incluida na amostra e o
#    tipo de corte adotado?"
#
# Estrategia:
#  * As estimativas de sensibilidade e especificidade vem das PROJECOES da
#    meta-regressao (Analise 2). Isso permite comparar cenarios que quase nao
#    existem na literatura (ex.: baixa escolaridade + corte estratificado).
#  * Prevalencias hipoteticas para ilustracao decision-analitica (a confirmar
#    contra o protocolo PROSPERO CRD420261410498; ver comentario 33 do revisor):
#       MCI = 20% (200 casos / 1.000)  |  Demencia = 10% (100 casos / 1.000)
#    A prevalencia NAO muda a sens/espec; muda apenas VPP/VPN e o numero de
#    falsos positivos. Inclui-se uma analise de sensibilidade as prevalencias
#    (MCI 10-30%; Demencia 5-20%).
#  * As projecoes sao EXTRAPOLACOES do modelo, nao estimativas observadas.
#    Por isso o script tambem monta uma tabela de "ancoras empiricas" com os
#    pools que de fato existem nos dados (Analise 1 + Analise 3).
#  * Nao ha rating GRADE calculado aqui: a coluna `Certeza_GRADE` reproduz a
#    avaliacao qualitativa revisada do manuscrito (LOW / Baixa para MCI e
#    Demencia, conforme comentario 45 de Gisele Sampaio Silva), dada a alta
#    taxa de risco de vies (12/12 publicacoes) e indirecao.
#
# Saidas:
#   outputs/05_grade_cenarios.csv        (SoF model-based, 8 linhas)
#   outputs/05_grade_comparacao.csv      (contrastes absolutos entre cenarios)
#   outputs/05_grade_ancoras.csv         (pools observados, mesma simulacao)
#   outputs/05_sensibilidade_prevalencia.csv (sensibilidade 20%/10%)
#   outputs/fig_05_grade_composicao.png  (TP/FN/FP/TN por 1.000)
#   outputs/fig_05_grade_fp.png          (falsos positivos com IC 95%)
# =============================================================================

source("R/prep_dados.R")
source("R/utils.R")
suppressPackageStartupMessages({library(mada); library(metafor)})

# -----------------------------------------------------------------------------
# 1. Simulacao com IC
#    TP e FP recebem intervalo propagando os IC 95% de sens e espec.
#    (Limites conservadores: o IC de FP e invertido em relacao ao de espec.)
# -----------------------------------------------------------------------------
simular_cenario <- function(sens, spec, prev, n = 1000,
                            sens_lo = NA_real_, sens_hi = NA_real_,
                            spec_lo = NA_real_, spec_hi = NA_real_) {
  casos <- n * prev
  nao_casos <- n - casos

  tp <- casos * sens / 100
  fn <- casos - tp
  fp <- nao_casos * (1 - spec / 100)
  tn <- nao_casos - fp

  tibble::tibble(
    Prevalencia_pct = 100 * prev,
    Sens_pct   = sens,
    Espec_pct  = spec,
    TP = round(tp), FN = round(fn), FP = round(fp), TN = round(tn),
    TP_IC_lo = round(casos * sens_lo / 100),
    TP_IC_hi = round(casos * sens_hi / 100),
    FP_IC_lo = round(nao_casos * (1 - spec_hi / 100)),
    FP_IC_hi = round(nao_casos * (1 - spec_lo / 100)),
    VPP_pct      = 100 * tp / (tp + fp),
    VPN_pct      = 100 * tn / (tn + fn),
    Acuracia_pct = 100 * (tp + tn) / n
  )
}

# Prevalencias hipoteticas de referencia (a verificar no PROSPERO; comentario 33)
prev_por_cond <- c("MCI" = 0.20, "Demência" = 0.10)

# -----------------------------------------------------------------------------
# 2. Cenarios model-based (Analise 2)
# -----------------------------------------------------------------------------
pred <- readr::read_csv("outputs/02_predicoes_cenarios.csv", show_col_types = FALSE) %>%
  mutate(condicao = as.character(condicao))

tab_grade <- purrr::pmap_dfr(
  list(pred$Sens_pct, pred$Espec_pct, prev_por_cond[pred$condicao],
       pred$Sens_IC_lo, pred$Sens_IC_hi, pred$Espec_IC_lo, pred$Espec_IC_hi),
  function(sens, spec, prev, slo, shi, elo, ehi) {
    simular_cenario(sens, spec, prev,
                    sens_lo = slo, sens_hi = shi,
                    spec_lo = elo, spec_hi = ehi)
  }
) %>%
  bind_cols(pred %>% select(Cenario, Escolaridade, tipo_corte_grupo, condicao), .) %>%
  mutate(
    Fonte = "Projecao da meta-regressao (Analise 2)",
    # Reproduz a avaliacao qualitativa do manuscrito; NAO e calculada aqui.
    # LOW uniforme para MCI e Demencia (revisao solicitada por Gisele, comentario 45)
    Certeza_GRADE = "Baixa"
  ) %>%
  group_by(condicao) %>%
  mutate(FP_excedente_vs_melhor = FP - min(FP)) %>%
  ungroup() %>%
  arrange(condicao, desc(Escolaridade), tipo_corte_grupo) %>%
  select(Cenario, Escolaridade, tipo_corte_grupo, condicao, Fonte, Certeza_GRADE,
         Prevalencia_pct, Sens_pct, Espec_pct,
         TP, FN, FP, TN, TP_IC_lo, TP_IC_hi, FP_IC_lo, FP_IC_hi,
         VPP_pct, VPN_pct, Acuracia_pct, FP_excedente_vs_melhor)

salvar_csv(tab_grade, "05_grade_cenarios.csv")

cat("\n================ ANALISE 5 — GRADE-DTA (por 1.000 testados) ================\n")
print(as.data.frame(tab_grade %>%
  select(condicao, Escolaridade, tipo_corte_grupo, TP, FN, FP, TN,
         VPP_pct, VPN_pct, Acuracia_pct)), row.names = FALSE, digits = 1)

# -----------------------------------------------------------------------------
# 3. Contrastes absolutos entre cenarios
#    Cada linha responde diretamente a uma pergunta clinica:
#      - dentro da mesma escolaridade, quanto muda trocar <26 por estratificado?
#      - dentro do mesmo corte, quanto muda incluir ou nao <4 anos?
# -----------------------------------------------------------------------------
pegar <- function(cond, educ, corte) {
  tab_grade %>% filter(condicao == cond, Escolaridade == educ, tipo_corte_grupo == corte)
}

montar_contraste <- function(rotulo, cond, a, b) {
  A <- pegar(cond, a$educ, a$corte)
  B <- pegar(cond, b$educ, b$corte)
  tibble::tibble(
    Condicao = cond,
    Contraste = rotulo,
    Sens_A = A$Sens_pct, Espec_A = A$Espec_pct,
    Sens_B = B$Sens_pct, Espec_B = B$Espec_pct,
    delta_TP = B$TP - A$TP,
    delta_FN = B$FN - A$FN,
    delta_FP = B$FP - A$FP,
    delta_TN = B$TN - A$TN,
    delta_VPP_pp = B$VPP_pct - A$VPP_pct,
    delta_Acuracia_pp = B$Acuracia_pct - A$Acuracia_pct
  )
}

baixa <- "Incluiu <4 anos/analfabetos"
alta  <- "Excluiu <4 anos"
fixo  <- "Fixo <26"
estr  <- "Estratificado por escolaridade"

tab_comp <- bind_rows(
  montar_contraste("Baixa escolaridade: estratificado vs. fixo <26",
                   "MCI", list(educ = baixa, corte = fixo), list(educ = baixa, corte = estr)),
  montar_contraste("Alta escolaridade: estratificado vs. fixo <26",
                   "MCI", list(educ = alta,  corte = fixo), list(educ = alta,  corte = estr)),
  montar_contraste("Corte fixo <26: alta vs. baixa escolaridade",
                   "MCI", list(educ = baixa, corte = fixo), list(educ = alta,  corte = fixo)),
  montar_contraste("Baixa escolaridade: estratificado vs. fixo <26",
                   "Demência", list(educ = baixa, corte = fixo), list(educ = baixa, corte = estr)),
  montar_contraste("Alta escolaridade: estratificado vs. fixo <26",
                   "Demência", list(educ = alta,  corte = fixo), list(educ = alta,  corte = estr)),
  montar_contraste("Corte fixo <26: alta vs. baixa escolaridade",
                   "Demência", list(educ = baixa, corte = fixo), list(educ = alta,  corte = fixo))
) %>%
  mutate(Nota = "delta = cenario B - cenario A (positivo em delta_FP = mais falsos positivos em B)")

salvar_csv(tab_comp, "05_grade_comparacao.csv")

cat("\n--- Contrastes absolutos (B - A) ---\n")
print(as.data.frame(tab_comp %>%
  select(Condicao, Contraste, delta_TP, delta_FP, delta_VPP_pp, delta_Acuracia_pp)),
  row.names = FALSE, digits = 1)

# -----------------------------------------------------------------------------
# 4. Ancoras empiricas
#    Mesma simulacao, mas com estimativas que existem de fato nos dados.
#    Servem para mostrar o quanto as projecoes do modelo se afastam do
#    observado e para nao apresentar extrapolacao como evidencia direta.
# -----------------------------------------------------------------------------
ancoras <- list()

# (a) Q1 MCI e Demencia, todos os cortes (Reitsma — Analise 1)
ancoras[["q1_mci"]] <- readr::read_csv("outputs_mbva/01_bivariado_principal.csv", show_col_types = FALSE) %>%
  filter(Condicao %in% c("MCI", "Demência")) %>%
  transmute(Ancora = paste0("Q1 ", Condicao, " — todos os cortes (Reitsma)"),
            condicao = Condicao, Sens_pct, Espec_pct,
            Sens_IC_lo, Sens_IC_hi, Espec_IC_lo, Espec_IC_hi,
            Metodo = "Reitsma bivariado")

# (b) Corte fixo <26 isolado (pooling univariado — Analise 3)
ancoras[["corte26"]] <- readr::read_csv("outputs_mbva/03_corte26_modelos.csv", show_col_types = FALSE) %>%
  filter(str_detect(Modelo, "univariado")) %>%
  transmute(Ancora = "Corte fixo <26 — alvo misto (univariado)",
            condicao = "MCI",  # prevalencia de rastreio; alvo e misto MCI+Demencia
            Sens_pct, Espec_pct, Sens_IC_lo, Sens_IC_hi, Espec_IC_lo, Espec_IC_hi,
            Metodo = "Univariado (REML, Knapp-Hartung)")

# (c) Estimativas estratificadas por escolaridade, por condicao-alvo
d_est <- q1_amplo %>%
  filter(elegivel_bivariado, tipo_corte_grupo == "Estratificado por escolaridade") %>%
  droplevels()

for (cond in c("MCI", "Demência")) {
  dd <- d_est %>% filter(condicao == cond)
  if (nrow(dd) >= 2) {
    anc <- pool_univariado(dd, paste0("Q1 ", cond, " — estratificado (univariado)"))
    ancoras[[paste0("est_", cond)]] <- tibble::tibble(
      Ancora = paste0("Q1 ", cond, " — estratificado por escolaridade (univariado)"),
      condicao = cond,
      Sens_pct = anc$Sens_pct, Espec_pct = anc$Espec_pct,
      Sens_IC_lo = anc$Sens_IC_lo, Sens_IC_hi = anc$Sens_IC_hi,
      Espec_IC_lo = anc$Espec_IC_lo, Espec_IC_hi = anc$Espec_IC_hi,
      Metodo = "Univariado (REML, Knapp-Hartung)"
    )
  }
}

tab_anc <- purrr::pmap_dfr(
  list(bind_rows(ancoras)$Sens_pct, bind_rows(ancoras)$Espec_pct,
       prev_por_cond[bind_rows(ancoras)$condicao],
       bind_rows(ancoras)$Sens_IC_lo, bind_rows(ancoras)$Sens_IC_hi,
       bind_rows(ancoras)$Espec_IC_lo, bind_rows(ancoras)$Espec_IC_hi),
  function(sens, spec, prev, slo, shi, elo, ehi) {
    simular_cenario(sens, spec, prev, sens_lo = slo, sens_hi = shi,
                    spec_lo = elo, spec_hi = ehi)
  }
) %>%
  bind_cols(bind_rows(ancoras) %>% select(Ancora, condicao, Metodo), .) %>%
  mutate(
    Fonte = "Estimativa observada nos dados",
    Nota = case_when(
      str_detect(Ancora, "alvo misto") ~ "Alvo misto (MCI + Demência) simulado com prevalência de MCI (20%); interpretar como rastreio.",
      str_detect(Ancora, "estratificado") ~ "k pequeno (3–7 estimativas): IC largo, caráter descritivo.",
      TRUE ~ ""
    )
  ) %>%
  select(Ancora, condicao, Metodo, Fonte, Nota, Prevalencia_pct, Sens_pct, Espec_pct,
         TP, FN, FP, TN, TP_IC_lo, TP_IC_hi, FP_IC_lo, FP_IC_hi,
         VPP_pct, VPN_pct, Acuracia_pct)

salvar_csv(tab_anc, "05_grade_ancoras.csv")

cat("\n--- Ancoras empiricas (mesma simulacao) ---\n")
print(as.data.frame(tab_anc %>%
  select(Ancora, TP, FN, FP, TN, VPP_pct, Acuracia_pct)), row.names = FALSE, digits = 1)

# -----------------------------------------------------------------------------
# 5. Figura 1 — composicao do desfecho por 1.000 testados
# -----------------------------------------------------------------------------
longo_comp <- tab_grade %>%
  select(condicao, Escolaridade, tipo_corte_grupo, TP, FN, FP, TN) %>%
  tidyr::pivot_longer(c(TP, FN, FP, TN), names_to = "Desfecho", values_to = "n") %>%
  mutate(
    Desfecho = factor(Desfecho, levels = c("TP", "FN", "FP", "TN"),
                      labels = c("True positive", "False negative",
                                 "False positive", "True negative")),
    condicao = factor(as.character(condicao), levels = c("MCI", "Demência"),
                      labels = c("MCI", "Dementia")),
    tipo_corte_grupo = factor(tipo_corte_grupo,
                              levels = c("Fixo <26", "Estratificado por escolaridade"),
                              labels = c("Fixed <26", "Education-stratified")),
    Escolaridade = factor(Escolaridade,
                          levels = c("Incluiu <4 anos/analfabetos", "Excluiu <4 anos"),
                          labels = c("Included <4 years", "Excluded <4 years"))
  )

cores_desfecho <- c(
  "True positive"  = "#1E8449",
  "False negative" = "#A93226",
  "False positive" = "#E67E22",
  "True negative"  = "#BFC9CA"
)

p5a <- ggplot(longo_comp, aes(x = tipo_corte_grupo, y = n, fill = Desfecho)) +
  geom_col(width = 0.68) +
  facet_grid(condicao ~ Escolaridade) +
  scale_fill_manual(values = cores_desfecho, name = NULL) +
  scale_x_discrete(labels = c("Fixed\n<26", "Education-\nstratified")) +
  labs(x = NULL, y = "People per 1,000 tested",
       title = "Absolute consequences of the cutoff per 1,000 older adults tested",
       subtitle = paste0("Projections from the meta-regression. MCI: 200 cases/1,000; Dementia: 100 cases/1,000.\n",
                         "Warm colours = errors.")) +
  tema_relatorio() +
  theme(legend.position = "right")

ggsave("outputs/fig_05_grade_composicao.png", p5a, width = 10, height = 6.5, dpi = 300)

# -----------------------------------------------------------------------------
# 6. Figura 2 — falsos positivos por 1.000, com IC 95%
# -----------------------------------------------------------------------------
d_fp <- tab_grade %>%
  mutate(
    condicao = factor(as.character(condicao), levels = c("MCI", "Demência"),
                      labels = c("MCI", "Dementia")),
    tipo_corte_grupo = factor(tipo_corte_grupo,
                              levels = c("Fixo <26", "Estratificado por escolaridade"),
                              labels = c("Fixed <26", "Education-stratified")),
    Escolaridade = factor(Escolaridade,
                          levels = c("Incluiu <4 anos/analfabetos", "Excluiu <4 anos"),
                          labels = c("Included <4 years", "Excluded <4 years"))
  )

p5b <- ggplot(d_fp, aes(x = Escolaridade, y = FP, colour = tipo_corte_grupo,
                        group = tipo_corte_grupo)) +
  geom_errorbar(aes(ymin = FP_IC_lo, ymax = FP_IC_hi), width = 0.12,
                position = position_dodge(width = 0.35), na.rm = TRUE) +
  geom_point(size = 3, position = position_dodge(width = 0.35)) +
  geom_line(position = position_dodge(width = 0.35), linewidth = 0.7, alpha = 0.75) +
  facet_wrap(~ condicao) +
  scale_colour_manual(values = c("Fixed <26" = "#C0392B",
                                 "Education-stratified" = "#1E8449"),
                      name = "Cutoff type") +
  labs(x = "Education included in the sample",
       y = "False positives per 1,000 tested (95% CI)",
       title = "False positives generated by the fixed <26 cutoff",
       subtitle = paste0("CI propagated from the 95% CI of model sensitivity and specificity.\n",
                         "Wide bars = imprecise projection.")) +
  tema_relatorio()

ggsave("outputs/fig_05_grade_fp.png", p5b, width = 9, height = 5.2, dpi = 300)

# -----------------------------------------------------------------------------
# 7. Sensibilidade as prevalencias hipoteticas (comentario 33)
# -----------------------------------------------------------------------------
prev_grid <- tibble::tibble(
  condicao = rep(c("MCI", "Demência"), each = 3),
  prev_var = c(0.10, 0.20, 0.30, 0.05, 0.10, 0.20)
)
base_cen <- tab_grade %>%
  filter(Escolaridade == "Incluiu <4 anos/analfabetos",
         tipo_corte_grupo == "Fixo <26") %>%
  select(condicao, Sens_pct, Espec_pct)

tab_prev_sens <- dplyr::left_join(prev_grid, base_cen, by = "condicao") %>%
  purrr::pmap_dfr(function(condicao, prev_var, Sens_pct, Espec_pct) {
    simular_cenario(Sens_pct, Espec_pct, prev_var) %>%
      mutate(condicao = condicao, Cenario_base = "Incluiu <4 anos + Fixo <26")
  }) %>%
  select(condicao, Cenario_base, Prevalencia_pct, Sens_pct, Espec_pct,
         TP, FN, FP, TN, VPP_pct, VPN_pct)
salvar_csv(tab_prev_sens, "05_sensibilidade_prevalencia.csv")
cat("\n--- Sensibilidade a prevalencia ---\n")
print(as.data.frame(tab_prev_sens), row.names = FALSE, digits = 1)

cat("\n[OK] Analise 5 concluida.\n")
