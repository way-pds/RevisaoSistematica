# =============================================================================
# 01_bivariado.R
# ANALISE 1 — Modelos bivariados (Reitsma) por condicao-alvo
# =============================================================================

source("R/prep_dados.R")
source("R/utils.R")
dir.create("outputs_mbva", showWarnings = FALSE, recursive = TRUE)
suppressPackageStartupMessages(library(mada))

# Rotulo da condicao de demencia extraido dos dados (evita problemas de encoding)
dem_label <- unique(as.character(q1_amplo$condicao[grepl("^Dem", as.character(q1_amplo$condicao))]))[1]
if (is.na(dem_label) || length(dem_label) == 0) dem_label <- "Demencia"

cores_corte <- c("Fixo <26" = "#C0392B",
                 "Derivado post-hoc" = "#2E86C1",
                 "Estratificado por escolaridade" = "#1E8449")

# -----------------------------------------------------------------------------
# 1. Modelos primarios
# -----------------------------------------------------------------------------
especificacoes <- list(
  list(rotulo = "Q1_MCI",  nome = "Q1 - MCI vs. control",        cond = "MCI",       dados = q1_mci),
  list(rotulo = "Q1_DEM",  nome = "Q1 - Dementia vs. control",    cond = dem_label,   dados = q1_dem),
  list(rotulo = "Q2_DP",   nome = "Q2 - Parkinson (any estimate)", cond = "Parkinson", dados = q2),
  list(rotulo = "Q1_AMPLO", nome = "Q1 - Reference (MCI + Dementia)", cond = "Combinado", dados = q1_amplo)
)

resultados <- list()
ajustes    <- list()

for (e in especificacoes) {
  fit <- ajustar_reitsma(e$dados)
  if (is.null(fit)) {
    cat("Modelo", e$rotulo, "nao convergiu (k =", nrow(e$dados), ")\n")
    next
  }
  ajustes[[e$rotulo]] <- fit
  resultados[[e$rotulo]] <- extrair_reitsma(fit, e$nome, e$cond)
}

tab_principal <- dplyr::bind_rows(resultados) %>%
  dplyr::mutate(Condicao = dplyr::case_when(
    Condicao == "MCI" ~ "MCI",
    Condicao == dem_label ~ "Demencia",
    Condicao == "Parkinson" ~ "Parkinson",
    Condicao == "Combinado" ~ "Combinado (MCI+Demencia)",
    TRUE ~ Condicao
  ))

salvar_csv(tab_principal, "01_bivariado_principal.csv", dir = "outputs_mbva")
cat("\nTabela principal:\n"); print(tab_principal[, c("Modelo", "Condicao", "k_estimativas", "Sens_pct", "Espec_pct", "AUC_SROC")])

# -----------------------------------------------------------------------------
# 2. Analise de sensibilidade 1: apenas estimativas principais
# -----------------------------------------------------------------------------
selecionar_principal_local <- function(d) {
  prioridade <- c("Principal" = 1, "Principal (Ajustado)" = 2,
                  "Otimo (Youden)" = 3, "Secundario" = 4,
                  "Secundario (Pad. Lit.)" = 4, "Estratificado" = 5)
  d %>%
    dplyr::mutate(.prio = dplyr::coalesce(unname(prioridade[tipo_corte_raw]), Inf)) %>%
    dplyr::group_by(estudo, condicao) %>%
    dplyr::slice_min(.prio, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.prio)
}

sens_list <- list()

for (par in list(
  list(d = selecionar_principal_local(q1_mci), cond = "MCI", rot = "Q1 - MCI (1 estudo/estimativa)"),
  list(d = selecionar_principal_local(q1_dem), cond = dem_label, rot = "Q1 - Dementia (1 estudo/estimativa)"),
  list(d = selecionar_principal_local(q2), cond = "Parkinson", rot = "Q2 - Parkinson (1 estudo/estimativa)")
)) {
  fit <- ajustar_reitsma(par$d)
  if (!is.null(fit)) {
    sens_list[[paste0(par$cond, "_1porEstudo")]] <- extrair_reitsma(fit, par$rot, par$cond)
  }
}

# Sensibilidade: exclusao de comparador TCL (apenas Demencia)
d_dem_sem_tcl <- q1_dem %>% dplyr::filter(elegivel_bivariado, !comparador_tcl)
f_dem_sem_tcl <- ajustar_reitsma(d_dem_sem_tcl)
if (!is.null(f_dem_sem_tcl)) {
  sens_list[["DEM_sem_TCL"]] <- extrair_reitsma(
    f_dem_sem_tcl, "Q1 - Dementia vs. control (exclui comparador TCL)", dem_label)
}

# Sensibilidade: exclusao de AVD (Q2)
d_pd_sem_avd <- q2 %>% dplyr::filter(elegivel_bivariado, condicao == "Parkinson", comparador_tcl == FALSE)
f_pd_sem_avd <- ajustar_reitsma(d_pd_sem_avd)
if (!is.null(f_pd_sem_avd)) {
  sens_list[["Q2_sem_AVD"]] <- extrair_reitsma(f_pd_sem_avd, "Q2 - Parkinson (exclui AVD)", "Parkinson")
}

tab_sens <- dplyr::bind_rows(sens_list) %>%
  dplyr::mutate(Condicao = dplyr::case_when(
    Condicao == "MCI" ~ "MCI",
    Condicao == dem_label ~ "Demencia",
    Condicao == "Parkinson" ~ "Parkinson",
    TRUE ~ Condicao
  ))
salvar_csv(tab_sens, "01_bivariado_sensibilidade.csv", dir = "outputs_mbva")

# -----------------------------------------------------------------------------
# 3. Leave-one-study-out (Q1 MCI e Q1 Demencia)
# -----------------------------------------------------------------------------
loo <- function(dados, rotulo) {
  estudos <- unique(dados$estudo)
  purrr::map_dfr(estudos, function(s) {
    d_sub <- dados %>% dplyr::filter(estudo != s)
    fit <- ajustar_reitsma(d_sub)
    if (is.null(fit)) return(NULL)
    extrair_reitsma(fit, paste0(rotulo, " (omit ", s, ")"), unique(dados$condicao)) %>%
      dplyr::mutate(Estudo_omitido = s)
  })
}

tab_loo <- dplyr::bind_rows(
  loo(q1_mci, "Q1 - MCI vs. control"),
  loo(q1_dem, "Q1 - Dementia vs. control")
) %>%
  dplyr::mutate(Condicao = dplyr::case_when(
    Condicao == "MCI" ~ "MCI",
    Condicao == dem_label ~ "Demencia",
    TRUE ~ Condicao
  ))
salvar_csv(tab_loo, "01_leave_one_study_out.csv", dir = "outputs_mbva")

# -----------------------------------------------------------------------------
# 4. Estimativas incluidas (auditoria)
# -----------------------------------------------------------------------------
tab_incluidas <- q1_amplo %>%
  dplyr::filter(elegivel_bivariado) %>%
  dplyr::transmute(
    Questao = questao,
    Condicao = dplyr::case_when(
      condicao == "MCI" ~ "MCI",
      condicao == dem_label ~ "Demencia",
      TRUE ~ as.character(condicao)
    ),
    Estudo = estudo,
    Corte = corte,
    Tipo_corte = tipo_corte_grupo,
    Tipo_dado = tipo_dado,
    TP = tp, FP = fp, FN = fn, TN = tn,
    Sens = round(100 * sens, 1),
    Spec = round(100 * spec, 1)
  )
salvar_csv(tab_incluidas, "01_estimativas_incluidas.csv", dir = "outputs_mbva")

# -----------------------------------------------------------------------------
# 5. Forest plot descritivo (Q1: MCI e Demencia)
# -----------------------------------------------------------------------------
wilson <- function(x, n, conf = 0.95) {
  p <- x / n
  z <- qnorm(1 - (1 - conf) / 2)
  den <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / den
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(max(0, centro - half), min(1, centro + half))
}

d_forest <- q1_amplo %>%
  dplyr::filter(elegivel_bivariado, condicao %in% c("MCI", dem_label)) %>%
  dplyr::rowwise() %>%
  dplyr::mutate(
    s_lo = 100 * wilson(tp, n_casos)[1], s_hi = 100 * wilson(tp, n_casos)[2],
    e_lo = 100 * wilson(tn, n_controles)[1], e_hi = 100 * wilson(tn, n_controles)[2]
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(rotulo = paste0(estudo, " (", corte, ")")) %>%
  dplyr::group_by(condicao, rotulo) %>%
  dplyr::mutate(rotulo = if (dplyr::n() > 1) {
    paste0(rotulo, " [", stringr::str_remove(id, "^.*_Est"), "]")
  } else {
    rotulo
  }) %>%
  dplyr::ungroup()

longo <- dplyr::bind_rows(
  d_forest %>% dplyr::transmute(rotulo, condicao, tipo_corte_grupo, metrica = "Sensitivity",
                          est = 100 * sens, lo = s_lo, hi = s_hi, n = n_casos),
  d_forest %>% dplyr::transmute(rotulo, condicao, tipo_corte_grupo, metrica = "Specificity",
                          est = 100 * spec, lo = e_lo, hi = e_hi, n = n_controles)
) %>%
  dplyr::mutate(metrica = factor(metrica, levels = c("Sensitivity", "Specificity")))

pool_long <- dplyr::bind_rows(
  tab_principal %>% dplyr::filter(Condicao == "MCI") %>%
    dplyr::transmute(condicao = factor("MCI", levels = c("MCI", dem_label)),
              metrica = "Sensitivity", valor = Sens_pct),
  tab_principal %>% dplyr::filter(Condicao == "MCI") %>%
    dplyr::transmute(condicao = factor("MCI", levels = c("MCI", dem_label)),
              metrica = "Specificity", valor = Espec_pct),
  tab_principal %>% dplyr::filter(Condicao == "Demencia") %>%
    dplyr::transmute(condicao = factor(dem_label, levels = c("MCI", dem_label)),
              metrica = "Sensitivity", valor = Sens_pct),
  tab_principal %>% dplyr::filter(Condicao == "Demencia") %>%
    dplyr::transmute(condicao = factor(dem_label, levels = c("MCI", dem_label)),
              metrica = "Specificity", valor = Espec_pct)
) %>%
  dplyr::mutate(metrica = factor(metrica, levels = levels(longo$metrica)))

cores_corte <- c("Fixo <26" = "#C0392B",
                 "Derivado post-hoc" = "#2E86C1",
                 "Estratificado por escolaridade" = "#1E8449")

p_forest <- ggplot(longo, aes(x = est, y = reorder(rotulo, est))) +
  geom_vline(data = pool_long, aes(xintercept = valor), linetype = "dashed",
             colour = "grey35") +
  geom_errorbar(aes(xmin = lo, xmax = hi, colour = tipo_corte_grupo),
                orientation = "y", width = 0.15, linewidth = 0.5) +
  geom_point(aes(colour = tipo_corte_grupo, size = n), shape = 18) +
  facet_grid(condicao ~ metrica, scales = "free_y",
             labeller = labeller(condicao = function(x) ifelse(x == "MCI", "MCI", "Dementia"))) +
  scale_colour_manual(values = cores_corte, name = "Cutoff type") +
  scale_size_continuous(range = c(1.5, 4), name = "Total N") +
  scale_y_discrete(labels = function(x) stringr::str_wrap(x, width = 30)) +
  labs(x = "Point estimate and 95% CI (Wilson), %", y = NULL,
       title = "Individual MoCA-BR estimates in Q1",
       subtitle = paste0("Dashed lines: summary sensitivity and specificity (Reitsma).\n",
                         "Estimates from the same study are not independent.")) +
  tema_relatorio() +
  guides(size = guide_legend(order = 2),
         colour = guide_legend(order = 1)) +
  theme(
    legend.box = "horizontal",
    axis.text.y = element_text(size = 7, lineheight = 0.9)
  )

ggsave("outputs_mbva/fig_01_forest_q1.png", p_forest, width = 10.5, height = 12, dpi = 300)

cat("\n[OK] Analise 1 concluida.\n")
