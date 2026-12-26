# =============================================================================
# utils.R
# Funcoes auxiliares compartilhadas pelos scripts 01-05.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(readr)
  library(stringr)
})

# -----------------------------------------------------------------------------
# Gravacao padrao de tabelas (UTF-8 com BOM, abre corretamente no Excel BR)
# -----------------------------------------------------------------------------
salvar_csv <- function(df, nome, dir = "outputs") {
  caminho <- file.path(dir, nome)
  readr::write_excel_csv(as.data.frame(df), caminho, na = "")
  invisible(caminho)
}

fmt_pct <- function(x, digits = 1) {
  ifelse(is.na(x), "", formatC(100 * x, format = "f", digits = digits))
}

fmt_ic <- function(lo, hi, digits = 1) {
  ifelse(is.na(lo) | is.na(hi), "",
         paste0(formatC(100 * lo, format = "f", digits = digits), "–",
                formatC(100 * hi, format = "f", digits = digits)))
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

# -----------------------------------------------------------------------------
# Tema grafico comum
# -----------------------------------------------------------------------------
tema_relatorio <- function(base_size = 14) {
  theme_bw(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      strip.background = element_rect(fill = "grey92", colour = NA),
      strip.text = element_text(size = max(12, base_size - 1), face = "bold"),
      axis.text = element_text(size = max(12, base_size - 2)),
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.text = element_text(size = max(12, base_size - 2)),
      legend.title = element_text(size = max(12, base_size - 1)),
      plot.title = element_text(face = "bold", size = base_size + 2,
                                margin = margin(b = 6)),
      plot.subtitle = element_text(size = max(12, base_size - 2), colour = "grey30",
                                   margin = margin(b = 10)),
      # Margem extra a direita evita que subtitulos longos sejam cortados.
      plot.margin = margin(t = 10, r = 20, b = 10, l = 10)
    )
}

# -----------------------------------------------------------------------------
# Extracao padronizada de um objeto mada::reitsma
#   Retorna sens/espec sumarias (com IC 95%), AUC da SROC, tau2 e rho.
#   IMPORTANTE: o mada parametriza o modelo como logit(sens) e logit(FPR);
#   por isso a especificidade = 1 - plogis(mu_fpr), e o IC e invertido.
# -----------------------------------------------------------------------------
extrair_reitsma <- function(fit, modelo, condicao = NA_character_) {
  b  <- fit$coefficients[1, ]
  V  <- fit$vcov
  mu1 <- unname(b[1]); mu2 <- unname(b[2])
  se1 <- sqrt(V[1, 1]); se2 <- sqrt(V[2, 2])
  z   <- qnorm(0.975)

  sens    <- plogis(mu1)
  sens_lo <- plogis(mu1 - z * se1)
  sens_hi <- plogis(mu1 + z * se1)

  fpr <- plogis(mu2)
  spec    <- 1 - fpr
  spec_lo <- 1 - plogis(mu2 + z * se2)
  spec_hi <- 1 - plogis(mu2 - z * se2)

  tau2_s <- fit$Psi[1, 1]
  tau2_e <- fit$Psi[2, 2]
  rho <- if (tau2_s > 0 && tau2_e > 0) fit$Psi[1, 2] / sqrt(tau2_s * tau2_e) else NA_real_

  auc <- tryCatch(as.numeric(mada::AUC(fit)$AUC), error = function(e) NA_real_)

  # I2 de Zhou & Dendukuri reportado pelo summary do mada (pode nao existir)
  txt <- tryCatch(capture.output(summary(fit)), error = function(e) character())
  linha_i2 <- grep("Zhou and Dendukuri", txt, value = TRUE)
  i2 <- suppressWarnings(as.numeric(sub(".*approach:\\s+([0-9.]+).*", "\\1", linha_i2[1])))
  if (length(i2) == 0 || is.na(i2)) i2 <- NA_real_

  tibble::tibble(
    Modelo          = modelo,
    Condicao        = condicao,
    k_estimativas   = nrow(fit$data),
    k_estudos       = dplyr::n_distinct(fit$data$estudo),
    Sens_pct        = 100 * sens,
    Sens_IC_lo      = 100 * sens_lo,
    Sens_IC_hi      = 100 * sens_hi,
    Espec_pct       = 100 * spec,
    Espec_IC_lo     = 100 * spec_lo,
    Espec_IC_hi     = 100 * spec_hi,
    AUC_SROC        = auc,
    tau2_sens       = tau2_s,
    tau2_espec      = tau2_e,
    rho             = rho,
    I2_Zhou_pct     = i2
  )
}

# -----------------------------------------------------------------------------
# Ajuste de Reitsma com captura de falhas (usado em subgrupos pequenos)
# -----------------------------------------------------------------------------
ajustar_reitsma <- function(dados, TP = "tp_c", FP = "fp_c", FN = "fn_c", TN = "tn_c") {
  if (nrow(dados) < 3) return(NULL)
  if (dplyr::n_distinct(dados$estudo) < 3) return(NULL)
  suppressWarnings(tryCatch(
    mada::reitsma(dados, TP = TP, FP = FP, FN = FN, TN = TN, method = "reml"),
    error = function(e) NULL
  ))
}

# -----------------------------------------------------------------------------
# Alternativa univariada (usada quando k e pequeno demais para o modelo
# bivariado, ex.: subgrupo de corte fixo <26 com 3 estimativas).
# Modelo de efeitos aleatorios (REML) para logit(sens) e logit(espec),
# com IC de Knapp-Hartung.
# -----------------------------------------------------------------------------
pool_univariado <- function(dados, modelo) {
  d <- dados %>%
    dplyr::mutate(
      yi_s = log(tp_c / fn_c), vi_s = 1 / tp_c + 1 / fn_c,
      yi_e = log(tn_c / fp_c), vi_e = 1 / tn_c + 1 / fp_c
    )

  ms <- metafor::rma(yi_s, vi_s, data = d, method = "REML", test = "knha")
  me <- metafor::rma(yi_e, vi_e, data = d, method = "REML", test = "knha")

  tibble::tibble(
    Modelo        = modelo,
    k_estimativas = nrow(d),
    k_estudos     = dplyr::n_distinct(d$estudo),
    Sens_pct      = 100 * plogis(coef(ms)[1]),
    Sens_IC_lo    = 100 * plogis(ms$ci.lb),
    Sens_IC_hi    = 100 * plogis(ms$ci.ub),
    Espec_pct     = 100 * plogis(coef(me)[1]),
    Espec_IC_lo   = 100 * plogis(me$ci.lb),
    Espec_IC_hi   = 100 * plogis(me$ci.ub),
    tau2_sens     = ms$tau2,
    tau2_espec    = me$tau2,
    metodo        = "Univariado (REML, Knapp-Hartung)"
  )
}

# -----------------------------------------------------------------------------
# Uma estimativa por estudo x condicao-alvo, priorizando a analise principal
# do artigo original. Serve para checar se os resultados sao sensiveis a
# multiplicidade de estimativas dentro do mesmo estudo.
# -----------------------------------------------------------------------------
selecionar_principal <- function(d) {
  prioridade <- c(
    "Principal"                = 1,
    "Principal (Ajustado)"     = 2,
    "Ótimo (Youden)"           = 3,
    "Secundário"               = 4,
    "Secundário (Pad. Lit.)"   = 4,
    "Estratificado"            = 5
  )
  d %>%
    dplyr::mutate(.prio = dplyr::coalesce(unname(prioridade[tipo_corte_raw]), Inf)) %>%
    dplyr::group_by(estudo, condicao) %>%
    dplyr::slice_min(.prio, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.prio)
}

# -----------------------------------------------------------------------------
# Cenario de GRADE: TP/FN/FP/TN por 1.000 testados
# -----------------------------------------------------------------------------
simular_grade <- function(sens, spec, prevalencia, n = 1000) {
  casos <- n * prevalencia
  nao_casos <- n - casos
  tp <- casos * sens
  fn <- casos - tp
  fp <- nao_casos * (1 - spec)
  tn <- nao_casos - fp
  tibble::tibble(
    n_testados = n,
    Prevalencia_pct = 100 * prevalencia,
    Sens_pct = 100 * sens,
    Espec_pct = 100 * spec,
    TP = round(tp), FN = round(fn), FP = round(fp), TN = round(tn),
    VPP_pct = 100 * tp / (tp + fp),
    VPN_pct = 100 * tn / (tn + fn),
    Acuracia_pct = 100 * (tp + tn) / n
  )
}
