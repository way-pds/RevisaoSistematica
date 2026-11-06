# =============================================================================
# 04_sroc.R
# ANALISE 4 â€” Curvas SROC por condicao-alvo
#
# O que a figura mostra:
#  * Cada ponto e uma estimativa 2x2 (1 - especificidade no eixo x).
#  * A cor indica o TIPO DE CORTE (fixo <26 / derivado post-hoc / estratificado
#    por escolaridade).
#  * O tamanho do ponto e proporcional ao N total da estimativa.
#  * A linha preta e a SROC do modelo bivariado de Reitsma; a elipse preenchida
#    (alpha = 0,2) e a regiao de confianca de 95% do ponto sumario, desenhada
#    por tras dos pontos (mada::ROCellipse).
#
# Decisao de layout: a Figura 4 e um unico grafico com tres paineis â€” (A) MCI,
# (B) Demencia e (C) Combinado (referencia Q1). A Q2 (Parkinson) tem figura
# propria. Os eixos sao TRUNCADOS na regiao de alta acuracia (o plano 0-1
# deixava a nuvem de pontos espremida no canto) e a nota da figura avisa disso.
# Os estudos sao rotulados de forma seletiva: apenas UMA estimativa por estudo
# em cada painel (a de maior N total), porque varios estudos contribuem com
# varios cortes e o rotulo de todas as estimativas gerava setas longas e
# cruzadas. O ponto sumario e identificado pelo losango preto (nao pela legenda).
#
# Nota estatistica: em alguns modelos o rho e estimado no limite (-1 ou +1).
# Isso indica dados insuficientes para estimar a correlacao entre estudos, nao
# uma correlacao negativa/positiva perfeita real. Metodos alternativos de
# variancia (ml, vc, mm) foram testados e nao estabilizam rho; por isso o
# modelo principal permanece REML e a limitacao e documentada no relatorio.
#
# Saidas:
#   outputs/fig_04_sroc_q1.png           (Q1: MCI, Demencia, Combinado)
#   outputs/fig_05_sroc_parkinson.png    (Q2: Parkinson)
#   outputs/04_sroc_curvas.csv
# =============================================================================

source("R/prep_dados.R")
source("R/utils.R")
suppressPackageStartupMessages({
  library(mada)
  library(ggrepel)
})

cores_corte <- c("Fixo <26" = "#C0392B",
                 "Derivado post-hoc" = "#2E86C1",
                 "Estratificado por escolaridade" = "#1E8449")

# -----------------------------------------------------------------------------
# Desloca pontos com coordenadas identicas em um pequeno circulo deterministico.
# Mantem todos os pontos visiveis sem alterar a interpretacao (o deslocamento e
# documentado na legenda das figuras).
# -----------------------------------------------------------------------------
deslocar_coincidentes <- function(x, y, passo = 0.012) {
  chave <- sprintf("%.6f|%.6f", x, y)
  grupos <- split(seq_along(chave), chave)
  dx <- numeric(length(x))
  dy <- numeric(length(y))
  for (idx in grupos) {
    k <- length(idx)
    if (k < 2) next
    ang <- 2 * pi * (seq_len(k) - 1) / k + pi / 2
    dx[idx] <- passo * cos(ang)
    dy[idx] <- passo * sin(ang)
  }
  list(fpr = x + dx, sens = y + dy)
}

# -----------------------------------------------------------------------------
# Monta as camadas graficas de um modelo: curva SROC, elipse de confianca,
# ponto sumario e estimativas individuais.
# -----------------------------------------------------------------------------
dados_sroc <- function(fit, d) {
  sc <- as.data.frame(mada::sroc(fit))
  names(sc) <- c("fpr", "sens")
  curva <- tibble::tibble(fpr = sc$fpr, sens = sc$sens) %>%
    dplyr::filter(fpr >= 0, fpr <= 1, sens >= 0, sens <= 1)

  el <- tryCatch(
    mada:::ROC.ellipse2(fit, conf.level = 0.95, add = FALSE),
    error = function(e) NULL
  )
  if (is.null(el)) {
    elipse  <- tibble::tibble(fpr = numeric(), sens = numeric())
    sumario <- tibble::tibble(fpr = numeric(), sens = numeric())
  } else {
    elipse  <- tibble::tibble(fpr = el$ROCellipse[, 1], sens = el$ROCellipse[, 2])
    sumario <- tibble::tibble(fpr = el$fprsens[1, 1], sens = el$fprsens[1, 2])
  }

  pontos <- tibble::tibble(
    estudo           = as.character(d$estudo),
    condicao         = as.character(d$condicao),
    tipo_corte_grupo = as.character(d$tipo_corte_grupo),
    corte            = as.character(d$corte),
    n_total          = d$n_casos + d$n_controles,
    fpr              = 1 - d$spec,
    sens             = d$sens
  )
  des <- deslocar_coincidentes(pontos$fpr, pontos$sens)
  pontos$fpr  <- des$fpr
  pontos$sens <- des$sens

  list(curva = curva, elipse = elipse, sumario = sumario, pontos = pontos)
}

# -----------------------------------------------------------------------------
# Grafico SROC com um ou mais paineis. Todas as camadas estatisticas vem do
# mada; a composicao grafica e ggplot2 + ggrepel.
# -----------------------------------------------------------------------------
grafico_sroc <- function(blocos, titulo, subtitulo = NULL, caption = NULL,
                         base_size = 12, rotulo_size = 3.1,
                         rotulo_caixa = TRUE, nota_eixos = TRUE) {
  blocos <- lapply(blocos, function(b) {
    if (is.null(b$curva)) b <- c(b, dados_sroc(b$fit, b$d))
    b
  })
  niveis <- vapply(blocos, function(b) b$painel[1], character(1))

  com_painel <- function(df) {
    df$Painel <- factor(df$Painel, levels = niveis)
    df
  }

  curvas  <- com_painel(dplyr::bind_rows(lapply(blocos, function(b)
    b$curva  %>% dplyr::mutate(Painel = b$painel))))
  elipses <- com_painel(dplyr::bind_rows(lapply(blocos, function(b)
    b$elipse %>% dplyr::mutate(Painel = b$painel))))
  sumarios <- com_painel(dplyr::bind_rows(lapply(blocos, function(b)
    b$sumario %>% dplyr::mutate(Painel = b$painel,
                                condicao = "Ponto sumÃ¡rio"))))
  pontos  <- com_painel(dplyr::bind_rows(lapply(blocos, function(b)
    b$pontos  %>% dplyr::mutate(Painel = b$painel))))

  # Rotulagem seletiva: apenas UMA estimativa por estudo em cada painel (a de
  # maior N total). Rotular todas as estimativas gerava setas longas e
  # cruzadas, porque varios estudos contribuem com varios cortes.
  rotulos <- pontos %>%
    dplyr::group_by(Painel, estudo) %>%
    dplyr::slice_max(n_total, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup()

  # Rotulos com caixa branca: sobrevivem a pequenas sobreposicoes e continuam
  # legiveis quando a figura e reduzida para a largura da pagina no .docx.
  camada_rotulos <- if (rotulo_caixa) {
    ggrepel::geom_label_repel(
      data = rotulos, aes(fpr, sens, label = estudo),
      size = rotulo_size, colour = "grey15", fill = "white",
      label.size = 0.12, label.padding = grid::unit(0.10, "lines"),
      alpha = 0.92, max.overlaps = Inf, force = 4, force_pull = 0.7,
      box.padding = 0.45, point.padding = 0.25,
      min.segment.length = 0.25, segment.size = 0.3,
      segment.colour = "grey45", max.iter = 20000, seed = 2026,
      show.legend = FALSE)
  } else {
    ggrepel::geom_text_repel(
      data = rotulos, aes(fpr, sens, label = estudo),
      size = rotulo_size, colour = "grey20", max.overlaps = Inf,
      force = 2, force_pull = 2, box.padding = 0.4,
      point.padding = 0.25, min.segment.length = 0.4,
      segment.size = 0.3, seed = 2026, show.legend = FALSE)
  }

  # Uma figura por painel nao precisa de faixa de faceta: o titulo ja nomeia
  # o painel e a legenda informa o numero de estimativas e estudos.
  camada_painel <- if (length(blocos) > 1)
    facet_wrap(~ Painel, nrow = 1, strip.position = "top") else NULL

  # ---------------------------------------------------------------------------
  # Zoom nos eixos: o plano completo (0-1) deixa a nuvem de pontos espremida no
  # canto superior esquerdo. Os limites sao derivados dos dados de cada figura
  # (nunca cortam ponto nem ponto sumario) e arredondados para multiplos de 0,05.
  # ---------------------------------------------------------------------------
  xy <- dplyr::bind_rows(dplyr::select(pontos, fpr, sens),
                         dplyr::select(sumarios, fpr, sens))
  lim_x <- c(0, min(1, ceiling((max(xy$fpr, na.rm = TRUE) + 0.02) / 0.05) * 0.05))
  # 1,02 no topo: o rotulo do estudo com sensibilidade ~1,0 precisa de folga
  # dentro do painel (sem invadir a faixa do painel).
  lim_y <- c(max(0, floor((min(xy$sens, na.rm = TRUE) - 0.02) / 0.05) * 0.05), 1.05)

  if (isTRUE(nota_eixos)) {
    nota <- sprintf(paste0("Note: axes are truncated to the high-accuracy region ",
                           "(FPR %.2f-%.2f, sensitivity %.2f-%.2f) to improve ",
                           "visualization of the data points; the SROC curve and the ",
                           "95%% ellipse are drawn only within the displayed range."),
                    lim_x[1], lim_x[2], lim_y[1], min(1, lim_y[2]))
    caption <- if (is.null(caption)) nota else paste0(caption, " ", nota)
  }
  if (!is.null(caption)) {
    caption <- stringr::str_wrap(caption,
                                 width = if (length(blocos) == 1) 95 else 150)
  }

  ggplot() +
    # Elipse de confianca por tras de tudo, translucida.
    geom_polygon(data = elipses, aes(fpr, sens, group = Painel),
                 fill = "grey30", colour = "grey35",
                 alpha = 0.2, linewidth = 0.4) +
    geom_path(data = curvas, aes(fpr, sens, group = Painel),
              colour = "grey15", linewidth = 1.1) +
    geom_point(data = pontos,
               aes(fpr, sens, colour = tipo_corte_grupo, size = n_total)) +
    geom_point(data = sumarios, aes(fpr, sens), shape = 23, size = 4.4,
               fill = "grey10", colour = "grey10", stroke = 0.7) +
    camada_rotulos +
    camada_painel +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 4)) +
    scale_y_continuous(breaks = scales::breaks_pretty(n = 4)) +
    scale_colour_manual(values = cores_corte, name = "Cutoff type",
                        labels = c("Fixo <26" = "Fixed <26",
                                   "Derivado post-hoc" = "Post-hoc derived",
                                   "Estratificado por escolaridade" = "Education-stratified"),
                        drop = length(blocos) > 1) +
    # Tamanho proporcional ao N total, sem exagero e sem legenda extra
    # (a escala e descrita na legenda da figura).
    scale_size_area(max_size = 4, guide = "none") +
    labs(x = "1 - Specificity (false positive rate)",
         y = "Sensitivity",
         title = titulo, subtitle = subtitulo, caption = caption) +
    coord_cartesian(xlim = lim_x, ylim = lim_y, expand = FALSE) +
    tema_relatorio(base_size = base_size) +
    guides(colour = guide_legend(order = 1, nrow = 1)) +
    theme(
      aspect.ratio = 1,
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.text = element_text(size = round(base_size * 0.7)),
      legend.title = element_text(size = round(base_size * 0.75)),
      strip.text = element_text(size = round(base_size * 0.72),
                                margin = margin(2, 2, 4, 2)),
      plot.caption = element_text(size = round(base_size * 0.6),
                                  colour = "grey40", hjust = 0)
    )
}

# -----------------------------------------------------------------------------
# 1. Dados e modelos
# -----------------------------------------------------------------------------
d_q1 <- q1_amplo %>% filter(elegivel_bivariado) %>% droplevels()
d_mci <- q1_mci %>% filter(elegivel_bivariado) %>% droplevels()
d_dem <- q1_dem %>% filter(elegivel_bivariado) %>% droplevels()
d_q2  <- q2 %>% filter(elegivel_bivariado) %>% droplevels()

fit_q1  <- ajustar_reitsma(d_q1)
fit_mci <- ajustar_reitsma(d_mci)
fit_dem <- ajustar_reitsma(d_dem)
fit_q2  <- ajustar_reitsma(d_q2)

stopifnot(!is.null(fit_q1), !is.null(fit_mci), !is.null(fit_dem), !is.null(fit_q2))

painel <- function(letra, nome, d) {
  sprintf("%s) %s\n(%d estimates, %d studies)",
          letra, nome, nrow(d), dplyr::n_distinct(d$estudo))
}

# -----------------------------------------------------------------------------
# 2. Figura 4 (A, B, C): Q1 em uma unica imagem, tres paineis lado a lado
#    (15 x 6 in). Eixos truncados na regiao de alta acuracia para nao deixar a
#    nuvem de pontos espremida no canto; rotulos com caixa branca.
# -----------------------------------------------------------------------------
p_q1 <- grafico_sroc(
  blocos = list(
    list(fit = fit_mci, d = d_mci,
         painel = painel("A", "MCI vs. control", d_mci)),
    list(fit = fit_dem, d = d_dem,
         painel = painel("B", "Dementia vs. control", d_dem)),
    list(fit = fit_q1,  d = d_q1,
         painel = painel("C", "Combined (reference)", d_q1))
  ),
  titulo = "SROC of the MoCA-BR for question 1 (general elderly)",
  subtitulo = paste0("Reitsma bivariate model; point size proportional to total N; ",
                     "diamond = summary point."),
  base_size = 15, rotulo_size = 3.6, rotulo_caixa = TRUE
)

ggsave("outputs/fig_04_sroc_q1.png", p_q1, width = 15, height = 6, dpi = 300)

# -----------------------------------------------------------------------------
# 3. Figura 5: Q2 (Parkinson), com ressalva do rho no limite
# -----------------------------------------------------------------------------
p_q2 <- grafico_sroc(
  blocos = list(
    list(fit = fit_q2, d = d_q2, painel = "Parkinson")
  ),
  titulo = "SROC of the MoCA-BR for Q2 (Parkinson's disease)",
  subtitulo = "9 estimates from 4 studies. rho at the boundary (+1): descriptive reading only.",
  base_size = 14, rotulo_size = 4.2, rotulo_caixa = TRUE
)

ggsave("outputs/fig_05_sroc_parkinson.png", p_q2, width = 8, height = 8, dpi = 300)

# -----------------------------------------------------------------------------
# 4. Exporta as curvas SROC para auditoria
# -----------------------------------------------------------------------------
curvas <- purrr::map_dfr(
  list(list(f = fit_q1,  n = "Q1 â€” combinado"),
       list(f = fit_mci, n = "Q1 â€” MCI"),
       list(f = fit_dem, n = "Q1 â€” DemÃªncia"),
       list(f = fit_q2,  n = "Q2 â€” Parkinson")),
  function(par) {
    sc <- mada::sroc(par$f)
    sc <- sc[sc[, 1] >= 0 & sc[, 1] <= 1 & sc[, 2] >= 0 & sc[, 2] <= 1, , drop = FALSE]
    tibble::tibble(Modelo = par$n, fpr = sc[, 1], sens = sc[, 2])
  }
)
salvar_csv(curvas, "04_sroc_curvas.csv")

cat("\n================ ANALISE 4 â€” SROC ================\n")
cat("Figuras salvas: fig_04_sroc_q1.png (Q1: A/B/C) e fig_05_sroc_parkinson.png (Q2)\n")
cat("Curvas exportadas:", nrow(curvas), "pontos em", n_distinct(curvas$Modelo), "modelos.\n")
cat("\n[OK] Analise 4 concluida.\n")

