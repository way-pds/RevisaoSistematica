# =============================================================================
# 06_prisma.R
# DIAGRAMA DE FLUXO PRISMA-DTA (Figura 1 do manuscrito)
#
# O que a figura mostra:
#  * O fluxo de selecao dos estudos (identificacao -> triagem -> elegibilidade
#    -> inclusao) com as contagens relatadas na secao 3.1 do manuscrito.
#  * As caixas de exclusao ficam a direita, ligadas por setas horizontais,
#    no padrao PRISMA-DTA 2020.
#
# Decisao de implementacao: o diagrama e desenhado diretamente em ggplot2
# (geometrias rect/segment/text) para nao depender de V8, webshot ou rsvg,
# necessarios para exportar os widgets do DiagrammeR/PRISMAstatement em PNG.
# O resultado e vetorial-equivalente, 300 dpi e 100% reproduzivel no pipeline.
#
# Numeros (secao 3.1):
#   815 registros identificados -> 223 duplicatas -> 592 triados
#   554 excluidos na triagem -> 38 textos completos -> 26 excluidos
#   12 estudos incluidos (16 avaliacoes; N = 2.086)
#
# Saidas:
#   outputs/fig_00_prisma.png
# =============================================================================

source("R/prep_dados.R")
source("R/utils.R")
suppressPackageStartupMessages(library(ggplot2))

# -----------------------------------------------------------------------------
# 1. Contagens (revisadas na secao 3.1 do manuscrito)
# -----------------------------------------------------------------------------
n_ident  <- 815
n_dup    <- 223
n_triad  <- 592
n_excl   <- 554
n_full   <- 38
n_excl_f <- 26
n_inc    <- 12
n_aval   <- 16
n_part   <- 2086

stopifnot(n_ident - n_dup == n_triad,
          n_triad - n_excl == n_full,
          n_full - n_excl_f == n_inc,
          11 + 8 + 4 + 3 == n_excl_f)

fmt <- function(n) formatC(n, big.mark = ",", format = "d")

# -----------------------------------------------------------------------------
# 2. Caixas (x 0-100, y 0-100)
# -----------------------------------------------------------------------------
caixas <- data.frame(
  xmin = c( 9, 60,  9, 60,  9, 60, 16),
  xmax = c(57, 99, 57, 99, 57, 99, 50),
  ymin = c(80.5, 80.5, 63, 61, 41.5, 36, 18.5),
  ymax = c(94, 94, 76.5, 78.5, 55, 58.5, 30)
)

setas <- data.frame(
  x    = c(33, 33, 33, 57, 57, 57),
  y    = c(80.5, 63, 41.5, 87.25, 69.75, 48.25),
  xend = c(33, 33, 33, 60, 60, 60),
  yend = c(76.5, 55, 30, 87.25, 69.75, 48.25)
)

fases <- data.frame(
  x = rep(3.2, 4),
  y = c(85, 69.75, 48.25, 24.25),
  rotulo = c("Identification", "Screening", "Eligibility", "Included")
)

p_prisma <- ggplot() +
  geom_rect(data = caixas,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = "grey97", colour = "grey25", linewidth = 0.45) +
  geom_segment(data = setas,
               aes(x = x, y = y, xend = xend, yend = yend),
               linewidth = 0.5, colour = "grey25",
               arrow = grid::arrow(length = grid::unit(0.075, "in"),
                                   type = "closed")) +
  # --- fase (rotulo vertical) -------------------------------------------------
  geom_text(data = fases, aes(x = x, y = y, label = rotulo),
            angle = 90, size = 3.1, fontface = "bold", colour = "grey25") +
  # --- titulo -----------------------------------------------------------------
  annotate("text", x = 51, y = 98.2, label = "PRISMA-DTA flow diagram",
           size = 4.4, fontface = "bold") +
  # --- identificacao ----------------------------------------------------------
  annotate("text", x = 33, y = 90.6, size = 3.3,
           label = "Records identified from databases") +
  annotate("text", x = 33, y = 87.6, size = 2.8, colour = "grey30",
           label = "Eleven databases, inception to October 2026") +
  annotate("text", x = 33, y = 84.2, size = 3.4, fontface = "bold",
           label = paste0("(n = ", fmt(n_ident), ")")) +
  annotate("text", x = 79.5, y = 89.6, size = 3.3,
           label = "Duplicate records removed") +
  annotate("text", x = 79.5, y = 85.4, size = 3.4, fontface = "bold",
           label = paste0("(n = ", fmt(n_dup), ")")) +
  # --- triagem ----------------------------------------------------------------
  annotate("text", x = 33, y = 71.9, size = 3.3,
           label = "Records screened") +
  annotate("text", x = 33, y = 67.6, size = 3.4, fontface = "bold",
           label = paste0("(n = ", fmt(n_triad), ")")) +
  annotate("text", x = 79.5, y = 74.7, size = 3.3,
           label = "Records excluded") +
  annotate("text", x = 79.5, y = 70.9, size = 3.4, fontface = "bold",
           label = paste0("(n = ", fmt(n_excl), ")")) +
  annotate("text", x = 79.5, y = 65.4, size = 2.7, colour = "grey30",
           label = "Non-Brazilian cohorts, non-MoCA\ninstruments, narrative reviews") +
  # --- elegibilidade ----------------------------------------------------------
  annotate("text", x = 33, y = 51.4, size = 3.3,
           label = "Full-text articles assessed for eligibility") +
  annotate("text", x = 33, y = 45.8, size = 3.4, fontface = "bold",
           label = paste0("(n = ", fmt(n_full), ")")) +
  annotate("text", x = 79.5, y = 55.6, size = 3.3,
           label = "Full-text articles excluded") +
  annotate("text", x = 79.5, y = 51.8, size = 3.4, fontface = "bold",
           label = paste0("(n = ", fmt(n_excl_f), ")")) +
  annotate("text", x = 62.5, y = 47.6, size = 2.7, hjust = 0,
           label = "11  no extractable 2x2 data") +
  annotate("text", x = 62.5, y = 44.6, size = 2.7, hjust = 0,
           label = "8    not MCI/dementia accuracy") +
  annotate("text", x = 62.5, y = 41.6, size = 2.7, hjust = 0,
           label = "4    overlapping samples") +
  annotate("text", x = 62.5, y = 38.6, size = 2.7, hjust = 0,
           label = "3    non-standard Portuguese adaptation") +
  # --- inclusao ---------------------------------------------------------------
  annotate("text", x = 33, y = 27.1, size = 3.3,
           label = "Studies included in the review") +
  annotate("text", x = 33, y = 23.5, size = 3.6, fontface = "bold",
           label = paste0("(n = ", fmt(n_inc), ")")) +
  annotate("text", x = 33, y = 20.3, size = 2.8, colour = "grey30",
           label = paste0(n_aval, " evaluations; N = ", fmt(n_part), " participants")) +
  coord_cartesian(xlim = c(0, 100), ylim = c(16, 100), expand = FALSE) +
  theme_void() +
  theme(plot.margin = margin(8, 10, 6, 4))

ggsave("outputs/fig_00_prisma.png", p_prisma,
       width = 8, height = 8.6, dpi = 300, bg = "white")

cat("\n[OK] Analise 6 concluida: outputs/fig_00_prisma.png\n")
