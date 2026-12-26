# =============================================================================
# 09_prisma.R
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
# Numeros (secao 3.1 do PDF GSS):
#   870 registros identificados -> 229 duplicatas -> 641 triados
#   550 excluidos na triagem -> 91 textos completos -> 81 excluidos
#   + 2 estudos identificados por busca manual das referencias
#   -> 12 relatorios (reports) de 9 coortes unicas (studies)
#      (1.477 participantes recrutados; 31 estimativas 2x2)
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
n_ident  <- 870
n_dup    <- 229
n_triad  <- 641
n_excl   <- 550
n_full   <- 91
n_excl_f <- 81
n_manual <- 2
n_reports <- 12     # publicacoes / reports (PRISMA 2020)
n_studies <- 9      # coortes unicas / studies apos harmonizacao
n_estim   <- 31     # estimativas 2x2 na base analitica
n_part    <- 1477   # participantes recrutados nas 9 coortes

stopifnot(n_ident - n_dup == n_triad,
          n_triad - n_excl == n_full,
          n_full - n_excl_f + n_manual == n_reports,
          n_reports - 3 == n_studies,     # 3 publicacoes redundantes em 2 clusteres
          dplyr::n_distinct(dados$estudo) == n_studies,
          nrow(dados) == n_estim)

fmt <- function(n) formatC(n, big.mark = ",", format = "d")

# -----------------------------------------------------------------------------
# 2. Caixas (x 0-100, y 0-100)
# -----------------------------------------------------------------------------
caixas <- data.frame(
  xmin = c( 9, 60,  9, 60,  9, 60, 14),
  xmax = c(57, 99, 57, 99, 57, 99, 52),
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
            angle = 90, size = 3.8, fontface = "bold", colour = "grey25") +
  # --- titulo -----------------------------------------------------------------
  annotate("text", x = 51, y = 98.2, label = "PRISMA-DTA flow diagram",
           size = 5.0, fontface = "bold") +
  # --- identificacao ----------------------------------------------------------
  annotate("text", x = 33, y = 90.6, size = 3.8,
           label = "Records identified from databases") +
  annotate("text", x = 33, y = 87.4, size = 3.2, colour = "grey30",
           label = "8 international + 3 Brazilian databases, inception to July 2026") +
  annotate("text", x = 33, y = 84.0, size = 4.0, fontface = "bold",
           label = paste0("(n = ", fmt(n_ident), ")")) +
  annotate("text", x = 79.5, y = 89.6, size = 3.8,
           label = "Duplicate records removed") +
  annotate("text", x = 79.5, y = 85.2, size = 4.0, fontface = "bold",
           label = paste0("(n = ", fmt(n_dup), ")")) +
  # --- triagem ----------------------------------------------------------------
  annotate("text", x = 33, y = 71.9, size = 3.8,
           label = "Records screened (title/abstract)") +
  annotate("text", x = 33, y = 67.4, size = 4.0, fontface = "bold",
           label = paste0("(n = ", fmt(n_triad), ")")) +
  annotate("text", x = 79.5, y = 74.7, size = 3.8,
           label = "Records excluded") +
  annotate("text", x = 79.5, y = 70.7, size = 4.0, fontface = "bold",
           label = paste0("(n = ", fmt(n_excl), ")")) +
  annotate("text", x = 79.5, y = 65.2, size = 3.0, colour = "grey30",
           label = "Failed eligibility criteria") +
  # --- elegibilidade ----------------------------------------------------------
  annotate("text", x = 33, y = 51.4, size = 3.8,
           label = "Full-text articles assessed for eligibility") +
  annotate("text", x = 33, y = 45.6, size = 4.0, fontface = "bold",
           label = paste0("(n = ", fmt(n_full), ")")) +
  annotate("text", x = 79.5, y = 55.6, size = 3.8,
           label = "Full-text articles excluded") +
  annotate("text", x = 79.5, y = 51.6, size = 4.0, fontface = "bold",
           label = paste0("(n = ", fmt(n_excl_f), ")")) +
  annotate("text", x = 62.5, y = 47.4, size = 3.0, hjust = 0,
           label = "No independent clinical gold standard") +
  annotate("text", x = 62.5, y = 44.4, size = 3.0, hjust = 0,
           label = "Non-DTA design") +
  annotate("text", x = 62.5, y = 41.4, size = 3.0, hjust = 0,
           label = "No isolated Brazilian participant data") +
  annotate("text", x = 33, y = 39.3, size = 3.1, colour = "grey30",
           label = paste0("+ ", n_manual, " reports identified by manual reference searching")) +
  # --- inclusao ---------------------------------------------------------------
  annotate("text", x = 33, y = 27.3, size = 3.8,
           label = "Reports included in qualitative synthesis") +
  annotate("text", x = 33, y = 23.5, size = 4.2, fontface = "bold",
           label = paste0("(n = ", fmt(n_reports), " reports)")) +
  annotate("text", x = 33, y = 20.2, size = 3.3, colour = "grey30",
           label = paste0(n_studies, " unique studies/cohorts; ",
                          fmt(n_part), " recruited participants; ",
                          n_estim, " accuracy estimates")) +
  coord_cartesian(xlim = c(0, 100), ylim = c(16, 100), expand = FALSE) +
  theme_void() +
  theme(plot.margin = margin(8, 10, 6, 4))

ggsave("outputs/fig_00_prisma.png", p_prisma,
       width = 9, height = 9.6, dpi = 300, bg = "white")

cat("\n[OK] Analise 9 concluida: outputs/fig_00_prisma.png\n")
cat(sprintf("  %d identified -> %d dup -> %d screened -> %d excl -> %d full-text -> %d excl + %d manual -> %d reports / %d cohorts / %d participants / %d estimates\n",
            n_ident, n_dup, n_triad, n_excl, n_full, n_excl_f, n_manual,
            n_reports, n_studies, n_part, n_estim))
