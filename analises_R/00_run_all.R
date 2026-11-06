# =============================================================================
# 00_run_all.R
# Script mestre: executa toda a pipeline das cinco analises e renderiza o
# relatorio final.
#
# Uso (a partir da pasta analises_R/):
#   Rscript 00_run_all.R
#
# Requisitos:
#   * R >= 4.2 com mada, metafor, readxl, dplyr, tidyr, ggplot2, readr,
#     stringr, purrr, tibble, knitr, rmarkdown.
#   * Pandoc (o rmarkdown procura em RSTUDIO_PANDOC; o script tenta o caminho
#     padrao do winget em %LOCALAPPDATA%\Pandoc).
#   * Tabela_2x2_Meta_Analise_MoCA_BR.xlsx na pasta pai.
#
# Ordem: 01 -> 02 -> 03 -> 04 -> 05 -> 06 -> render do Rmd.
# Cada script carrega R/prep_dados.R e R/utils.R por conta propria, de modo
# que tambem pode ser executado isoladamente para depuracao.
# =============================================================================

t0 <- Sys.time()

cat("=====================================================================\n")
cat(" PIPELINE MoCA-BR ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â meta-analise de acuracia diagnostica\n")
cat(" Inicio:", format(t0, "%Y-%m-%d %H:%M:%S"), "\n")
cat(" R:", R.version.string, "\n")
cat(" Diretorio:", normalizePath(getwd()), "\n")
cat("=====================================================================\n")

# --- Pacotes ---------------------------------------------------------------
pacotes <- c("mada", "metafor", "readxl", "dplyr", "tidyr", "purrr",
             "stringr", "ggplot2", "readr", "tibble", "knitr", "rmarkdown",
             "ggrepel")
faltando <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltando) > 0) {
  stop("Pacotes ausentes: ", paste(faltando, collapse = ", "),
       "\nInstale com install.packages(c(",
       paste0('"', faltando, '"', collapse = ", "), "))")
}

# --- Pandoc (rmarkdown) ----------------------------------------------------
if (!rmarkdown::pandoc_available()) {
  candidatos <- c(
    file.path(Sys.getenv("LOCALAPPDATA"), "Pandoc"),
    "C:/Program Files/Pandoc",
    file.path(Sys.getenv("PROGRAMFILES"), "Pandoc")
  )
  for (p in candidatos) {
    if (file.exists(file.path(p, "pandoc.exe"))) {
      Sys.setenv(RSTUDIO_PANDOC = p)
      break
    }
  }
}
if (!rmarkdown::pandoc_available()) {
  warning("Pandoc nao encontrado: o HTML final nao sera renderizado. ",
          "As analises 01-05 continuarao sendo executadas.")
}

# --- Analises --------------------------------------------------------------
scripts <- c(
  "01_bivariado.R",
  "02_meta_regressao.R",
  "03_corte_26.R",
  "04_sroc.R",
  "05_grade_simulacao.R",
  "06_multiplos_limiares.R",
  "07_modelo_bayesiano.R",
  "08_comparacao_modelos.R",
  "09_prisma.R"
)

tempos <- data.frame(Script = character(), Segundos = numeric())

for (s in scripts) {
  cat("\n\n>>> Executando", s, "...\n")
  ti <- Sys.time()
  source(s, echo = FALSE, encoding = "UTF-8", local = new.env(parent = globalenv()))
  dt <- as.numeric(difftime(Sys.time(), ti, units = "secs"))
  tempos <- rbind(tempos, data.frame(Script = s, Segundos = round(dt, 1)))
  cat("<<< OK:", s, sprintf("(%.1f s)", dt), "\n")
}

# --- Render do relatorio ---------------------------------------------------
if (rmarkdown::pandoc_available()) {
  cat("\n\n>>> Renderizando relatorio_meta_analise.Rmd ...\n")
  rmarkdown::render(
    input       = "relatorio_meta_analise.Rmd",
    output_file = "relatorio_meta_analise.html",
    encoding    = "UTF-8",
    quiet       = FALSE,
    envir       = new.env(parent = globalenv())
  )
  cat("<<< OK: relatorio_meta_analise.html\n")
}

# --- Session info ----------------------------------------------------------
writeLines(capture.output(sessionInfo()),
           con = file.path("outputs", "sessionInfo.txt"), useBytes = TRUE)

cat("\n\n=====================================================================\n")
cat(" PIPELINE CONCLUIDA em",
    sprintf("%.1f s", as.numeric(difftime(Sys.time(), t0, units = "secs"))), "\n")
print(tempos, row.names = FALSE)
cat(" Saidas em:", normalizePath("outputs"), "\n")
cat("=====================================================================\n")
