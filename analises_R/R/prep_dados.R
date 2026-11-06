# =============================================================================
# prep_dados.R
# Leitura, limpeza e classificacao das estimativas 2x2 do MoCA-BR.
#
# Este script e a UNICA porta de entrada dos dados. Todos os scripts 01-05
# carregam este arquivo, garantindo que as decisoes de elegibilidade e de
# classificacao (Q1/Q2, condicao-alvo, escolaridade, tipo de corte) sejam
# identicas em todas as analises e possam ser auditadas em um so lugar.
#
# Decisoes analiticas documentadas:
#  * Excluem-se estimativas sem matriz 2x2 (Curva ROC / "Indisponivel"),
#    pois o modelo bivariado de Reitsma exige contagens.
#  * Exclui-se a estimativa com zero controles (Breder 2017, <26: FP=0, TN=0),
#    que nao informa especificidade. Ela e mantida no banco com
#    `elegivel_bivariado = FALSE` para transparencia.
#  * Correcao de continuidade 0,5 e aplicada SOMENTE quando ha celula zero,
#    e apenas para o ajuste dos modelos (as contagens brutas sao preservadas).
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(readr)
  library(tibble)
})

# -----------------------------------------------------------------------------
# Caminhos: os scripts rodam a partir de analises_R/ (ver 00_run_all.R).
# Se o Rmd for renderizado a partir da raiz do projeto, o fallback ".." cobre.
# -----------------------------------------------------------------------------
if (file.exists("Tabela_2x2_Meta_Analise_MoCA_BR.xlsx")) {
  raiz_projeto <- "."
} else if (file.exists(file.path("..", "Tabela_2x2_Meta_Analise_MoCA_BR.xlsx"))) {
  raiz_projeto <- ".."
} else {
  stop("Nao encontrei Tabela_2x2_Meta_Analise_MoCA_BR.xlsx. Rode a partir de analises_R/.")
}

dir_outputs <- "outputs"
dir.create(dir_outputs, showWarnings = FALSE, recursive = TRUE)

planilha <- file.path(raiz_projeto, "Tabela_2x2_Meta_Analise_MoCA_BR.xlsx")
aba      <- "Matriz 2x2 & Metricas MoCA"

# -----------------------------------------------------------------------------
# 1. Leitura bruta
#    O cabecalho esta na linha 4 (linhas 1-2 sao titulo/fonte); dados em 5-42.
#    Tudo e lido como texto para evitar que o Excel converta "%", "-" ou
#    numeros em tipos inesperados; a conversao e feita explicitamente abaixo.
# -----------------------------------------------------------------------------
bruto <- read_excel(
  planilha,
  sheet     = aba,
  skip      = 3,
  col_types = "text",
  .name_repair = "minimal"
)

stopifnot(ncol(bruto) >= 22)
bruto <- bruto[, 1:22]

names(bruto) <- c(
  "id", "autor", "populacao", "corte", "tipo_corte_raw", "tipo_dado",
  "idade", "escolaridade", "genero",
  "tp", "fp", "fn", "tn", "n_total",
  "sens_obs", "espec_obs", "auc", "vpp", "vpn", "acuracia", "kappa", "notas"
)

# -----------------------------------------------------------------------------
# 2. Conversao numerica e filtro de elegibilidade
# -----------------------------------------------------------------------------
dados <- bruto %>%
  mutate(
    across(c(tp, fp, fn, tn, n_total), ~ suppressWarnings(as.numeric(.x))),
    across(c(sens_obs, espec_obs, acuracia, kappa), ~ suppressWarnings(as.numeric(.x)))
  ) %>%
  # Remove linhas de notas/rodape (sem contagens) e estimativas de curva ROC.
  filter(!is.na(tp), !is.na(fp), !is.na(fn), !is.na(tn)) %>%
  filter(!str_detect(coalesce(tipo_dado, ""), regex("Indispon", ignore_case = TRUE))) %>%
  filter(!str_detect(coalesce(tipo_corte_raw, ""), regex("Curva ROC", ignore_case = TRUE)))

# -----------------------------------------------------------------------------
# 3. Variaveis derivadas
# -----------------------------------------------------------------------------
dados <- dados %>%
  mutate(
    id        = str_trim(id),
    estudo    = str_remove(id, "_Est.*$"),          # agrupa estimativas do mesmo artigo
    n_casos     = tp + fn,
    n_controles = fp + tn,
    sens = tp / n_casos,
    spec = tn / n_controles,

    # --- Questao de sintese ---------------------------------------------------
    # Q2 = coortes de doenca de Parkinson (Almeida, Breder, Brandao, Sobreira).
    # Todo o restante e Q1 (populacoes geriatricas / community-dwelling).
    questao = if_else(
      estudo %in% c("Almeida2019", "Breder2017", "Brandao2023", "Sobreira2015"),
      "Q2 (Parkinson)", "Q1 (Idosos gerais)"
    ),

    # --- Condicao-alvo (apenas Q1) -------------------------------------------
    # "Demência vs. TCL" = discriminacao de gravidade (casos = demencia,
    # nao-casos = TCL), nao rastreio contra controles saudaveis. Mantida no
    # grupo Demencia, mas sinalizada em `comparador_tcl` para analise de
    # sensibilidade.
    comparador_tcl = str_detect(populacao, regex("vs\\. TCL|vs\\. DA Leve", ignore_case = TRUE)),
    condicao = case_when(
      questao == "Q2 (Parkinson)" ~ "Parkinson",
      str_detect(populacao, regex("Impaired \\(MCI \\+ (mild )?AD\\)|MCI\\+AD", ignore_case = TRUE)) ~ "Misto (MCI + DA)",
      str_detect(populacao, regex("Ajustado por Escolaridade", ignore_case = TRUE)) ~ "MCI",
      comparador_tcl ~ "Demência",
      str_detect(populacao, regex("TCL|CIND|MCI|Comprometimento", ignore_case = TRUE)) ~ "MCI",
      str_detect(populacao, regex("Demência|DA Leve|Mild AD", ignore_case = TRUE)) ~ "Demência",
      TRUE ~ "Outro"
    ),

    # --- Escolaridade da amostra ---------------------------------------------
    # (a) incluiu analfabetos/<4 anos; (b) excluiu <4 anos; (c) nao reportado.
    # A classificacao segue o texto da coluna "Escolaridade"; quando o texto e
    # internamente contraditorio (Breder: "1-5 ... (todas >=4)"), marca-se
    # como ambiguo em vez de forcar uma categoria.
    educ_cat = case_when(
      str_detect(coalesce(escolaridade, ""), regex("todas\\s*≥\\s*4", ignore_case = TRUE)) ~ "Nao reportado/ambiguo",
      str_detect(coalesce(escolaridade, ""), regex("inclu|analfabet|0 a|0 anos|1\\s*[-–]\\s*4 anos|Heterog", ignore_case = TRUE)) ~ "Incluiu <4 anos/analfabetos",
      str_detect(coalesce(escolaridade, ""), regex("≥\\s*4|>\\s*4|4\\s*[-–]\\s*12|4\\s*[-–]\\s*10|Universit|>\\s*12|9\\s*[-–]\\s*11|5\\s*[-–]\\s*8|≥\\s*12", ignore_case = TRUE)) ~ "Excluiu <4 anos",
      TRUE ~ "Nao reportado/ambiguo"
    ),
    # Versao binaria para a meta-regressao (NA = ambiguo/nao reportado).
    educ_bin = case_when(
      educ_cat == "Incluiu <4 anos/analfabetos" ~ 1,
      educ_cat == "Excluiu <4 anos"             ~ 0,
      TRUE ~ NA_real_
    ),

    # --- Tipo de corte --------------------------------------------------------
    # (a) fixo <26 (padrao internacional); (b) derivado post-hoc (Youden /
    # corte otimo do estudo); (c) estratificado por escolaridade.
    tipo_corte_grupo = case_when(
      str_detect(coalesce(tipo_corte_raw, ""), regex("Estratificado|Ajustado", ignore_case = TRUE)) ~ "Estratificado por escolaridade",
      str_detect(coalesce(corte, ""), regex("<\\s*26|≤\\s*26|<=\\s*26")) ~ "Fixo <26",
      TRUE ~ "Derivado post-hoc"
    ),

    # --- Indicadores auxiliares ----------------------------------------------
    # Elegivel para o modelo bivariado: precisa de casos E controles.
    elegivel_bivariado = n_casos > 0 & n_controles > 0,
    # Correcao de continuidade 0,5 apenas se houver celula zero.
    correcao_0.5 = if_any(c(tp, fp, fn, tn), ~ .x == 0),
    # Numero de estimativas que o mesmo estudo contribui (multiplicidade).
    n_estim_estudo = ave(id, estudo, FUN = length)
  )

# Contagens para modelagem (com correcao 0,5 quando necessario)
dados <- dados %>%
  mutate(
    tp_c = if_else(correcao_0.5, tp + 0.5, tp),
    fp_c = if_else(correcao_0.5, fp + 0.5, fp),
    fn_c = if_else(correcao_0.5, fn + 0.5, fn),
    tn_c = if_else(correcao_0.5, tn + 0.5, tn)
  )

# -----------------------------------------------------------------------------
# 4. Fatores com niveis fixos (evita que um subgrupo perca niveis e quebre
#    a meta-regressao quando filtramos)
# -----------------------------------------------------------------------------
dados <- dados %>%
  mutate(
    questao          = factor(questao, levels = c("Q1 (Idosos gerais)", "Q2 (Parkinson)")),
    condicao         = factor(condicao, levels = c("MCI", "Demência", "Misto (MCI + DA)", "Parkinson", "Outro")),
    educ_cat         = factor(educ_cat, levels = c("Incluiu <4 anos/analfabetos", "Excluiu <4 anos", "Nao reportado/ambiguo")),
    tipo_corte_grupo = factor(tipo_corte_grupo, levels = c("Fixo <26", "Derivado post-hoc", "Estratificado por escolaridade")),
    estudo           = factor(estudo)
  )

# -----------------------------------------------------------------------------
# 5. Subconjuntos analiticos reutilizados
# -----------------------------------------------------------------------------
q1         <- dados %>% filter(questao == "Q1 (Idosos gerais)")
q1_mci     <- q1 %>% filter(condicao == "MCI")
q1_dem     <- q1 %>% filter(condicao == "Demência")
q1_amplo   <- q1 %>% filter(condicao %in% c("MCI", "Demência"))
q2         <- dados %>% filter(questao == "Q2 (Parkinson)")
corte_26   <- dados %>% filter(tipo_corte_grupo == "Fixo <26")

# Banco limpo para auditoria (inclui nao elegiveis, marcados)
write_excel_csv(dados, file.path(dir_outputs, "00_base_dados_classificada.csv"))

# Resumo de conferencia (impresso no console e salvo)
resumo_base <- dados %>%
  count(questao, condicao, educ_cat, tipo_corte_grupo, elegivel_bivariado, name = "n_estimativas") %>%
  arrange(questao, condicao, tipo_corte_grupo)

write_excel_csv(resumo_base, file.path(dir_outputs, "00_resumo_base.csv"))

if (interactive()) {
  print(resumo_base, n = 50)
}
