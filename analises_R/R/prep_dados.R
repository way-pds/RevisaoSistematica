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
#  * Harmonizacao de coortes (12 publicacoes -> 9 cohortes unicas):
#      Cluster A (Jundiai, N=136): Cecato 2014 (Estudo 9) + Martinelli & Cecato
#        2014 (Estudo 44) + Cecato 2016 (Estudo 1) -> prefixo Martinelli2014.
#        Cecato2014_9.1/9.2 sao duplicatas exatas de Martinelli2014_44.1/44.2.
#        Cecato2016_1.1 (AD vs MCI, <20.5, N=97) e um contraste de gravidade,
#        fora da definicao de rastreio caso vs controle saudavel do Q1 -> nao
#        entra na base analitica. Cecato2016_1.2 (MCI vs HC, <24.5, N=83) e
#        limiar quase identico ao mesmo contraste de Martinelli2014_44.1
#        (<25.0, N=84); mantem-se apenas 44.1 para evitar dupla contagem dos
#        mesmos participantes (swap 24.5 <-> 25.0 e uma sensibilidade opcional).
#      Cluster B (Recife, N=229): Pinto 2019a (Estudo 7) + Pinto 2019b
#        (Estudo 2) -> prefixo Pinto2019a (6 estimativas estratificadas).
#    A tabela auditativa e gravada em outputs/00_harmonizacao_coortes.csv.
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

# Tabela auditativa de harmonizacao 12 publicacoes -> 9 coortes
harmonizacao <- tibble::tribble(
  ~Coorte_analitica, ~Publicacoes, ~N_coorte, ~Efeito_no_numero_de_coortes, ~Decisao_estimativas,
  "Martinelli2014", "Cecato 2014 (Estudo 9); Martinelli & Cecato 2014 (Estudo 44); Cecato 2016 (Estudo 1)", 136, -2,
  "Preservadas: Martinelli2014_Est44.1/44.2/44.3. Descartadas duplicatas exatas: Cecato2014_9.1/9.2 (37/3/8/36 N=84; 51/0/1/39 N=91). Cecato2016_1.1 (AD vs MCI, <20.5, N=97): excluida por contraste de gravidade fora do Q1. Cecato2016_1.2 (MCI vs HC, <24.5, N=83): excluida por sobreposicao quase identica com 44.1 (<25.0, N=84) para evitar dupla contagem.",
  "Pinto2019a", "Pinto 2019a (Estudo 7); Pinto 2019b (Estudo 2)", 229, -1,
  "Preservadas: 6 estimativas estratificadas Pinto2019a_Est7.1-7.6. Pinto 2019b mantida apenas como avaliacao QUADAS-3 por publicacao.",
  "Memoria2013", "Memoria et al. 2013 (Estudo 3)", 112, 0, "Coorte independente (3 estimativas).",
  "Almeida2019", "Almeida et al. 2019 (Estudo 4)", 89, 0, "Coorte independente (2 estimativas).",
  "Breder2017", "Breder et al. 2017 (Estudo 5)", 43, 0, "Coorte independente (2 estimativas); excluida do pool quantitativo principal por padrao-ouro DADS.",
  "Cesar2019", "Cesar et al. 2019 (Estudo 6)", 630, 0, "Coorte independente (7 estimativas; 630 recrutados / 630 analisados; 487 na 2x2 principal).",
  "Brandao2023", "Brandao et al. 2023 (Estudo 8)", 69, 0, "Coorte independente (4 estimativas).",
  "Sobreira2015", "Sobreira et al. 2015 (Estudo 10)", 79, 0, "Coorte independente (2 estimativas).",
  "Maduro2025", "Maduro et al. 2025 (Estudo 43)", 90, 0, "Coorte independente (2 estimativas)."
)
write_excel_csv(harmonizacao, file.path(dir_outputs, "00_harmonizacao_coortes.csv"))

if (interactive()) {
  print(resumo_base, n = 50)
}
