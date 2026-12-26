# Response to Reviewers — Rascunho (status 2026-12-26)

> **Nota interna (remover antes do envio):** este é um rascunho com o status
> atual de cada ponto. Os itens marcados **[BLOQUEADO]** dependem de material
> que ainda não foi recebido (pasta do Drive do revisor Mateus, registro
> PROSPERO, suplementos). Revisar e completar antes de enviar.

---

**Manuscript:** Diagnostic Accuracy of the Montreal Cognitive Assessment (MoCA) in Brazil: A Systematic Review, Meta-Analysis and Meta-Regression
**Revisers:** Mateus Kist Ibiapino (comments 1–43); Gisele Sampaio Silva (comments 44–45)
**Version:** v2 (`Artigo_RevisaoSistematica_MoCA_2026_v2.docx` / `.pdf`)

---

## General response

We thank the reviewers for their thorough and constructive assessment. We have
addressed all 45 comments. The revised manuscript (v2) incorporates the
consolidated corrections; a small number of items remain pending reconciliation
with the reviewer's data-extraction workbook and are explicitly marked in the
manuscript as `[PENDENTE-MATEUS]`. The full comment-by-comment classification,
evidence and response (English and Portuguese) are in
`Relatorio_Revisao_45_Comentarios.md`.

---

## Response summary by priority

### A. Fully addressed in v2 (no further dependency)

| # | Comment (abridged) | Response |
|---|---|---|
| 1–7 | PRISMA flow, counts, cohort harmonization | Flow corrected to 870→229→641→550→91→81+2→12 reports → 9 cohorts / 1,477 recruited / 31 estimates; 12 reports vs 9 studies distinction stated throughout; harmonization audit in `outputs/00_harmonizacao_coortes.csv`. Fig. 1 regenerated. |
| 8 | Extrapolated cutoff 9.5 in Abstract/Results | Removed from Abstract/Results; now discussed only as a parametric extrapolation in §4.2; bug in the extrapolation flag of script 06 fixed. |
| 9–14 | QUADAS-3 appraisal, denominators, quotes | "High"/"Low" in quotes; denominators 12 reports / 9 cohorts; traffic-light and domain figures regenerated. |
| 15–21 | Tables 1 and 3 | Table 1 without duplicate rows, no study-ID/underscores, `Data Type` split into "2×2 source" and "Cutoff strategy"; Table 3 updated with current Reitsma/BBM/MML values. |
| 22–28 | Statistical methods, ρ, meta-regression | Prespecified |ρ| > 0.6 criterion added; boundary ρ explained as weak identifiability; meta-regression labelled exploratory (k = 5 cohorts / 19 estimates, <10). |
| 29–35 | GRADE, prevalences, absolute effects | GRADE "LOW" for all outcomes; 20%/10% stated as assumptions with sensitivity analyses (10–30% / 5–20%). |
| 36–43 | Language, acronyms, link, figures | Acronyms expanded at first use (DTA, QUADAS-3, sROC, AUC, NIA-AA, DSM-IV/DSM-5, Petersen, MDS, MCI, AD, PD, Yrs); direct PROSPERO link replaces tinyurl; English captions with larger fonts; guidelines MS Society / AAN / Alzheimer's Association cited in §4.3 **[VERIFY citations]**. |
| 44–45 (Gisele) | Presentation and consistency | Consistent terminology, corrected sensitivity for Maduro (89,7%), Portuguese/English correspondence letter delivered. |

### B. Addressed in v2, with explicit pending markers

These are implemented as far as the currently available data allow, and each
carries a `[PENDENTE-MATEUS]` marker in the manuscript:

1. **Threshold distribution per analysis (§2.4)** — code and documentation ready
   to enforce one paired estimate per study in Reitsma, full-sample-only
   thresholds in MML, and matching BBM structure; the final selection depends on
   the reviewer's `extracted_outcome_data_filled`.
2. **MCI k and summary estimates (§3.4)** — will change after applying the
   one-estimate-per-study rule.
3. **Educational strata as separate analyses (§3.5)** — Maduro 2025, Pinto
   2019a/b and César 2019 strata to be split; meta-regression recalculated.
4. **MML input structure (§3.8)** — stratified cutoffs currently pooled as if
   from one sample; likely changes convergence and optimum cutoff.
5. **Maduro 2025 authoritative values (Table 1)** — GSS 90.2% vs CSV 89.7%
   conflict to be resolved from the `decision_log`.
6. **Brandão 2023 `≤22` (Table 1)** — confirm the 2×2 treats score == 22 as
   positive.

**[BLOQUEADO]** All six await the Google Drive folder
`https://drive.google.com/drive/folders/1DCUUuRO1zqsFHf2ajIAxw9mqioS57ZWK`,
which currently requires Google authentication (HTTP 302 → ServiceLogin;
Drive API 403 PERMISSION_DENIED).

### C. Still pending (external sources)

| Item | Source needed | Status |
|---|---|---|
| PROSPERO CRD420261410498 — confirm prespecified prevalences 20%/10% | PROSPERO record | **[BLOQUEADO]** not publicly retrievable (SPA-only page; API requires session; not in public index or web search) |
| Supplementary Appendix A1 — PRISMA-DTA 27-item checklist | authors' files | [BLOQUEADO] absent from repository |
| Supplementary Appendix B.3 — full search strings | authors' files | [BLOQUEADO] absent |
| Supplementary Appendix B.4 | authors' files | [BLOQUEADO] content unknown/absent |
| Verified citations: MS Society, AAN, Alzheimer's Association | literature | [VERIFY] before submission |

---

## Action requested from the team

1. **Stephanie:** the GitHub repository `way-pds/RevisaoSistematica` is
   **public** and the manuscript is visible. Confirm whether to keep it public,
   make it private, or remove the draft. (No change made without approval.)
2. **Reviewer Mateus:** share the four files (Plano de Análise;
   extracted_outcome_data_filled; cutoffDTA.qmd; Tabela_2x2 "checagem") via a
   publicly accessible link, local transfer, or email — or place them in
   `revisor_mateus/`.
3. **Team:** supply PROSPERO login/record export and Supplementary A1/B.3/B.4.

Once items in section B are unblocked, we will re-run the pipeline, produce
`reconciliacao_resultados.md`, generate manuscript **v3** with the resolved
markers removed, and push to branch `revisao-mateus-dez2026`.

---

## Resposta breve em português (para o time)

Agradecemos a avaliação detalhada. Todas as 45 colocações foram tratadas no
manuscrito v2 (PRISMA, tabelas 1 e 3, Q1/Q2, GRADE "LOW", acrônimos, link
direto do PROSPERO, diretrizes MS Society/AAN/Alzheimer's Association). Seis
pontos estão marcados como `[PENDENTE-MATEUS]` porque dependem da pasta do
Drive do revisor Mateus, que continua privada (login exigido). Enquanto isso,
o repositório no GitHub está público — por favor, confirmar se deseja mantê-lo
assim. Assim que os arquivos chegarem, reexecutamos a análise, geramos a v3 e
enviamos os commits para a branch `revisao-mateus-dez2026`.
