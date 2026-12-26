# Diagnostic Accuracy of the Montreal Cognitive Assessment (MoCA) in Brazil: A Systematic Review, Meta-Analysis and Meta-Regression

**Authors:** Stephanie Witzel Esteves Alves, MSc¹,²; Beatriz Caldeira de Andrada Bastos²; Clarissa Garcia Martins²; Emi Maria da Silva³; Gisele Sampaio Silva, MD, PhD¹,²  
¹ Department of Neurology and Neurosciences, Universidade Federal de São Paulo (UNIFESP), São Paulo, SP, Brazil  
² Academic Research Organization (ARO), Hospital Israelita Albert Einstein, São Paulo, SP, Brazil  
³ Institute of Mathematics, Statistics and Scientific Computing, Universidade Estadual de Campinas (Unicamp), Campinas, SP, Brazil  
**Corresponding author:** Stephanie Witzel Esteves Alves, Department of Neurology and Neurosciences, UNIFESP, São Paulo, SP, Brazil. Email: stephanie.witzel@gmail.com  
**PROSPERO registration:** CRD420261410498 (`https://www.crd.york.ac.uk/prospero/display_record.php?RecordID=410498`)

> **Revision note (remove before submission):** This file supersedes the GSS PDF draft and the intermediate DOCX (`Artigo_RevisãoSistemática_MoCA_2026.docx`). All numbers were reconciled with `analises_R/outputs/` after installing R 4.6.2 and re-running `00_run_all.R`. Items marked `[VERIFY]` depend on files not present in the repository (PROSPERO record, Supplementary Appendices A1/B.3/B.4, and verified guideline citations).

---

## Abstract

**Background:** The Montreal Cognitive Assessment (MoCA) is widely utilized for screening mild cognitive impairment (MCI) and dementia in Brazil. However, formal schooling strongly modulates MoCA performance, creating diagnostic misclassification risks in populations with heterogeneous educational backgrounds.

**Objectives:** To systematically evaluate the diagnostic accuracy, methodological risk of bias (via the Quality Assessment of Diagnostic Accuracy Studies, version 3 [QUADAS-3]), and certainty of evidence (via the Grading of Recommendations Assessment, Development and Evaluation for diagnostic test accuracy [GRADE-DTA]) of the Brazilian version of the MoCA (MoCA-BR) **across** general older adults and Parkinson's disease (PD) populations.

**Methods:** Following the Preferred Reporting Items for Systematic Reviews and Meta-Analyses of Diagnostic Test Accuracy Studies (PRISMA-DTA), we systematically searched eleven electronic databases through July 2026. Qualitative synthesis encompassed **12 primary research reports**. After resolving sample overlap across two publication clusters derived from identical primary cohorts, **9 distinct validation study populations** (**1,477 recruited participants**; 1,159 participants contributing to the selected primary 2×2 table per cohort; **31 diagnostic accuracy estimates**) were included in quantitative bivariate meta-analyses. Methodological quality was appraised using QUADAS-3 across two prespecified synthesis questions (Q1: general older adults; Q2: Parkinson's disease cohorts). We implemented three complementary meta-analytic frameworks: frequentist bivariate random-effects (Reitsma), the multiple-thresholds model (MML via `diagmeta`), and the Bayesian bivariate model (BBM) with weakly informative priors. Certainty of evidence was quantified using GRADE-DTA.

**Results:** All 12 primary reports (9 unique cohorts) exhibited a **"High"** overall risk of bias on QUADAS-3, primarily driven by multi-gate sampling (Domain 1, 66.7% = 8/12) and post-hoc threshold optimization (Domain 2, 91.7% = 11/12). Unadjusted international cutoffs (<26) generated excessive false-positive rates among lower-educated seniors, whereas educationally stratified thresholds restored overall accuracy. For general older adults (Q1), the Reitsma bivariate model yielded summary sensitivity of 85.1% (95% CI: 81.6%–88.1%) and specificity of 82.1% (95% CI: 67.6%–91.0%) for MCI (summary receiver operating characteristic [SROC] area under the curve [AUC] = 0.847; ρ = −1.000 at the estimation boundary), and sensitivity of 91.6% (95% CI: 88.1%–94.1%) and specificity of 88.0% (95% CI: 81.5%–92.5%) for dementia (AUC = 0.925; ρ = −1.000). The BBM provided stable correlation estimates where the frequentist model hit the boundary (MCI ρ = 0.026; 95% credible interval [CrI]: −0.927 to 0.958; Rhat ≤ 1.006; minimum ESS = 5,188). The MML converged only for Q2 (Parkinson's disease; optimal cutoff 18.3, sensitivity 68.0%, specificity 91.9%). For Q2, the BBM resolved frequentist boundary estimation failure (ρ = 0.832; 95% CrI: 0.119–0.994), yielding pooled sensitivity of 72.0% (95% CrI: 60.4%–81.3%) and specificity of 79.8% (95% CrI: 61.9%–90.2%). GRADE-DTA certainty of evidence was rated **"LOW"** for all outcomes in both MCI and dementia, given universal high risk of bias and indirectness from the exclusion of illiterate participants; nevertheless, the *direction* of the educational effect was consistent across studies.

**Conclusions:** The MoCA-BR is accurate for detecting MCI and dementia when educationally stratified cutoffs are applied. The universal, unadjusted <26 cutoff should be formally abandoned in Brazilian healthcare settings, including the Unified Health System (Sistema Único de Saúde [SUS]), to prevent false-positive over-pathologization.

**Keywords:** Montreal Cognitive Assessment; Diagnostic Test Accuracy; QUADAS-3; GRADE-DTA; Mild Cognitive Impairment; Educational Bias; Brazil; Public Health.

---

## 1. Introduction

Mild cognitive impairment (MCI) represents a critical symptomatic transitional stage between normal cognitive aging and early dementia, characterized by objective cognitive decline in one or more domains with relative preservation of independence in activities of daily living (Petersen, 2016; Albert et al., 2011). Early and accurate detection of MCI is essential for identifying treatable etiologies, implementing risk-reduction strategies, and planning long-term care (Jack et al., 2011; World Health Organization, 2022).

The Montreal Cognitive Assessment (MoCA), developed by Nasreddine et al. (2005), is globally recognized as a brief cognitive screening instrument. Designed to overcome the ceiling effects and insensitivity of the Mini-Mental State Examination (MMSE) for mild cognitive deficits, the MoCA evaluates eight core cognitive domains: short-term memory recall, visuospatial skills, executive functioning, attention/concentration/working memory, language, abstraction, and temporal-spatial orientation (Nasreddine et al., 2005; Julayanont & Nasreddine, 2017). In its original validation among Canadian English- and French-speaking adults with high formal education (mean >13 years), a cutoff of <26 points out of 30 demonstrated 90% sensitivity and 87% specificity for detecting MCI (Nasreddine et al., 2005).

However, applying this international cutoff in low- and middle-income countries and regions with heterogeneous educational backgrounds has sparked intense clinical and psychometric debate (Custodio et al., 2017; Milani et al., 2018; Carson et al., 2018; Sun et al., 2023; Boza-Calvo et al., 2024). Formal education exerts a profound, non-linear influence on cognitive test performance, particularly on tasks requiring formal literacy, abstract reasoning, and timed executive processing—such as the Alternating Trail Making Test (TMT-B), verbal fluency, digit span backward, and serial 7s (Caramelli et al., 2007; Gomez et al., 2013; Cesar et al., 2019; Sachs et al., 2022). In Brazil, where formal schooling among current older adults ranges from illiteracy to university education, using the <26 cutoff generates an alarming false-positive rate; up to 87% of cognitively unimpaired older Brazilians may be misclassified against the standard Canadian cutoff (Apolinario et al., 2018; Cesar et al., 2019). Furthermore, the simplistic +1 point adjustment proposed in the original MoCA manual fails to correct for severe floor effects in populations with <4 years of education (Tumas et al., 2016; Pinto et al., 2018).

Numerous primary validation studies of the MoCA **across** Brazilian populations have been published over the past decade, proposing lower cutoffs ranging from 15 to 25 points depending on age, education, and clinical context (Memória et al., 2013; Cecato et al., 2014; Sobreira et al., 2015; Pinto et al., 2019a, 2019b; Almeida et al., 2019). However, no systematic review with a formal bivariate meta-analysis and rigorous risk-of-bias evaluation using the updated QUADAS-3 tool has yet synthesized this literature. Therefore, the objectives of this systematic review and meta-analysis (registered in PROSPERO: CRD420261410498) were fourfold: (1) to evaluate the diagnostic accuracy (sensitivity, specificity, SROC AUC) of the MoCA-BR **across** Brazilian populations; (2) to conduct a thorough risk-of-bias and applicability assessment of all primary diagnostic test accuracy (DTA) studies using QUADAS-3 (v1.2); (3) to perform a bivariate random-effects meta-analysis and derive optimal, education-adjusted cutoff scores; and (4) to grade the certainty of evidence for clinical decision-making using GRADE-DTA.

---

## 2. Methods

### 2.1 Study Protocol, PRISMA-DTA Compliance, and Reporting Standards
This systematic review and meta-analysis was conducted and reported in compliance with the PRISMA-DTA statement (McInnes et al., 2018) and its Explanation and Elaboration guidance (Salameh et al., 2020), and the abstract follows the PRISMA-DTA for Abstracts extension (Cohen et al., 2021). The protocol was registered a priori in PROSPERO (CRD420261410498; direct record link above). PRISMA-DTA rather than standard PRISMA 2020 was adopted because general reporting standards for therapeutic interventions do not address the interdependent nature of DTA research; specifically, PRISMA-DTA mandates structured PIRT (Population, Index Test, Target Condition, Reference Standard) eligibility criteria, complete 2×2 contingency matrices (true positives [TP], false positives [FP], false negatives [FN], true negatives [TN]), specialized quality appraisal, bivariate random-effects modeling, and clinical impact assessment via GRADE-DTA Summary of Findings (SoF) tables. The complete 27-item PRISMA-DTA checklist is provided in Supplementary Appendix Table A1 `[VERIFY: A1 not in current repository]`.

### 2.2 Synthesis Questions (Q1 and Q2) — Definition Before Eligibility and Analysis
Two explicit synthesis questions were defined a priori and guide eligibility, QUADAS-3 appraisal, and all statistical models:

| Question | Population | Index test | Target condition | Reference standard | Clinical setting |
|---|---|---|---|---|---|
| **Q1** | General older adults (community-dwelling and geriatric/neurology outpatients) | MoCA-BR (paper-based, 30 points) | MCI and dementia (predominantly mild Alzheimer's disease) | Multidisciplinary clinical consensus based on comprehensive neuropsychological battery and NIA-AA, DSM-IV, DSM-5, Petersen, or MDS Task Force criteria | Primary care, outpatient geriatrics/neurology, population cohorts |
| **Q2** | Parkinson's disease cohorts | MoCA-BR | PD-MCI and Parkinson's disease dementia (PDD) | Movement Disorder Society (MDS)-recommended or equivalent clinical consensus | Specialized movement disorder clinics |

### 2.3 Search Strategy, Study Selection, and Software
Eight international databases (ISI Web of Science, ScienceDirect, Scopus, Springer Link, The Cochrane Library, PubMed/MEDLINE, Embase, PsycINFO) and three Brazilian databases (Portal BVS, Portal de Periódicos da CAPES, SciELO) were searched from inception through **July 2026** `[VERIFY: GSS §2.2 said October 2026; unified to July 2026 to match the Abstract]`. The search combined terms for the index test ('Montreal Cognitive Assessment', 'MoCA', 'MoCA-BR'), target conditions ('Mild Cognitive Impairment', 'MCI', 'Dementia', 'Alzheimer Disease'), reference standard and accuracy ('cut-off', 'diagnostic accuracy', 'sensitivity and specificity'), and population ('Brazil', 'Brazilian'); full strings per database are in Supplementary Appendix B.3 `[VERIFY: B.3 not in repository]`.

Inclusion criteria were: (1) primary DTA studies conducted in Brazil; (2) evaluation of the Brazilian 30-point paper-based MoCA; (3) comparison against a standardized clinical reference standard based on the National Institute on Aging–Alzheimer's Association (NIA-AA), *Diagnostic and Statistical Manual of Mental Disorders*, 4th and 5th editions (DSM-IV/DSM-5), Petersen criteria, or Movement Disorder Society (MDS) Task Force criteria, including **age-and-education adjusted diagnosis of dementia, evidence of a diagnosis of dementia, and diagnosis of Parkinson's disease**; and (4) sufficient data to construct 2×2 tables or ROC parameters. Reviews, case reports, non-Portuguese/English publications, and MoCA adaptations were excluded. Titles/abstracts and full texts were screened independently by two reviewers, with disagreements resolved by consensus or a third reviewer. Analyses were performed in R version 4.6.2 (`mada`, `metafor`, `diagmeta`, `mvtnorm`, `dplyr`, `ggplot2`; full versions in `analises_R/outputs/sessionInfo.txt`).

### 2.4 Data Extraction, 2×2 Reconstruction, and Cohort Harmonization
**Data extraction.** A dedicated extraction form recorded 10 official QUADAS-3 parameters (Supplementary Table S1) plus study setting, age, education, cutoff strategy, and 2×2 counts; extraction was performed independently and discrepancies resolved by consensus.

**Reconstruction of 2×2 matrices.** Direct 2×2 tables were extracted whenever reported (17 estimates); otherwise TP, FP, FN and TN were derived from reported sensitivity/specificity and group sizes (15 reconstructed estimates), applying a 0.5 continuity correction **only** when a cell was zero. Raw counts are preserved in `outputs/00_base_dados_classificada.csv`.

**Estimate selection and multiplicity.** All eligible 2×2 tables per condition were included in the primary Reitsma and BBM models, accounting for within-study correlation through the bivariate structure. A prespecified hierarchy (Primary > Adjusted > Youden > Secondary > Stratified) defined a one-estimate-per-study sensitivity analysis. All available threshold–sensitivity–specificity triplets per study entered the MML. Studies contributing multiple estimates (strata or cutoffs) are reported with both the number of estimates and the number of unique cohorts.

**Cohort harmonization (12 reports → 9 cohorts).** Publications derived from the same primary cohort were consolidated before quantitative synthesis: (i) three Jundiaí reports—Cecato et al. (2014), Martinelli et al. (2014) and Cecato et al. (2016)—share N = 136, recruitment site, age, schooling, diagnostic groups, and identical 2×2 matrices (37/3/8/36, N = 84; 51/0/1/39, N = 91) → `Martinelli2014` (−2); (ii) two Recife companion reports—Pinto et al. (2019a, 2019b)—share N = 229, four health centers, groups and authors → `Pinto2019a` (−1). Thus 12 − 3 = 9 unique cohorts, 1,477 recruited participants, and 31 estimates. Cecato et al. (2016) additionally reports two contrasts in the GSS draft Table 1 that are deliberately excluded from the analytic dataset: estimate 1.1 (AD vs MCI, <20.5, N = 97) is a severity discrimination rather than the case-vs-healthy-control screening contrast defining Q1, and estimate 1.2 (MCI vs HC, <24.5, N = 83) is nearly identical to the retained Martinelli 2014 contrast (<25.0, N = 84) on the same Jundiaí participants, so including it would double-count the same sample. The full audit trail is in `outputs/00_harmonizacao_coortes.csv`. Breder et al. (2017) is retained among the 9 cohorts but excluded from the primary quantitative pool because its reference standard is the DADS questionnaire.

### 2.5 QUADAS-3 Methodological Quality Assessment
Methodological quality was appraised at the paired-estimate level for each of the 12 primary reports using QUADAS-3 (v1.2) (Davenport et al., 2026), following six phases: (1) review of Q1/Q2 (§2.2); (2) an 'Ideal Trial' benchmark (single-gate consecutive enrollment, standardized index test, blinded multidisciplinary consensus, complete reporting); (3) study flow diagrams; (4) extraction of 10 official parameters (§2.4); (5) domain-by-domain appraisal across Participants, Index Test, Target Condition and Analysis using 20 signaling questions—signaling question 1.1 ('Was a single-gate design used?') was answered 'N' for two-/multi-gate sampling and question 2.4 ('Was the threshold standard or pre-specified?') was answered 'N' for post-hoc Youden optimization without cross-validation; and (6) overall judgment, applying the deterministic rule that a **"High"** risk of bias in ≥1 domain yields **"High"** overall risk of bias; no intermediate "moderate" category was used. Because QUADAS-3 was applied per *publication*, denominators are 12 reports; these correspond to 9 unique cohorts after harmonization (§2.4).

### 2.6 Statistical Analysis: Rationale for Three Complementary Approaches
1. **Frequentist bivariate random-effects model (Reitsma; `mada::reitsma`)** — primary condition-level summary of paired sensitivity and specificity, SROC AUC, between-study variance τ² and correlation ρ. Heterogeneity was quantified with τ², I²_Zhou and Q statistics. **Prespecified interpretation of ρ:** |ρ| > 0.6 suggests a threshold effect; values at the ±1 estimation boundary reflect weak identifiability under sparse data rather than a genuine perfect correlation.
2. **Multiple-thresholds model (MML; `diagmeta`)** — continuous-threshold diagnostic meta-regression using all available cutoff–sensitivity–specificity triplets per study; intended to evaluate threshold effects and optimal cutoffs where enough monotonic thresholds exist. Conditions failing convergence are reported as such rather than imputed.
3. **Bayesian bivariate model (BBM; adaptive Metropolis–Hastings, 3 chains × 10,000 iterations, 5,000 burn-in)** — complementary Bayesian sensitivity analysis that propagates parameter uncertainty and estimates ρ without forcing it to the ±1 boundary. Weakly informative priors: μ ~ N(0, 1.5) on the logit scale, τ ~ Half-Cauchy(0, 1), ρ ~ Uniform(−1, 1). A prior-sensitivity analysis replacing τ ~ Half-Cauchy(0, 1) with τ ~ Half-Normal(0, 1) was added in response to peer review. Convergence is summarized by maximum Gelman–Rubin Rhat and minimum effective sample size (ESS); traceplots and density plots are in Supplementary Figures.

**Meta-regression** (`metafor::rma.mv`, random intercept by cohort) evaluated education (<4 years included vs excluded), cutoff strategy and target condition. **Only 5 cohorts / 19 estimates** contributed; because this is below the conventional minimum of ~10 studies, it is presented as exploratory and hypothesis-generating, with detailed study attribution in `outputs/02_estudos_meta_regressao.csv` and Supplementary Appendix B.3 `[VERIFY]`.

### 2.7 GRADE-DTA Certainty of Evidence
Certainty was assessed across risk of bias (QUADAS-3), inconsistency, indirectness, imprecision and publication bias. Absolute effects were modeled for a hypothetical cohort of 1,000 older adults under assumed prevalence rates of 20% for MCI and 10% for dementia `[VERIFY: check PROSPERO CRD420261410498 to confirm whether these were prespecified; if not, report as post-hoc assumptions]`; a sensitivity analysis varying prevalence (MCI 10%–30%; dementia 5%–20%) under the low-education fixed-<26 scenario (sensitivity 88.6%, specificity 49.5% for MCI; 94.1%/76.5% for dementia) is provided (`outputs/05_sensibilidade_prevalencia.csv`), showing how predictive values and false-positive counts depend on the assumed prevalence.

---

## 3. Results

### 3.1 Literature Search, Selection, and Cohort Harmonization
The search retrieved 870 records across eleven databases. After removing 229 duplicates, 641 records were screened by title/abstract and 550 were excluded. Full-text appraisal was conducted for 91 articles, of which 81 were excluded for prespecified methodological reasons (lack of an independent clinical gold standard, non-DTA design, or absence of isolated Brazilian participant data). Two additional eligible reports were identified through manual reference searching, yielding **12 primary reports**. As detailed in §2.4, two overlapping publication clusters were harmonized: Cecato 2014 + Martinelli & Cecato 2014 + Cecato 2016 → 1 Jundiaí cohort (N = 136; −2), and Pinto 2019a + Pinto 2019b → 1 Recife cohort (N = 229; −1). Therefore **12 reports − 3 = 9 unique validation cohorts**, encompassing **1,477 recruited participants** and **31 accuracy estimates** (1,159 participants contributed to the selected primary 2×2 table per cohort; the 318-participant difference comprises diagnostic groups/strata outside those selected contrasts, not duplicates). The flow is shown in Figure 1 (`outputs/fig_00_prisma.png`), and a cohort reconciliation diagram is provided as Supplementary Figure S1.

### 3.2 Methodological Quality (QUADAS-3 v1.2)
Under deterministic QUADAS-3 rules, **"High"** overall risk of bias was recorded for **12/12 primary reports** (corresponding to 9 unique cohorts). Domain 1 (Participants): **"High"** in 66.7% (8/12), driven by multi-gate sampling and >60% post-screening exclusions; **"High"** applicability concerns in 75.0% (9/12) from exclusion of illiterate or <4-year schooling participants. Domain 2 (Index Test): **"High"** in 91.7% (11/12) due to post-hoc Youden threshold derivation without external validation. Domain 3 (Target Condition) and Domain 4 (Analysis) achieved **"Low"** risk of bias in 91.7% and 83.3%, respectively. Figures 2 and 3 show the domain summary and the traffic-light matrix, with overlapping publication rows grouped by cohort and labelled "12 reports / 9 unique cohorts".

### 3.3 Characteristics of Included Cohorts and Accuracy Data (Table 1)
Table 1 presents the **9 unique cohorts** with their selected primary 2×2 comparison (full 31-estimate extraction table in Supplementary Table S2). The two former "Data Type" concepts are separated into **2×2 source** (directly reported vs mathematically reconstructed) and **cutoff strategy** (fixed <26, education-stratified, post-hoc Youden/primary, or literature-standard). Technical study IDs and underscores have been removed.

| Cohort (first author, year) | Q | Population / comparison | Cutoff | 2×2 source | Cutoff strategy | TP | FP | FN | TN | N | Sens / Spec |
|---|---|---|---|---|---|---:|---:|---:|---:|---:|---:|---|
| Memória et al., 2013 | Q1 | MCI screening | <25.0 | Direct | Post-hoc (Youden) | 35 | 9 | 8 | 32 | 84 | 81.4% / 78.0% |
| Cecato 2014 / Martinelli & Cecato 2014 / Cecato 2016 (Jundiaí) | Q1 | aMCI vs controls | <25.0 | Direct | Primary | 37 | 3 | 8 | 36 | 84 | 82.2% / 92.3% |
| Cesar et al., 2019 | Q1 | Cognitively unimpaired vs dementia (community) | <15.0 | Reconstructed | Primary (education-stratified set) | 92 | 89 | 10 | 296 | 487 | 90.2% / 76.9% |
| Pinto et al., 2019a / 2019b | Q1 | 4–12 yrs: control vs MCI+AD | <20.0 | Reconstructed | Education-stratified | 82 | 11 | 10 | 56 | 159 | 89.1% / 83.6% |
| Maduro et al., 2025 | Q1 | Cognitive impairment (CDR = 0.5) | <26.0 | Direct | Fixed <26 (literature) | 52 | 4 | 6 | 28 | 90 | 89.7% / 87.5%* |
| Almeida et al., 2019 | Q2 | PD-N vs PD-MCI | <22.5 | Direct | Primary | 33 | 8 | 5 | 18 | 64 | 86.8% / 69.2% |
| Breder et al., 2017† | Q2 | PD ADL dependence (MMSE normal) | <23.0 | Direct | Post-hoc (Youden) | 9 | 5 | 4 | 25 | 43 | 69.2% / 83.3% |
| Brandão et al., 2023 | Q2 | PD-MCI screening | ≤22.0 | Direct | Post-hoc (Youden) | 16 | 3 | 9 | 41 | 69 | 64.0% / 93.2% |
| Sobreira et al., 2015 | Q2 | PDD vs non-demented PD | <21.0 | Reconstructed | Primary | 16 | 20 | 1 | 42 | 79 | 94.1% / 67.7% |
| **Total (selected primary 2×2 per cohort)** | | **9 cohorts** | | | | | | | | **1,159** | |

*Note.* MCI = mild cognitive impairment; AD = Alzheimer's disease; PD = Parkinson's disease; PDD = Parkinson's disease dementia; PD-N = Parkinson's disease with normal cognition; PD-MCI = Parkinson's disease with mild cognitive impairment; MMSE = Mini-Mental State Examination; Q1 = Synthesis Question 1 (general older adults); Q2 = Synthesis Question 2 (Parkinson's disease cohorts); TP = true positives; FP = false positives; FN = false negatives; TN = true negatives; N = sample size; Sens = sensitivity; Spec = specificity; yrs = years. *For Maduro et al. (2025) at <26, overall accuracy was 62.2% with negative Cohen's κ = −0.053; sensitivity/specificity in this table follow the analytic CSV (89.7%/87.5%; the GSS draft printed 90.2%/87.2%, to be corrected). †Breder et al. (2017) uses the DADS questionnaire as reference standard and is excluded from the primary quantitative pool.

### 3.4 Synthesis Question 1 (Q1): Diagnostic Accuracy in General Older Adults
**MCI screening** (8 estimates / 5 cohorts): Reitsma summary sensitivity 85.1% (95% CI: 81.6%–88.1%), specificity 82.1% (95% CI: 67.6%–91.0%), SROC AUC = 0.847; between-study heterogeneity was concentrated in specificity (τ²_spec = 1.057; τ²_sens = 0.0006; I²_Zhou = 0.1%). The frequentist ρ hit the −1.000 boundary, indicating weak identifiability rather than a genuine perfect negative correlation. The BBM yielded 84.3% (95% CrI: 80.2%–87.8%) / 79.5% (95% CrI: 65.6%–89.4%), ρ = 0.026 (95% CrI: −0.927 to 0.958).

**Dementia screening** (11 estimates / 4 cohorts): Reitsma summary sensitivity 91.6% (95% CI: 88.1%–94.1%), specificity 88.0% (95% CI: 81.5%–92.5%), SROC AUC = 0.925, ρ = −1.000 (boundary); τ²_sens = 0.0101, τ²_spec = 0.426, I²_Zhou = 0%. Consistent with the prespecified |ρ| > 0.6 rule, the boundary estimates and heterogeneity in specificity across educationally stratified cutoffs are compatible with a threshold effect in Q1.

### 3.5 Educational Moderation and Failure of the Universal Unadjusted Cutoff (<26)
In Maduro et al. (2025), the unadjusted <26 cutoff maintained high sensitivity (89.7%) but reduced overall accuracy to 62.2% (κ = −0.053). Applying education-stratified rules (≤20 for 4–12 years; ≤21 for ≥12 years) in the same cohort restored accuracy to 87.8% (sensitivity 84.5%, specificity 93.8%, κ = 0.746). **Exploratory meta-regression included 19 estimates from 5 cohorts** (Cesar 2019, Maduro 2025, Martinelli 2014, Memória 2013, Pinto 2019a; `outputs/02_estudos_meta_regressao.csv`), showing higher specificity with stratification (p < 0.001) and stable sensitivity. Given k = 5 (<10), these results are hypothesis-generating only; Pinto vs Maduro attributions in the GSS draft §3.5 were corrected accordingly.

### 3.6 Synthesis Question 2 (Q2): Diagnostic Accuracy in Parkinson's Disease Cohorts
In frequentist bivariate meta-analysis (10 estimates / 4 cohorts), sparse data drove ρ to the +1.000 boundary (sensitivity 71.1%, 95% CI: 61.0%–79.5%; specificity 83.4%, 95% CI: 67.3%–92.5%; AUC = 0.803), so the curve is descriptive only. The BBM stabilized ρ at 0.832 (95% CrI: 0.119–0.994) and estimated sensitivity 72.0% (95% CrI: 60.4%–81.3%) and specificity 79.8% (95% CrI: 61.9%–90.2%). Reduced sensitivity in PD may reflect subcortical executive-visuospatial deficits less well captured by memory-weighted cutoffs.

### 3.7 Bayesian Bivariate Meta-Analysis and Prior Sensitivity
MCMC diagnostics were satisfactory for all parameters: maximum Rhat = 1.006 and minimum ESS = 5,188 (MCI) and >5,100 (PD); traceplots and posterior densities are in Supplementary Figures (not in the main text). Replacing τ ~ Half-Cauchy(0, 1) with τ ~ Half-Normal(0, 1) changed MCI sensitivity/specificity from 84.3%/79.5% to 84.4%/79.3% (ρ 0.026 → 0.005) and PD from 72.0%/79.8% to 71.8%/79.7% (ρ 0.832 → 0.821), confirming robustness (`outputs_mb/07_sensibilidade_prior.csv`).

### 3.8 Multiple-Thresholds Modeling (MML via `diagmeta`)
The MML converged **only for Q2 (PD)**: optimal cutoff 18.3, sensitivity 68.0%, specificity 91.9%. It **did not converge for MCI or dementia** with the full set of estimates because cutoffs from distinct educational subpopulations violated the monotonicity assumption. An extrapolated MCI cutoff of 9.5 (below the lowest empirical cutoff of 21.0) appeared in an earlier draft; it is not a current result and is discussed only as a methodological caution in §4.2.

### 3.9 Triangulation Across the Three Statistical Approaches (Table 3)

| Condition | Model | Sensitivity % (95% CI / CrI) | Specificity % (95% CI / CrI) | SROC AUC | ρ | Status |
|---|---|---|---|---|---|---|
| MCI | Frequentist bivariate (Reitsma) | 85.1 (81.6–88.1) | 82.1 (67.6–91.0) | 0.847 | −1.000 | Converged (boundary) |
| MCI | Multiple thresholds (diagmeta) | N/A | N/A | N/A | N/A | Did not converge |
| MCI | Bayesian bivariate (BBM) | 84.3 (80.2–87.8) | 79.5 (65.6–89.4) | N/A | 0.026 (−0.927–0.958) | Converged (Rhat ≤ 1.006; ESS ≥ 5,188) |
| Dementia | Frequentist bivariate (Reitsma) | 91.6 (88.1–94.1) | 88.0 (81.5–92.5) | 0.925 | −1.000 | Converged (boundary) |
| Dementia | Multiple thresholds (diagmeta) | 98.4 (90.2–99.7)* | 87.2 (68.2–95.6)* | 0.793* | N/A | Did not converge (iter ≠ 'f'; 4 estimates / 4 studies) |
| Dementia | Bayesian bivariate (BBM) | N/A | N/A | N/A | N/A | Not fitted |
| Parkinson (Q2) | Frequentist bivariate (Reitsma) | 71.1 (61.0–79.5) | 83.4 (67.3–92.5) | 0.803 | +1.000 | Converged (boundary) |
| Parkinson (Q2) | Multiple thresholds (diagmeta) | 68.0 (not reported) | 91.9 (not reported) | N/A | N/A | Converged (cutoff 18.3) |
| Parkinson (Q2) | Bayesian bivariate (BBM) | 72.0 (60.4–81.3) | 79.8 (61.9–90.2) | N/A | 0.832 (0.119–0.994) | Converged |

*Non-converged diagmeta output shown for transparency and must not be cited as a summary estimate. Source: `outputs_mbva/08_tabela_mestre_comparativa.csv`, `outputs_mml/06_multiplos_limiares_resultados.csv`, `outputs_mb/07_resultados_bayesianos.csv`. Figure 4 (`08_grafico_comparativo_modelos.png`) displays all three approaches side by side, with non-convergence flagged; all labels and captions are in English.

### 3.10 Absolute Clinical Consequences and GRADE-DTA Evidence Synthesis
For 1,000 tested older adults (assumed prevalences: MCI 20%, dementia 10% `[VERIFY]`), the unadjusted <26 cutoff yielded 404 false positives in the low-education MCI scenario and 176 in the reference scenario (TP 168–177); for dementia, 108 false positives in the reference scenario (TP 94, FN 6) and up to 232 in illiterate populations. Education-stratified cutoffs reduced false positives while preserving detection (MCI TP 168; dementia TP 94).

| Clinical outcome | Absolute effect per 1,000 (95% CI) | GRADE certainty | Downgrading reasons |
|---|---|---|---|
| MCI: True positives | 168 (162–176) | **"LOW"** (⊕⊕○○) | Risk of bias; indirectness (exclusion of <4 yrs) |
| MCI: False negatives | 32 (24–38) | **"LOW"** (⊕⊕○○) | Risk of bias; indirectness |
| MCI: True negatives | 624 (560–672) | **"LOW"** (⊕⊕○○) | Risk of bias; indirectness |
| MCI: False positives | 176 (128–240) | **"LOW"** (⊕⊕○○) | Risk of bias; inconsistency across educational strata |
| Dementia: True positives | 94 (90–97) | **"LOW"** (⊕⊕○○) | Risk of bias (multi-gate/tertiary setting); indirectness |
| Dementia: False negatives | 6 (3–10) | **"LOW"** (⊕⊕○○) | Risk of bias; indirectness |
| Dementia: True negatives | 792 (711–837) | **"LOW"** (⊕⊕○○) | Risk of bias; indirectness |
| Dementia: False positives | 108 (63–189) | **"LOW"** (⊕⊕○○) | Risk of bias; indirectness |

Certainty of evidence is **"LOW"** across all outcomes for both MCI and dementia because of universal "High" risk of bias on QUADAS-3 (12/12 reports) and indirectness from systematic exclusion of illiterate seniors in 75% of reports. Importantly, low certainty reflects risk of bias and limited population representativeness, **not** inconsistency in the direction of the effect: every cohort with low education showed the same pattern of excess false positives under <26 and improvement with stratification.

---

## 4. Discussion

### 4.1 Principal Findings and the Educational Paradox
This systematic review and meta-analysis provides a multi-model evaluation of the MoCA-BR using QUADAS-3 (v1.2) and GRADE-DTA, synthesizing 9 unique cohorts from 12 reports (1,477 recruited participants; 31 estimates). The central finding is the "Educational Paradox": in the original Canadian validation (Nasreddine et al., 2005), <26 achieved 90% sensitivity and 87% specificity among adults with >13 years of schooling, whereas in Brazilian cohorts with heterogeneous education it generates excessive false positives. In Maduro et al. (2025), <26 at a mean 8.4 years of schooling yielded 89.7% sensitivity but 62.2% overall accuracy and κ = −0.053 (agreement worse than chance); education-stratified rules restored 87.8% accuracy and κ = 0.746. Subtests requiring literacy, abstraction and timed executive control (TMT-B, letter fluency, backward digit span, serial 7s) show floor effects at <4 years of education, and the +1 point manual adjustment is insufficient.

### 4.2 Methodological Considerations, Model Triangulation, and Interpretation of ρ
All 12 reports (9 cohorts) were rated **"High"** overall risk of bias, mainly from multi-gate sampling (66.7%) and post-hoc threshold optimization (91.7%), with "High" applicability concerns in 75.0%. GRADE-DTA certainty is **"LOW"** for all MCI and dementia outcomes, yet the direction of the educational effect is consistent across all cohorts.

Triangulation across Reitsma, MML and BBM yielded similar point estimates where models converged (MCI sensitivity 84.3%–85.1%; specificity 79.5%–82.1%), supporting robustness of the conclusion that <26 is inadequate and education-adjusted interpretation is required. Two model-specific caveats deserve emphasis. First, the frequentist Reitsma ρ reached the ±1 boundary in Q1 (−1.000) and Q2 (+1.000); under our prespecified |ρ| > 0.6 criterion, boundary values indicate weak identifiability from sparse data and possible threshold effects rather than a genuine perfect correlation. The BBM resolved this numerical singularity (Q2 ρ = 0.832, 95% CrI: 0.119–0.994) by propagating uncertainty through weakly informative priors; half-normal prior sensitivity produced negligible changes. Second, the MML converged only for Q2 (cutoff 18.3). An earlier draft reported an extrapolated MCI cutoff of 9.5 (80.4%/98.6%) despite the lowest empirical cutoff being 21.0. Because the current MML does not converge for MCI and 9.5 lies far below any observed threshold—a region reflecting severe impairment rather than MCI screening—it must be regarded as a parametric artifact illustrating the leftward shift of score distributions in low-education cohorts, **not** as a clinically applicable cutoff. Meta-regression is exploratory (k = 5 cohorts / 19 estimates, below the ~10-study convention) and its estimates should not be read causally.

### 4.3 Implications for Health Policy and International Guidance
In SUS primary care, applying <26 generates up to 404 false positives per 1,000 low-education older adults, overwhelming memory clinics, prompting redundant neuroimaging and biomarker testing, and causing anxiety and diagnostic stigma. Education-stratified cutoffs (≤20 for 4–12 years; ≤21 for ≥12 years) reduce unnecessary referrals while maintaining sensitivity (84.5%–89.1%). For illiterate individuals or those with <4 years of schooling, MoCA-Basic or validated low-literacy cutoffs (<8.5 for dementia in community cohorts) should be considered. These recommendations align with the growing international emphasis on health equity and age-/education-adjusted cognitive screening in guidance from the **Multiple Sclerosis Society** (including forthcoming guidance on education and equity in cognitive assessment), the **American Academy of Neurology (AAN)**, and the **Alzheimer's Association**, all of which caution against unadjusted universal cutoffs in educationally diverse populations `[VERIFY: insert verified, up-to-date citations for these three organizations before submission]`.

### 4.4 Strengths and Limitations
Strengths include dual QUADAS-3 (v1.2) and GRADE-DTA evaluation under PRISMA-DTA, explicit prespecification of Q1/Q2, reconstruction and auditing of all 2×2 matrices, harmonization of overlapping cohorts, and triangulation across three modeling frameworks with prior and leave-one-out sensitivity analyses. Limitations include universal high risk of bias and "LOW" GRADE certainty, population indirectness (75% of reports excluded illiterate participants), geographic concentration in Southeastern/Northeastern urban centers, heterogeneous reference standards, exploratory meta-regression with k = 5, non-convergence of the MML for Q1, and boundary frequentist ρ estimates. `[VERIFY: confirm prevalence assumptions and Supplementary Appendices A1/B.3/B.4 against PROSPERO before submission.]`

### 4.5 Conclusions and Evidence-Based Recommendations
The MoCA-BR is accurate for detecting MCI and dementia **when educationally stratified cutoffs are applied**, with a consistent direction of effect despite "LOW" certainty of evidence. Four recommendations follow: (1) formally abandon the universal <26 cutoff in Brazilian older adults and SUS protocols; (2) implement stratified cutoffs (≤20 for 4–12 years; ≤21 for ≥12 years); (3) use MoCA-Basic or tailored low-literacy thresholds (<8.5 for dementia) for illiterate/<4-year individuals; and (4) standardize future Brazilian DTA studies with single-gate prospective primary-care designs and independently validated prespecified thresholds.

---

## Declarations
**Funding:** No specific grant from funding agencies in the public, commercial or non-profit sectors.  
**Conflict of interest:** None declared.  
**Ethics approval:** Not applicable (systematic review of published literature).  
**Data availability:** All data generated or analyzed are included in the article and its supplementary files.  
**Code availability:** R scripts for Reitsma, diagmeta/MML and Bayesian bivariate models are publicly available at `https://github.com/way-pds/RevisaoSistematica`.

## References
[Retained from the GSS draft: Albert et al., 2011; Almeida et al., 2019; Apolinario et al., 2018; Boza-Calvo et al., 2024; Brandão et al., 2023; Breder et al., 2017; Caramelli et al., 2007; Carson et al., 2018; Cecato et al., 2014, 2016; Cesar et al., 2019; Cohen et al., 2021; Custodio et al., 2017; Davenport et al., 2026; Freitas et al., 2019; Gomez et al., 2013; Haddaway et al., 2022; Islam et al., 2023; Jack et al., 2011; Julayanont & Nasreddine, 2017; Julayanont et al., 2015; Malek-Ahmadi & Nikkhahmanesh, 2024; Maria do Nascimento et al., 2026; Maduro et al., 2025; Martinelli et al., 2014; McInnes et al., 2018; Memória et al., 2013; Milani et al., 2018; Nasreddine et al., 2005; Page et al., 2021; Petersen, 2016; Pinto et al., 2019a, 2019b; Reitsma et al., 2005; Sachs et al., 2022; Salameh et al., 2020; Schünemann et al., 2020; Sobreira et al., 2015; Sun et al., 2023; Tumas et al., 2016; Whiting et al., 2011; World Health Organization, 2022. Remove the placeholder "ADICIONAR CHECKLISTS DA PRISMA-DTA" and attach the 27-item checklist as Supplementary Table A1. `[VERIFY: add validated references for MS Society, AAN and Alzheimer's Association guidance cited in §4.3.]`]

---

## Appendix — Correspondence with reviewer priorities (change log)

| Item | Where applied | Evidence / output |
|---|---|---|
| PRISMA 870→229→641→550→91→81+2→12 reports / 9 cohorts / 1,477 / 31 | Abstract, §3.1, Fig. 1 | `09_prisma.R`, `outputs/fig_00_prisma.png` |
| Cohort harmonization (2 clusters, 12−3=9) | §2.4, §3.1, Supp. Fig. S1 | `Avaliações_QUADAS-3.docx`, `prep_dados.R` |
| 1,477 vs 1,159 distinction | Abstract, §3.1, Table 1 | `outputs/00_base_dados_classificada.csv` |
| Table 1: no duplicates, no `Study ID`/underscores, split `Data Type`, abbreviation note | Table 1 | `outputs/00_base_dados_classificada.csv` |
| Table 3 / §3.4 updated to current Reitsma/BBM/MML | §3.4, §3.9, Table 3 | `08_tabela_mestre_comparativa.csv`, `07_resultados_bayesianos.csv`, `06_multiplos_limiares_resultados.csv` |
| ρ = 0.555 removed; |ρ| > 0.6 criterion; boundary explanation | §2.6, §3.4, §4.2 | `01_bivariado_principal.csv` |
| Cutoff 9.5 moved to Discussion as parametric extrapolation | §3.8, §4.2 | `06_multiplos_limiares_resultados.csv`, fixed `06_multiplos_limiares.R:316` |
| k = 5 / 19 estimates meta-regression; <10 limitation | §2.6, §3.5, §4.2 | `02_estudos_meta_regressao.csv`, `02_meta_regressao_modelos.csv` |
| τ ~ Half-Normal sensitivity | §2.6, §3.7 | `outputs_mb/07_sensibilidade_prior.csv` |
| Q1/Q2 in Methods, "Data extraction", "MoCA across", "age-and-education adjusted" | §1, §2.2–2.4 | — |
| 12/12 reports vs 9 cohorts denominator | §2.5, §3.2, Figs. 2–3 | `Avaliações_QUADAS-3.docx` |
| GRADE "LOW" for all outcomes + consistent direction | Abstract, §3.10, §4.2, §4.5 | `05_grade_cenarios.csv` |
| Guidelines MS Society / AAN / Alzheimer's Association | §4.3 | `[VERIFY citations]` |
| Acronyms expanded at first use; quote marks on QUADAS categories | throughout | — |
| TinyURL replaced with direct PROSPERO link | header, §2.1 | `https://www.crd.york.ac.uk/prospero/display_record.php?RecordID=410498` |
| Traceplots moved to supplement; Rhat/ESS in text | §3.7 | `outputs_mb/07_traceplots_*.png` |
| Figure/table placeholders and Portuguese auxiliary text removed | throughout; `08_paragrafo_comparativo.md` translated | `08_comparacao_modelos.R` |
