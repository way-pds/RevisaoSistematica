# Padronização de cutoffs: `<` vs `≤` (MoCA discreto, 0–30)

Data: 2026-12-26
Fonte: `analises_R/outputs/00_base_dados_classificada.csv` (31 estimativas)

## Regra de equivalência (MoCA com escores inteiros)

| Notação na fonte | Interpretação | Equivalente em inteiro |
|---|---|---|
| `< k` (k inteiro) | positivo se escore < k | `≤ (k−1)` |
| `< k.5` (meio-ponto) | positivo se escore < k.5 | `≤ k` (nenhum escore inteiro == k.5) |
| `≤ k` (k inteiro) | positivo se escore ≤ k | `≤ k` |
| `= k` | positivo se escore == k | corte exato (raro) |

**Atenção:** `≤ 22` ≠ `< 22` em 1 ponto de escore (o caso com escore 22 entra como positivo em `≤ 22` e como negativo em `< 22`).

## Casos confirmados na base

### cutoffs com `<` estrito (26 estimativas)
- `< 8.5`, `< 15.0`, `< 15.5`, `< 16.5`, `< 17.50`, `< 18.0`, `< 19.0`, `< 19.5`,
  `< 20.0`, `< 21.0`, `< 21.5`, `< 22.0`, `< 22.50`, `< 23.0`, `< 24.0`,
  `< 25.0`, `< 26.0`

Estudos: Almeida2019, Breder2017, Cesar2019, Maduro2025, Martinelli2014,
Memoria2013, Pinto2019a, Sobreira2015.

### cutoffs com `≤` (4 estimativas) — Brandão 2023
- `<= 20.0`, `<= 21.0`, `<= 22.0`, `<= 23.0`

**Brandão 2023 é o único estudo que usa `≤` explícito.** Seu cutoff principal
(Youden) é `≤ 22.0` ≡ `≤ 22` ≡ positivo se escore ≤ 22 (não `< 22`).

### cutoff exato (1 estimativa)
- `=21 (=12y) / =20 (4-12y)` — Cesar2019 estratificado por escolaridade
  (corte exato, não desigualdade).

## Impacto potencial no 2×2

| Estudo | cutoff fonte | Se mal interpretado como | Erro no 2×2 |
|---|---|---|---|
| Brandão 2023 | `≤ 22.0` | `< 22.0` | perde TP/FP com escore == 22 |
| Brandão 2023 | `≤ 20.0` | `< 20.0` | perde casos com escore == 20 |
| Brandão 2023 | `≤ 21.0` | `< 21.0` | perde casos com escore == 21 |
| Brandão 2023 | `≤ 23.0` | `< 23.0` | perde casos com escore == 23 |
| Cesar2019 | `< 22.50` | `≤ 22` | correto (equivalente) |
| Cesar2019 | `< 15.5` etc. | `≤ 15` etc. | correto (equivalente) |

## Status na pipeline atual

- `prep_dados.R` classifica `Fixo <26` reconhecendo `<26`, `≤26` e `<=26`
  (linha 157) — correto para o corte fixo.
- Os 2×2 foram extraídos/ reconstruídos conforme a notação original de cada
  estudo. **A base atual preserva `<` e `≤` como reportados.**
- Pendente (depende da reconciliação com `extracted_outcome_data_filled` do
  Mateus): confirmar se os 2×2 de Brandão 2023 foram montados com `≤ 22`
  (incluindo escore 22) e não com `< 22`.

## Ação recomendada

1. Conferir no `decision_log` / planilha do Mateus se Brandão 2023 usa `≤ 22`.
2. Se confirmado, manter `≤` na base e registrar em nota na Tabela 1.
3. Não converter `<` para `≤` globalmente: para k inteiro, `< k` ≡ `≤ (k−1)`,
   mas a mudança de notação na tabela confunde leitores. Manter a notação
   original e documentar a equivalência acima.
