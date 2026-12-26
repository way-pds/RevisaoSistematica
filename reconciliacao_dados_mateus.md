# Reconciliação de dados — Revisor Mateus Kist Ibiapino

**Data:** 2026-12-26
**Status:** ⛔ **PENDENTE — acesso ao Google Drive bloqueado**
**Responsável:** equipe da revisão (via OpenCode)

---

## 1. Tentativa de acesso ao Drive (Etapa 1)

### Link testado (versão atualizada fornecida)
```
https://drive.google.com/drive/folders/1DCUUuRO1zqsFHf2ajIAxw9mqioS57ZWK
```
> Nota: este link difere do fornecido anteriormente em 1 caractere
> (`...FHf2ajIAxw9...` vs `...FHf2ajlAxw9...` — "I" maiúsculo vs "l" minúsculo).

### Resultados dos testes (2026-12-26)

| # | Método | URL / endpoint | Status HTTP | Mensagem exata |
|---|---|---|---|---|
| 1 | HTTP GET (redirect trace) | `drive.google.com/drive/folders/1DCUUuRO1zqsFHf2ajIAxw9mqioS57ZWK` | **302** | `Location: https://accounts.google.com/ServiceLogin?service=wise&...continue=https://drive.google.com/drive/folders/1DCUU...` |
| 2 | HTTP GET (auto-redirect) | idem | **200** (final) | URL final: `accounts.google.com/v3/signin/identifier?...`; `<title>Google Drive: Sign-in</title>` |
| 3 | Google Drive API v3 (sem chave) | `googleapis.com/drive/v3/files?q=folderId='...'` | **403** | `{"error":{"code":403,"message":"Permission denied on the service.","reason":"forbidden","status":"PERMISSION_DENIED"}}` |
| 4 | Download direto (`?usp=sharing`) | `drive.google.com/drive/folders/...?usp=sharing` | **400** | `Solicitação Incorreta` (Bad Request) |
| 5 | `gdown` / `rclone` | — | **não executado** | Python/pip e rclone ausentes neste ambiente; métodos 1–4 já são conclusivos |
| 6 | Página via browser (rodada anterior) | `drive.google.com/drive/folders/1DCUUuRO1zqsFHf2ajlAxw9mqioS57ZWK` (link antigo) | **404** | `Error 404 (Introuvable)` |

### Conclusão da Etapa 1
**A pasta continua privada (ou o link está incorreto).** O link atualizado não retorna mais 404 — ele é um recurso válido —, mas exige autenticação Google (parede de login). Não há credenciais do Google configuradas neste ambiente e nenhum cliente (`gdrive`, `rclone`, `gsutil`, Google Drive File Stream) está instalado.

**Acesso negado / requer login → parar aqui, conforme instrução da Etapa 1.2.**

### Materiais que permanecem bloqueados
1. `Plano de Análise`
2. `extracted_outcome_data_filled` (planilha com aba `decision_log`)
3. `cutoffDTA.qmd`
4. Cópia da `Tabela_2x2_Meta_Analise_MoCA_BR` (pasta "checagem")

**Como desbloquear (opções):**
- (A) Tornar a pasta "Qualquer pessoa com o link" e reaviso;
- (B) Baixar os 4 arquivos manualmente e colocar em `revisor_mateus/`;
- (C) Enviar os arquivos por e-mail/anexo;
- (D) Fornecer credenciais/Service Account do Google Drive.

---

## 2. Itens que aguardam a reconciliação (6 marcadores no manuscrito v2)

Os marcadores `[PENDENTE-MATEUS]` em `Artigo_RevisaoSistematica_MoCA_2026_v2.md`:

| # | Local | O que aguarda | Dado necessário do Drive |
|---|---|---|---|
| 1 | §2.4 (Estimate selection) | Redistribuição de thresholds: Reitsma com **1 estimativa pareada por estudo** (hoje mistura Memória 2013 corte 25+26; Maduro 2025 <26 + estratificados); MML só com cortes da **amostra total**; BBM na mesma estrutura | `extracted_outcome_data_filled` (qual estimativa é a primária por estudo) |
| 2 | Tabela 1 — Maduro 2025 | Valor autoritativo: GSS 90,2% vs CSV 89,7% (acurácia 62,2%, κ −0,053) | `decision_log` |
| 3 | Tabela 1 — Brandão 2023 | Confirmar que o 2×2 usa `≤22` (inclui escore 22 como positivo), não `<22` | planilha "checagem" / `cutoffDTA.qmd` |
| 4 | §3.4 (MCI, k=8) | k e todas as estimativas-resumo mudam após regra 1-por-estudo (hoje Memória ×2, Maduro ×1+estratificados) | `extracted_outcome_data_filled` |
| 5 | §3.5 (Educação) | Estratos escolares (Maduro 2025, Pinto 2019a/b, César 2019) separados como **análises distintas**; meta-regressão k=5/19 recalculada | `Plano de Análise` (regra de separação) |
| 6 | §3.8 (MML) | MML hoje ingere cortes estratificados como se fossem da mesma amostra → provável mudança de convergência e cutoff ótimo | `extracted_outcome_data_filled` + `cutoffDTA.qmd` |

---

## 3. Bloqueios correlatos verificados nesta rodada

### 3.1 Repositório GitHub
- **`way-pds/RevisaoSistematica` é PÚBLICO** (`private: false`, `visibility: public`, API GitHub em 2026-12-26).
- ⚠️ **Alerta:** o manuscrito e os dados do estudo estão visíveis publicamente. **Nenhuma alteração de visibilidade foi feita** — aguarda confirmação da Stephanie (tornar privado ou manter).
- Branch `revisao-mateus-dez2026` publicada (remote `6983e3c`).

### 3.2 PROSPERO `CRD420261410498` — prevalências 20% / 10%
- **Não foi possível verificar** o registro por nenhum canal público:
  - `display_record.php?RecordID=410498` → retorna apenas o shell da SPA (`<title>PROSPERO</title>`, 1.350 bytes, JS-rendered);
  - API interna `PROSPERO/api/record/view/?code=CRD420261410498` → `{"status":"error","message":"Could not get this record"}` — **porém o mesmo erro ocorre para registros publicados de controle** (CRD42021246053, CRD42023454655, CRD42011001066), logo o endpoint exige sessão autenticada → **resultado inconclusivo**;
  - Índice público de busca (`PROSPERO/api/search`, 10.000 de 20.707 registros, anos 2011–2025): `CRD420261410498` **não encontrado**; nenhum registro `CRD42026*` presente na janela retornada;
  - Busca web exata `"CRD420261410498"` → **sem resultados**.
- **Conclusão:** não confirmável publicamente. As prevalências de 20% (MCI) e 10% (demência) permanecem como **suposição hipotética** no manuscrito, com marcação `[VERIFY]` e análise de sensibilidade 10–30% / 5–20% já presente (`outputs/05_sensibilidade_prevalencia.csv`).

### 3.3 Suplementos
- A1 (checklist PRISMA-DTA 27 itens), B.3 (strings de busca), B.4: **ausentes** do repositório — permanecem `[VERIFY]`.

---

## 4. Próximos passos (assim que o Drive liberar)

1. Ler os 4 arquivos → comparar com `Tabela_2x2_Meta_Analise_MoCA_BR.xlsx` → completar esta reconciliação (divergências N, TP/FP/FN/TN, cutoff, `<` vs `≤`, escolaridade, `decision_log`).
2. Corrigir distribuição de thresholds (`prep_dados.R` + scripts 01/06/07).
3. Reexecutar `00_run_all.R` → gravar `reconciliacao_resultados.md`.
4. Gerar manuscrito **v3** removendo os marcadores resolvidos.
5. Commit + push na branch `revisao-mateus-dez2026`.
