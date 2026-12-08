# Scripts

Scripts do relatório de resultados (`draft/overleaf/resultados/main.tex`). Todos
carregam `00_setup.R`, usam caminhos relativos à raiz do projeto (`here::here`)
e gravam tabelas (`.csv`) e figuras (`.pdf`/`.png`) em `outputs/`.

Os scripts de desenhos anteriores (DiD por capital e município, diff-in-disc na
PNADC, DDD 13-18 etc.) estão em `_archive/`, com a lista do que foi movido em
`_archive/movidos_2026-12-05.txt`. Nenhum script ativo depende deles.

## Como rodar

1. Abra `Pesquisa_Casamento_infantil.Rproj`. O `.Rprofile` ativa o `renv`; na
   primeira vez numa máquina nova, rode `renv::restore()`.
2. Para o Censo 2022 (acesso restrito), defina no `.Renviron` da raiz:
   `CENSO2022_DIR=D:/caminho/para/os/csvs` e reinicie o R.
3. Rode `scripts/run_all.R`. Por padrão ele roda só as etapas do tipo `cache`
   (leem `data/cache` e `outputs/`). Para refazer do bruto, acrescente
   `"download"` e `"microdados"` em `TIPOS`. Um script só:
   `Sys.setenv(RUN_APENAS = "rc_02_tendencia_bootstrap"); source("scripts/run_all.R")`.
4. O tempo e o status de cada etapa ficam em `outputs/run_all_log.csv`.

As figuras usadas no relatório são copiadas à mão de `outputs/` para
`draft/overleaf/resultados/figures/`.

## Ordem e dependências

Tipos: **download** (API/FTP), **microdados** (Censo 2022 ou `.dbc` do SINASC),
**cache** (só arquivos já gerados), **manual** (exige revisão).

### Comuns

| Script | O que faz |
|---|---|
| `00_setup.R` | Pacotes, caminhos (`RAW_DIR`, `RC_DIR`, `POP_DIR`, `OUT_DIR`, `CACHE_DIR`, `CENSO2022_DIR`), helpers |
| `util_microrregiao.R` | Município → microrregião (`data/cache/mapa_municipio_microrregiao_ibge.csv`; API do IBGE só se faltar) |
| `util_rc.R` | `carregar_rc()` e `pop_feminina()` (projeções IBGE 2024) |
| `util_intensidade_uf.R` | Intensidade do Censo 2000 por UF (usado por `censo_11b`, `censo_28`, `censo_30`) |
| `util_sinasc.R` | Data da lei e corte, leitura das mães perto dos 16, idade pelo calendário, RD local (`rdrobust`), Wald dos degraus anuais, wild bootstrap da regressão de Grembi |
| `util_censo.R` | Leitura do parquet de 2000, células microrregião x idade x ano, ajuste LPM/Poisson, contrastes pré/pós/excesso, marcações das figuras por idade |
| `util_figuras.R` | `tema_artigo()` e `salvar_figura()` (PDF + PNG, cópia para o Overleaf); carregado pelo `00_setup.R` |
| `util_inferencia.R` | Pesos de Webb, efeito mínimo detectável, bootstrap de escore para Poisson |
| `conferir_saidas.R` | Compara as tabelas de `outputs/` com uma cópia anterior (tolerância numérica) |
| `run_all.R` | Roda tudo na ordem abaixo |

O padrão de escrita dos scripts está em [GUIA_DE_ESTILO.md](GUIA_DE_ESTILO.md).

### Importação

| Script | Tipo | Lê | Grava |
|---|---|---|---|
| `01_importacao.R` | download | `data/raw/registro_civil/RCIVIL_*.xlsx`; PNADC pela API | `rc_raw_cache.rds`, `pnadc_anual_cache.rds` (não refaz caches que já existem) |
| `diagnostico_cod_mun_datasus.R` | manual | `rc_raw_cache.rds`, `data/raw/datasus_populacao/` | `data/manual/colisoes_cod_mun_confirmadas.csv` só se ainda não existe; senão `data/cache/colisoes_cod_mun_candidatas.csv` para comparar |
| `corrigir_cod_mun_rc.R` | download | `rc_raw_cache.rds`, `data/manual/colisoes_cod_mun_confirmadas.csv` | sobrescreve `rc_raw_cache.rds` (backup em `rc_raw_cache_original.rds`). Rodar sempre depois do `01` |
| `sinasc_00_download.R` | download | FTP do DATASUS | `data/raw/sinasc/definitivo/*.dbc`, `inventario.csv` |

### Registro Civil

| Script | Lê | Grava |
|---|---|---|
| `12_painel_rc_municipios.R` | `rc_raw_cache.rds` | `painel_mun_rc.rds` |
| `17_painel_mun_pop_denom.R` | `data/raw/datasus_populacao/` | `painel_mun_pop_denom.rds` |
| `18_painel_mun_taxas.R` | `12`, `17` | `painel_mun_taxas.rds` (intensidade C do Censo) |
| `rc_00_descritivas.R` | `rc_raw_cache.rds`, `data/raw/ibge_populacao/`, `data/raw/geo/` | `tab_rc00_*`, `fig_rc_*` |
| `rc_01_primeiro_estagio.R` | `rc_raw_cache.rds` | `tab_rc01_*`, `fig_rc_first_stage`, `fig_rc_placebo`, `fig_rc_dose` |
| `rc_02_tendencia_bootstrap.R` | `util_rc.R` | `tab_rc02_*`, `fig_rc_trend_proj` |

### SINASC

| Script | Tipo | Lê | Grava |
|---|---|---|---|
| `sinasc_01_qualidade.R` | microdados | `data/raw/sinasc/definitivo/` | `sinasc_maes_10a24.rds` (1 GB), `tab_sn01_*`, `fig_sinasc_marital_monthly`, `fig_sinasc_missing_uf` |
| `sinasc_02_diff_disc.R` | cache | cache de mães | `tab_sn02_*`, `fig_sinasc_rd_bins` |
| `sinasc_04_didc_picchetti.R` | cache | cache de mães | `tab_sn04_*`, `fig_sinasc_didc_years` |
| `sinasc_05_proporcional.R` | cache | cache de mães, `tab_sn04_*` | `tab_sn05_*`, `fig_sinasc_prop_bins` |
| `sinasc_07_inferencia.R` | cache (lento) | cache de mães | `tab_sn07_*` |
| `sinasc_08_tendencia_pre.R` | cache | `tab_sn07_anos` | `tab_sn08_*`, `fig_sinasc_trend_proj` |
| `sinasc_09_heterogeneidade.R` | cache (lento) | cache de mães, `util_rc.R` | `tab_sn09_*` |

### Censo

`censo_07` roda três vezes: 13-30 (padrão), 13-22 e 13-18
(`CENSO07_IDADE_MIN`/`CENSO07_IDADE_MAX`). O Censo 2000 e as amostras de 2010
vêm do pacote `censobr`, que guarda os parquets no cache dele.

| Script | Tipo | Lê | Grava |
|---|---|---|---|
| `censo_01_uniao.R` | microdados | Censo 2022 | `censo_uniao_cache.rds`, `tab_censo_uniao_formal_vs_qualquer`, `tab_censo_tipo_uniao` |
| `censo_07_ddd_prep.R` | microdados | Censo 2022, 2010 e 2000 (`censobr`), `painel_mun_taxas.rds` | `censo_ddd_painel_individual{,_13a22,_13a30}.rds` |
| `censo_23_intensidade_micro.R` | cache | Censo 2000 | `censo_intensidade_micro_2000.rds`, `tab_intensidade_micro_*` |
| `censo_13_descritivas_intensidade.R` | cache | painel 13-18 | `tab_desc_*` |
| `censo_18_descritivas_idade.R` | cache | painel 13-22 | `tab_desc18_*`, `fig_census_age_intensity_change` |
| `censo_25_pretendencia_le.R` | cache | painel 13-30, `23` | `censo_ddd_2000_individual_cache_13a30.rds`, `tab_pt25_*`, `fig_le_pretrend` |
| `censo_21b_formal_informal_13a30.R` | cache | painel 13-30, `23` | `tab_ft21_*`, `fig_census_type_*` |
| `censo_24_event_study_le.R` | cache | painel 13-30, `23` | `tab_es24_*`, `fig_le_event_study_controls` |
| `censo_26_did_idade_micro.R` | cache | painel 13-30, `25` | `tab_did26_*`, `fig_did_age_micro` |
| `censo_28_modelo_uf.R` | cache | `25`, `23` | `tab_cu28_*` |
| `censo_29_mudanca_nacional_uf.R` | cache | `25`, `28` | `tab_cu29_*`, `fig_census_uf_relative` |
| `censo_30_controles_2010.R` | cache | `25`, `23` | `tab_ct30_*` |
| `censo_31_civil_religioso.R` | cache | painel 13-30 | `censo_cu31_celulas.rds`, `tab_cu31_*`, `fig_census_civil_age` |
| `censo_32_civil_coorte.R` | cache | `31` | `tab_cu32_*`, `fig_census_civil_cohort` |
| `censo_35_robustez_intensidade.R` | cache (lento) | painel 13-30, `23` | `tab_ce35_*` |
| `censo_27_descritivas_13a30.R` | cache | tabelas do `13`, `21b`, `25`, `28` | `tab_census_uf_change`, `fig_census_prevalence_age` |

### PNADC

| Script | Lê | Grava |
|---|---|---|
| `pnadc_01_coorte_ano.R` | `pnadc_anual_cache.rds` | `tab_pn01_*` |
| `pnadc_04_descritivas.R` | `pnadc_anual_cache.rds` na 1ª vez (usa ~7,8 GB de RAM), depois `pnadc_uniao_slim.rds` | `tab_pn04_*`, `fig_pnadc_prev_ci` |
| `censo_11b_razao_pnadc_censo_uf.R` | PNADC, painel 13-30, `25`, `23` | `tab_cp11b_*` |

### PNS

| Script | Lê | Grava |
|---|---|---|
| `pns_03_uniao.R` | PNS pela API, só se o cache não existir | `pns_uniao_cache.rds`, `outputs/pub2/tab_pns_uniao_legal_vs_qualquer_2019.csv` |
| `pns_04_inicio_uniao.R` | `pns_uniao_cache.rds`, `tab_cu28_intensidade` | `tab_pns04_*` |
| `pns_05_descritivas.R` | `pns_uniao_cache.rds` | `tab_pns05_*`, `fig_pns_cohort_lifetable`, `fig_pns_sdg` |

### Entre fontes (só leem tabelas salvas)

| Script | Lê | Grava |
|---|---|---|
| `desc_00_sintese.R` | `rc_raw_cache.rds`, projeções, `tab_pn01_prevalencia` | `tab_desc00_sintese`, `fig_synthesis_index` |
| `desc_01_limite_dose.R` | `tab_cu31_idade`, `tab_rc00_contagens`, `tab_pns04_taxa`, `tab_pn04_mudanca` | `tab_desc01_*` |
| `desc_02_equivalencia.R` | `tab_sn05_razao`, `tab_sn07_picchetti`, `tab_sn08_tendencia`, `tab_rc02_*` | `tab_desc02_equivalencia` |

## Variáveis de ambiente

- `CENSO2022_DIR`: pasta dos microdados do Censo 2022 (obrigatória para as etapas de microdados do Censo).
- `OUT_DIR`: muda a pasta de saída (padrão `outputs/`); útil para testes.
- `RUN_APENAS`: lista de scripts, separados por vírgula, para o `run_all.R`.
- Vários scripts aceitam variáveis próprias (`SINASC07_B`, `RC02_B`, `CENSO35_PAINEL` etc.) para rodar em dados sintéticos ou com menos réplicas; estão no cabeçalho de cada um.

## Avisos

- `diagnostico_cod_mun_datasus.R` exige revisão manual antes de gerar `data/manual/colisoes_cod_mun_confirmadas.csv`; o arquivo atual já está revisado.
- `rddensity` não está instalado; `sinasc_07` usa então um teste de densidade com Poisson.
- Os microdados do Censo 2022 e todos os derivados em `data/cache/` não podem sair desta máquina (nem para nuvem nem para o git).
