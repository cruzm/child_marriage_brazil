# =============================================================================
# censo_01_uniao.R
# União formal e informal entre meninas no Censo 2022 (microdados de acesso restrito)
# =============================================================================
#
# Lê os CSVs de pessoas por UF, um de cada vez e só com as colunas necessárias.
#
# Variáveis
#   P0111 peso; P0160 sexo; P0181 idade;
#   P0280 convivência (1 vive, 2 já viveu, 3 nunca);
#   P0290 natureza (1 civil e religioso, 2 só civil, 3 só religioso, 4 consensual).
#   em_uniao: P0280 == 1. Formal: natureza 1-3. Informal: natureza 4.
#
# Entradas  CSVs do Censo 2022 em CENSO2022_DIR (definido no .Renviron)
# Saídas    data/cache/censo_uniao_cache.rds; outputs/tab_censo_uniao_formal_vs_qualquer.csv,
#           tab_censo_tipo_uniao.csv
# =============================================================================

source(here::here("scripts", "00_setup.R"))
library(data.table)

CENSO_DIR <- CENSO2022_DIR

UFS <- c(11,12,13,14,15,16,17,21,22,23,24,25,26,27,28,29,
        31,32,33,35,41,42,43,50,51,52,53)

if (!dir.exists(CENSO_DIR))
  stop(sprintf(
    "CENSO2022_DIR não encontrado: %s\nBaixe os microdados do Censo 2022 (acesso controlado) e coloque nessa pasta, ou defina CENSO2022_DIR no seu .Renviron apontando para onde eles estão.",
    CENSO_DIR
  ))

CACHE_CENSO <- file.path(CACHE_DIR, "censo_uniao_cache.rds")

COLS_NEEDED <- c("P0020", "P0111", "P0160", "P0181", "P0280", "P0290")

ler_censo_uf <- function(uf) {
  fp <- file.path(CENSO_DIR, as.character(uf), sprintf("Pessoas_%d_controlado.csv", uf))
  if (!file.exists(fp)) {
    warning(sprintf("Arquivo não encontrado para UF %d: %s", uf, fp))
    return(NULL)
  }
  message(sprintf("  UF %d: lendo...", uf))
  dt <- tryCatch(
    fread(fp, sep = ";", select = COLS_NEEDED, encoding = "UTF-8",
         colClasses = "character", na.strings = c("", "NA")),
    error = function(e) { warning(sprintf("  UF %d falhou: %s", uf, e$message)); NULL }
  )
  if (is.null(dt)) return(NULL)

  dt <- dt |>
    as_tibble() |>
    mutate(
      uf_arquivo = uf,
      peso       = suppressWarnings(as.numeric(P0111)),
      sexo       = suppressWarnings(as.integer(P0160)),
      idade      = suppressWarnings(as.integer(P0181)),
      conviv     = suppressWarnings(as.integer(P0280)),
      natureza   = suppressWarnings(as.integer(P0290))
    ) |>
    filter(sexo == 2L, !is.na(peso), !is.na(idade), idade >= 10L, idade <= 19L) |>
    mutate(
      em_uniao       = as.integer(conviv == 1L),
      uniao_formal   = as.integer(em_uniao == 1L & natureza %in% c(1L, 2L, 3L)),
      uniao_informal = as.integer(em_uniao == 1L & natureza == 4L)
    ) |>
    select(uf_arquivo, peso, idade, em_uniao, uniao_formal, uniao_informal, natureza)

  message(sprintf("  UF %d: %d meninas 10-19 anos.", uf, nrow(dt)))
  dt
}

if (file.exists(CACHE_CENSO)) {
  message("Carregando cache consolidado do Censo...")
  censo_uniao <- readRDS(CACHE_CENSO)
} else {
  message("Lendo Censo 2022 por UF (pode demorar -- arquivos grandes)...")
  lista <- purrr::map(UFS, ler_censo_uf)
  censo_uniao <- bind_rows(Filter(Negate(is.null), lista))
  saveRDS(censo_uniao, CACHE_CENSO, compress = "xz")
  message(sprintf("Cache salvo: %d linhas (meninas 10-19, todas as UFs).", nrow(censo_uniao)))
}

message(sprintf("\ncenso_uniao: %d linhas | UFs: %d",
                nrow(censo_uniao), n_distinct(censo_uniao$uf_arquivo)))

# Tabela A: prevalência de união por idade (13-18), formal vs qualquer ----
message("\n== A: Prevalência de união por idade, 13-18 anos ==\n")

censo_ado <- censo_uniao |> filter(idade >= 13L, idade <= 18L)

tab_A <- censo_ado |>
  group_by(idade) |>
  summarise(
    N_obs           = n(),
    pct_formal      = weighted.mean(uniao_formal,   peso, na.rm = TRUE) * 100,
    pct_qualquer    = weighted.mean(em_uniao,        peso, na.rm = TRUE) * 100,
    pct_informal    = weighted.mean(uniao_informal,  peso, na.rm = TRUE) * 100,
    dif_pct         = pct_qualquer - pct_formal,   # "bolo informal"
    .groups = "drop"
  )

message("Tabela A -- Censo 2022, meninas 13-18:")
print(tab_A)

write.csv(tab_A, file.path(OUT_DIR, "tab_censo_uniao_formal_vs_qualquer.csv"), row.names = FALSE)
message("  tab_censo_uniao_formal_vs_qualquer.csv salvo.")

# Tabela B: composição do tipo de união (entre quem está em união) ----
message("\n== B: Composição do tipo de união, entre quem está em união (13-18) ==\n")

tab_B <- censo_ado |>
  filter(em_uniao == 1L, natureza %in% 1:4) |>
  mutate(tipo = case_when(
    natureza %in% c(1L, 2L, 3L) ~ "Casamento (civil e/ou religioso)",
    natureza == 4L              ~ "União consensual (informal)"
  )) |>
  group_by(idade, tipo) |>
  summarise(peso_total = sum(peso, na.rm = TRUE), N_obs = n(), .groups = "drop") |>
  group_by(idade) |>
  mutate(pct = peso_total / sum(peso_total) * 100) |>
  ungroup()

message("Tabela B -- composição por idade:")
print(tab_B)

write.csv(tab_B, file.path(OUT_DIR, "tab_censo_tipo_uniao.csv"), row.names = FALSE)
message("  tab_censo_tipo_uniao.csv salvo.")

# Tabela C: resumo geral (13-18) ----
message("\n== C: Resumo geral, meninas 13-18 ==\n")

tab_C <- censo_ado |>
  summarise(
    N_obs        = n(),
    pct_formal   = weighted.mean(uniao_formal,   peso, na.rm = TRUE) * 100,
    pct_qualquer = weighted.mean(em_uniao,        peso, na.rm = TRUE) * 100,
    pct_informal = weighted.mean(uniao_informal,  peso, na.rm = TRUE) * 100
  )
print(tab_C)

message("\ncenso_01_uniao.R concluído.")
message(sprintf("Arquivos gerados em: %s", OUT_DIR))
