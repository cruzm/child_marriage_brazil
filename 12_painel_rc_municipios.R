# =============================================================================
# 12_painel_rc_municipios.R
# Casamentos registrados por município, ano e grupo de idade da noiva
# =============================================================================
#
# O que faz
#   Agrega o Registro Civil em dois painéis:
#   - painel_mun_rc:     todos os municípios x ano x grupo de idade
#   - painel_capital_rc: só as 27 capitais (usado por scripts arquivados)
#   O painel municipal alimenta 18_painel_mun_taxas.R, cuja taxa entra como
#   intensidade "C" no Censo (censo_07).
#
# Entradas  data/cache/rc_raw_cache.rds (01_importacao + corrigir_cod_mun_rc)
# Saídas    data/cache/painel_mun_rc.rds, painel_capital_rc.rds;
#           outputs/paineis/painel_mun_rc.csv, painel_capital_rc.csv
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Dados ----

arquivo_rc <- file.path(CACHE_DIR, "rc_raw_cache.rds")
if (!file.exists(arquivo_rc)) {
  stop("rc_raw_cache.rds não encontrado. Rode 01_importacao.R primeiro.")
}
rc_raw <- readRDS(arquivo_rc)
message(sprintf("rc_raw: %d linhas, anos %d-%d, %d municípios",
                nrow(rc_raw), min(rc_raw$ano), max(rc_raw$ano), n_distinct(rc_raw$cod_mun)))


# Correção de código de 4 capitais ----
# Nas planilhas originais, Rio Branco, Belém, Boa Vista e Palmas aparecem com o
# código de um município homônimo de outra UF, em todos os anos. É o sinal de
# um PROCV por nome sem desempate por UF na montagem das planilhas.

correcoes_capitais <- tribble(
  ~nome_mun,         ~cod_mun_correto,
  "Rio Branco (AC)", 1200401L,
  "Belém (PA)",      1501402L,
  "Boa Vista (RR)",  1400100L,
  "Palmas (TO)",     1721000L
)

for (i in seq_len(nrow(correcoes_capitais))) {
  linhas <- rc_raw$nome_mun == correcoes_capitais$nome_mun[i]
  if (any(linhas)) {
    rc_raw$cod_mun[linhas] <- correcoes_capitais$cod_mun_correto[i]
    message(sprintf("  código corrigido: %s -> %d (%d linhas)",
                    correcoes_capitais$nome_mun[i], correcoes_capitais$cod_mun_correto[i], sum(linhas)))
  }
}


# Capitais ----
# O filtro das capitais usa o nome completo ("Campo Grande (MS)") e não o
# código, porque "Campo Grande (AL)" e "Campo Grande (RN)" aparecem com o
# código da capital do MS.

capitais <- tribble(
  ~cod_mun, ~capital_nome,    ~uf,
  1200401L, "Rio Branco",     "AC",
  2704302L, "Maceió",         "AL",
  1600303L, "Macapá",         "AP",
  1302603L, "Manaus",         "AM",
  2927408L, "Salvador",       "BA",
  2304400L, "Fortaleza",      "CE",
  5300108L, "Brasília",       "DF",
  3205309L, "Vitória",        "ES",
  5208707L, "Goiânia",        "GO",
  2111300L, "São Luís",       "MA",
  5103403L, "Cuiabá",         "MT",
  5002704L, "Campo Grande",   "MS",
  3106200L, "Belo Horizonte", "MG",
  1501402L, "Belém",          "PA",
  2507507L, "João Pessoa",    "PB",
  4106902L, "Curitiba",       "PR",
  2611606L, "Recife",         "PE",
  2211001L, "Teresina",       "PI",
  3304557L, "Rio de Janeiro", "RJ",
  2408102L, "Natal",          "RN",
  4314902L, "Porto Alegre",   "RS",
  1100205L, "Porto Velho",    "RO",
  1400100L, "Boa Vista",      "RR",
  4205407L, "Florianópolis",  "SC",
  3550308L, "São Paulo",      "SP",
  2800308L, "Aracaju",        "SE",
  1721000L, "Palmas",         "TO"
) |>
  mutate(nome_mun = paste0(capital_nome, " (", uf, ")"))
stopifnot(nrow(capitais) == 27L)

faltando <- setdiff(capitais$cod_mun, unique(as.numeric(rc_raw$cod_mun)))
if (length(faltando) > 0) {
  warning("Códigos de capital ausentes no Registro Civil: ", paste(faltando, collapse = ", "))
}


# Grupos de idade da noiva ----
# Um mesmo rótulo pode entrar em mais de um grupo (ex.: "17 anos" está em 16-17
# e em 17-18): cada grupo é agregado separadamente.

GRUPOS_ETARIOS <- list(
  "14-15" = c("Menos de 15 anos", "15 anos"),
  "16-17" = c("16 anos", "17 anos"),
  "17-18" = c("17 anos", "18 anos"),
  "15-16" = c("15 anos", "16 anos"),
  "17"    = "17 anos",
  "15"    = "15 anos",
  "16"    = "16 anos"
)

# Soma os casamentos das idades de um grupo por município e ano.
agregar_grupo <- function(idades, rotulo) {
  rc_raw |>
    filter(idade_m %in% idades) |>
    group_by(cod_mun, nome_mun, uf, regiao, ano) |>
    summarise(n_casamentos = sum(n_total_row, na.rm = TRUE), .groups = "drop") |>
    mutate(grupo_etario = rotulo)
}


# Painéis ----

painel_mun_rc <- imap(GRUPOS_ETARIOS, agregar_grupo) |>
  list_rbind() |>
  mutate(taxa_10k = NA_real_) |>  # a taxa é calculada no 18, com a população
  relocate(cod_mun, nome_mun, uf, regiao, ano, grupo_etario, n_casamentos, taxa_10k) |>
  arrange(cod_mun, ano, grupo_etario)

painel_capital_rc <- painel_mun_rc |>
  inner_join(select(capitais, nome_mun, capital_nome), by = "nome_mun") |>
  relocate(cod_mun, capital_nome, uf, regiao, ano, grupo_etario, n_casamentos, taxa_10k) |>
  arrange(uf, ano, grupo_etario)

# Cada capital deve ter uma linha por ano e grupo; mais de uma indica colisão de código.
duplicadas <- count(painel_capital_rc, capital_nome, ano, grupo_etario) |> filter(n > 1)
if (nrow(duplicadas) > 0) {
  warning("Capitais com linhas duplicadas: ", paste(unique(duplicadas$capital_nome), collapse = ", "))
}
if (n_distinct(painel_capital_rc$cod_mun) != 27L) {
  warning("painel_capital_rc tem ", n_distinct(painel_capital_rc$cod_mun), " capitais em vez de 27.")
}

message(sprintf("painel_mun_rc: %d linhas, %d municípios; painel_capital_rc: %d linhas",
                nrow(painel_mun_rc), n_distinct(painel_mun_rc$cod_mun), nrow(painel_capital_rc)))


# Gravação ----

saveRDS(painel_mun_rc,     file.path(CACHE_DIR, "painel_mun_rc.rds"),     compress = "xz")
saveRDS(painel_capital_rc, file.path(CACHE_DIR, "painel_capital_rc.rds"), compress = "xz")

dir.create(file.path(OUT_DIR, "paineis"), showWarnings = FALSE, recursive = TRUE)
write.csv(painel_mun_rc,     file.path(OUT_DIR, "paineis", "painel_mun_rc.csv"),     row.names = FALSE)
write.csv(painel_capital_rc, file.path(OUT_DIR, "paineis", "painel_capital_rc.csv"), row.names = FALSE)

message("12_painel_rc_municipios.R concluído.")
