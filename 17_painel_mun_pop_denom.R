# =============================================================================
# 17_painel_mun_pop_denom.R
# Mulheres de 14 a 18 anos por município e ano (DATASUS)
# =============================================================================
#
# O que faz
#   Lê as estimativas populacionais do DATASUS por idade simples (um arquivo
#   por idade, mulheres, todos os municípios, 2012-2025) e soma nos mesmos
#   grupos de idade do 12_painel_rc_municipios.R. É o denominador das taxas
#   municipais do 18.
#
# Atenção ao código de município
#   O DATASUS usa 6 dígitos (sem o dígito verificador); o Registro Civil usa 7.
#   Os 6 primeiros dígitos identificam o município, então a conversão é feita
#   pela lista de códigos do próprio Registro Civil.
#
# Entradas  data/raw/datasus_populacao/ibge_cnv_popsv_14anos.csv ... 18anos.csv;
#           data/cache/rc_raw_cache.rds
# Saídas    data/cache/painel_mun_pop_denom.rds (cod_mun, ano, grupo_etario,
#           pop_estimada); outputs/paineis/painel_mun_pop_denom.csv
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Parâmetros ----

IDADES <- 14:18
PASTA_DATASUS <- here::here("data", "raw", "datasus_populacao")

GRUPOS_ETARIOS <- list(
  "14-15" = c(14L, 15L),
  "16-17" = c(16L, 17L),
  "17-18" = c(17L, 18L),
  "15-16" = c(15L, 16L),
  "17"    = 17L,
  "15"    = 15L,
  "16"    = 16L
)


# Leitura dos arquivos do DATASUS ----

# Lê o arquivo de uma idade e devolve: cod_mun6, nome_datasus, idade, ano,
# pop_feminina.
ler_datasus_idade <- function(idade) {
  arquivo <- file.path(PASTA_DATASUS, sprintf("ibge_cnv_popsv_%danos.csv", idade))
  if (!file.exists(arquivo)) stop("Arquivo não encontrado: ", arquivo)
  message(sprintf("  lendo %d anos...", idade))

  bruto <- read.csv2(arquivo, skip = 6, header = TRUE, fileEncoding = "latin1",
                     check.names = FALSE, stringsAsFactors = FALSE)
  # A primeira coluna é "Município"; renomeada pela posição porque o acento
  # pode não ser lido igual no Windows.
  names(bruto)[1] <- "municipio_raw"

  bruto |>
    # anos como texto antes de empilhar: linhas de rodapé deixam colunas mistas
    mutate(across(matches("^\\d{4}$"), as.character)) |>
    # só linhas que começam com o código de 6 dígitos (tira "Total" e rodapé)
    filter(grepl("^\\d{6}\\s", municipio_raw)) |>
    mutate(
      cod_mun6     = as.integer(substr(municipio_raw, 1, 6)),
      nome_datasus = trimws(substr(municipio_raw, 8, nchar(municipio_raw))),
      idade        = idade
    ) |>
    select(-municipio_raw) |>
    pivot_longer(matches("^\\d{4}$"), names_to = "ano", values_to = "pop_feminina") |>
    mutate(ano = as.integer(ano), pop_feminina = suppressWarnings(as.numeric(pop_feminina)))
}

pop_datasus <- map(IDADES, ler_datasus_idade) |> list_rbind()


# Soma por grupo de idade ----

# Soma as idades de um grupo por município (6 dígitos) e ano.
agregar_grupo <- function(idades, rotulo) {
  pop_datasus |>
    filter(idade %in% idades) |>
    group_by(cod_mun6, ano) |>
    summarise(pop_estimada = sum(pop_feminina, na.rm = TRUE), .groups = "drop") |>
    mutate(grupo_etario = rotulo)
}

pop_por_grupo <- imap(GRUPOS_ETARIOS, agregar_grupo) |> list_rbind()


# Código de 6 para 7 dígitos ----
# Alguns municípios têm dois códigos de 7 dígitos com o mesmo prefixo no
# Registro Civil; fica um por prefixo, para não duplicar a população.

arquivo_rc <- file.path(CACHE_DIR, "rc_raw_cache.rds")
if (!file.exists(arquivo_rc)) stop("rc_raw_cache.rds não encontrado. Rode 01_importacao.R primeiro.")

codigos_6_7 <- readRDS(arquivo_rc) |>
  distinct(cod_mun) |>
  mutate(cod_mun6 = as.integer(substr(as.character(cod_mun), 1, 6))) |>
  distinct(cod_mun6, .keep_all = TRUE)

painel_mun_pop_denom <- pop_por_grupo |>
  inner_join(codigos_6_7, by = "cod_mun6") |>
  select(cod_mun, ano, grupo_etario, pop_estimada) |>
  arrange(cod_mun, ano, grupo_etario)

sem_correspondencia <- pop_por_grupo |>
  anti_join(codigos_6_7, by = "cod_mun6") |>
  distinct(cod_mun6)
if (nrow(sem_correspondencia) > 0) {
  warning(nrow(sem_correspondencia), " códigos do DATASUS sem correspondência no Registro Civil, ex.: ",
          paste(head(sem_correspondencia$cod_mun6, 10), collapse = ", "))
}

message(sprintf("painel_mun_pop_denom: %d linhas, %d municípios, %d anos",
                nrow(painel_mun_pop_denom), n_distinct(painel_mun_pop_denom$cod_mun),
                n_distinct(painel_mun_pop_denom$ano)))


# Gravação ----

saveRDS(painel_mun_pop_denom, file.path(CACHE_DIR, "painel_mun_pop_denom.rds"), compress = "xz")
dir.create(file.path(OUT_DIR, "paineis"), showWarnings = FALSE, recursive = TRUE)
write.csv(painel_mun_pop_denom, file.path(OUT_DIR, "paineis", "painel_mun_pop_denom.csv"), row.names = FALSE)

message("17_painel_mun_pop_denom.R concluído.")
