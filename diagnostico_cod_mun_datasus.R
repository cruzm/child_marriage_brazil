# =============================================================================
# diagnostico_cod_mun_datasus.R
# =============================================================================
# Usa os arquivos de população do DATASUS (código+nome oficiais, fonte IBGE/
# RIPSA) como referência para diagnosticar a origem do problema de cod_mun
# em rc_raw (a mesma colisão de homônimos já detectada em
# diagnostico_cod_mun_rc.R, mas agora com uma fonte externa e confiável pra
# comparar).
#
# Lógica:
#   1. Pega (cod_mun6, nome) de UM arquivo do DATASUS -- serve de referência
#      "verdadeira" pra todos os municípios do Brasil.
#   2. Pega (cod_mun, nome_mun, uf) distintos de rc_raw.
#   3. Para cada par de rc_raw, junta por cod_mun6 (6 primeiros dígitos) e
#      compara o nome (normalizado: maiúsculo, sem acento) contra o nome do
#      DATASUS naquele MESMO código.
#   4. Onde o nome não bate, busca no DATASUS qual é o código correto pra
#      aquele nome+UF -- revela se é uma colisão de homônimo (o código de
#      rc_raw pertence a outra cidade) ou outra coisa (grafia divergente).
#
# Não corrige nada -- só diagnostica e mostra a origem provável do erro.
#
# Entradas  data/cache/rc_raw_cache.rds (01_importacao); data/raw/datasus_populacao/
# Saídas    data/cache/diagnostico_cod_mun_datasus.rds;
#           data/manual/colisoes_cod_mun_confirmadas.csv só se ainda não existe
#           (senão, data/cache/colisoes_cod_mun_candidatas.csv)
# =============================================================================

source(here::here("scripts", "00_setup.R"))

normalizar <- function(x) {
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x <- toupper(x)
  x <- trimws(gsub("\\s+", " ", x))
  x
}

# =============================================================================
# 1) REFERÊNCIA DATASUS (cod_mun6, nome, uf derivada do prefixo do código)
# =============================================================================
message("Lendo referência do DATASUS (arquivo de 14 anos)...")
fp_ref <- here::here("data", "raw", "datasus_populacao", "ibge_cnv_popsv_14anos.csv")
if (!file.exists(fp_ref)) stop("Arquivo ibge_cnv_popsv_14anos.csv não encontrado em data/raw/datasus_populacao/.")

raw_ref <- read.csv2(fp_ref, skip = 6, header = TRUE, fileEncoding = "latin1",
                     check.names = FALSE, stringsAsFactors = FALSE)
names(raw_ref)[1] <- "municipio_raw"

pop_ref <- raw_ref |>
  filter(grepl("^\\d{6}\\s", municipio_raw)) |>
  transmute(
    cod_mun6 = as.integer(substr(municipio_raw, 1, 6)),
    nome_datasus = trimws(substr(municipio_raw, 8, nchar(municipio_raw)))
  ) |>
  distinct(cod_mun6, .keep_all = TRUE) |>
  mutate(
    uf_datasus = uf_to_sigla(substr(as.character(cod_mun6), 1, 2)),
    nome_norm_datasus = normalizar(nome_datasus)
  )

message(sprintf("  pop_ref: %d municípios de referência.", nrow(pop_ref)))

# =============================================================================
# 2) PARES ÚNICOS DE rc_raw
# =============================================================================
rc_raw_cache <- file.path(CACHE_DIR, "rc_raw_cache.rds")
if (!file.exists(rc_raw_cache))
  stop("rc_raw_cache.rds não encontrado. Rode 01_importacao.R (Seção 1) primeiro.")

rc_pares <- readRDS(rc_raw_cache) |>
  distinct(cod_mun, nome_mun, uf) |>
  mutate(
    cod_mun6    = as.integer(substr(as.character(cod_mun), 1, 6)),
    nome_sem_uf = trimws(sub("\\s*\\([A-Z]{2}\\)\\s*$", "", nome_mun)),
    nome_norm   = normalizar(nome_sem_uf)
  )

message(sprintf("  rc_pares: %d municípios únicos em rc_raw.", nrow(rc_pares)))

# =============================================================================
# 3) COMPARA -- nome E UF de rc_raw batem com o nome/UF do DATASUS NO MESMO
#    CÓDIGO?
# =============================================================================
# ATENÇÃO: comparar só o nome (sem UF) tem um furo -- municípios homônimos em
# UFs diferentes (ex.: "Bom Jesus do Tocantins" existe no PA e no TO; "Belém"
# existe no PA, PB e AL) têm o MESMO nome_norm, então uma colisão de homônimo
# passa despercebida se checarmos só o nome: tanto a cidade dona de verdade do
# código quanto a impostora homônima "batem" no nome. Por isso a UF também
# precisa ser comparada -- é o único jeito de pegar esse tipo de colisão.
comparacao <- rc_pares |>
  left_join(pop_ref, by = "cod_mun6")

divergentes <- comparacao |>
  filter(is.na(nome_norm_datasus) | nome_norm != nome_norm_datasus | uf != uf_datasus)

cat("\n", strrep("=", 70), "\n", sep = "")
cat(sprintf("Municípios em rc_raw cujo nome/UF NÃO batem com o nome/UF do DATASUS no mesmo código: %d de %d (%.1f%%)\n",
            nrow(divergentes), nrow(rc_pares), 100 * nrow(divergentes) / nrow(rc_pares)))
cat(strrep("=", 70), "\n\n")

# =============================================================================
# 4) PARA CADA DIVERGENTE, BUSCA O CÓDIGO CORRETO NO DATASUS (por nome+UF)
# =============================================================================
achar_codigo_correto <- function(nome_norm, uf) {
  cand <- pop_ref |> filter(nome_norm_datasus == nome_norm, uf_datasus == uf)
  if (nrow(cand) == 1) return(cand$cod_mun6[1])
  if (nrow(cand) == 0) return(NA_integer_)
  return(-1L)  # mais de um candidato -- ambíguo, não deveria acontecer
}

divergentes <- divergentes |>
  rowwise() |>
  mutate(cod_mun6_correto = achar_codigo_correto(nome_norm, uf)) |>
  ungroup() |>
  mutate(
    diagnostico = case_when(
      is.na(cod_mun6_correto) ~ "Nome não encontrado no DATASUS (grafia muito diferente?)",
      cod_mun6_correto == -1L ~ "Ambíguo -- mais de um candidato no DATASUS",
      cod_mun6_correto == cod_mun6 ~ "Código já está certo (só nome_mun com formatação diferente)",
      TRUE ~ "COLISÃO CONFIRMADA -- código de rc_raw pertence a outro município"
    )
  )

resumo_diag <- divergentes |> count(diagnostico, sort = TRUE)
cat("Resumo por tipo de divergência:\n\n")
print(resumo_diag)

colisoes_confirmadas <- divergentes |>
  filter(diagnostico == "COLISÃO CONFIRMADA -- código de rc_raw pertence a outro município") |>
  left_join(pop_ref |> select(cod_mun6_correto = cod_mun6, nome_correto = nome_datasus),
            by = "cod_mun6_correto") |>
  select(nome_mun, uf, cod_mun_errado = cod_mun, cod_mun6_correto, nome_correto)

cat("\n", strrep("=", 70), "\n", sep = "")
cat(sprintf("Colisões confirmadas: %d municípios\n", nrow(colisoes_confirmadas)))
cat(strrep("=", 70), "\n\n")
print(colisoes_confirmadas, n = 50)

# =============================================================================
# SALVA PARA USO POSTERIOR (correção)
# =============================================================================
saveRDS(divergentes, file.path(CACHE_DIR, "diagnostico_cod_mun_datasus.rds"))

# A lista em data/manual já foi revisada à mão: não é sobrescrita. Uma lista
# nova vai para data/cache, para comparar com a revisada.
arquivo_revisado <- here::here("data", "manual", "colisoes_cod_mun_confirmadas.csv")
if (file.exists(arquivo_revisado)) {
  write.csv(colisoes_confirmadas,
            file.path(CACHE_DIR, "colisoes_cod_mun_candidatas.csv"), row.names = FALSE)
  message("Lista revisada mantida; a nova está em data/cache/colisoes_cod_mun_candidatas.csv")
} else {
  write.csv(colisoes_confirmadas, arquivo_revisado, row.names = FALSE)
}

message("\ndiagnostico_cod_mun_datasus.R concluído.")
message("colisoes_confirmadas salvo em data/manual/colisoes_cod_mun_confirmadas.csv")
message(paste0(
  "\nCOMO LER:\n",
  "  'COLISÃO CONFIRMADA' = o cod_mun de rc_raw pertence de verdade a outra\n",
  "  cidade -- é o mesmo tipo de bug já visto nas 4 capitais + Campo Grande\n",
  "  (provável VLOOKUP por nome sem desempate por UF na origem do RC).\n\n",
  "  'Nome não encontrado' = pode ser diferença de grafia (hífen, apóstrofo)\n",
  "  não capturada pela normalização -- precisa checar manualmente.\n\n",
  "  'Ambíguo' = mais de um município com esse nome na mesma UF -- raro,\n",
  "  merece olhar caso a caso."
))
