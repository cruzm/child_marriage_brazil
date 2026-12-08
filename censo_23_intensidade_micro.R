# =============================================================================
# censo_23_intensidade_micro.R
# Intensidade pré-lei e controles regionais por microrregião, Censo 2000
# =============================================================================
#
# Intensidade B (principal): meninas de 13 a 15 anos, medida de Wilson (2022) e
# Le et al. (2024), com a idade atual no lugar da idade ao se unir:
#   Int_B = soma de w U (16 - idade) / soma de w,   U = vive com cônjuge (V0436 == 1)
# B12: a mesma medida com 12-15 anos. A: prevalência de união aos 13-18.
# Sufixo _half0: só a metade 0 dos domicílios (V0300), usada na pré-tendência
# (a outra metade dá o desfecho de 2000). Sufixo _z: padronizada.
#
# Controles: urbanização (V1006), log da renda per capita (V4615, em salários
# mínimos) e anos de estudo das mulheres de 25 anos ou mais (V4300; códigos
# acima de 17 viram NA).
#
# Entradas  Censo 2000 (amostra, parquet do censobr); mapa município-microrregião
# Saídas    data/cache/censo_intensidade_micro_2000.rds;
#           outputs/tab_intensidade_micro_2000.csv, tab_intensidade_micro_correlacoes.csv
# Opções    CENSO23_2000 (rds de teste no lugar do parquet), CENSO23_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_microrregiao.R"))

ENTRADA_TESTE <- Sys.getenv("CENSO23_2000", "")
PASTA_SAIDA   <- Sys.getenv("CENSO23_OUT", "")
ARQ_CACHE <- file.path(if (nzchar(PASTA_SAIDA)) PASTA_SAIDA else CACHE_DIR, "censo_intensidade_micro_2000.rds")
DIR_TAB   <- if (nzchar(PASTA_SAIDA)) PASTA_SAIDA else OUT_DIR

COLUNAS_2000 <- c("code_muni", "V0300", "P001", "V0401", "V4752", "V0436", "V1006", "V4615", "V4300")

# Leitura do Censo 2000 ----

if (nzchar(ENTRADA_TESTE)) {
  message("Lendo base de teste: ", ENTRADA_TESTE)
  pop <- as_tibble(readRDS(ENTRADA_TESTE))
} else {
  if (!requireNamespace("censobr", quietly = TRUE))
    stop("Pacote censobr não instalado. Rode install.packages('censobr') primeiro.")
  invisible(censobr::read_population(year = 2000, showProgress = FALSE))
  parquet_2000 <- list.files(censobr::get_censobr_cache_dir(), pattern = "^2000_population.*\\.parquet$",
                             recursive = TRUE, full.names = TRUE)
  if (length(parquet_2000) == 0) stop("Parquet do Censo 2000 não encontrado no cache do censobr.")
  message("Lendo Censo 2000 (parquet direto): ", parquet_2000[1])
  pop <- arrow::read_parquet(parquet_2000[1], col_select = all_of(COLUNAS_2000))
}
stopifnot(all(COLUNAS_2000 %in% names(pop)))

mapa_micro <- carregar_mapa_microrregiao()

pop <- pop |>
  transmute(
    cod_mun  = suppressWarnings(as.integer(code_muni)),
    half     = as.integer(suppressWarnings(as.numeric(V0300)) %% 2),
    peso     = suppressWarnings(as.numeric(P001)),
    sexo     = suppressWarnings(as.integer(V0401)),
    idade    = suppressWarnings(as.integer(V4752)),
    uniao    = as.integer(suppressWarnings(as.integer(V0436)) == 1L),
    urbano   = as.integer(suppressWarnings(as.integer(V1006)) == 1L),
    renda_pc = suppressWarnings(as.numeric(V4615)),
    anos_est = suppressWarnings(as.integer(V4300))
  ) |>
  filter(!is.na(peso), !is.na(cod_mun)) |>
  left_join(mapa_micro |> select(cod_mun, cod_micro), by = "cod_mun")

sem_micro <- sum(is.na(pop$cod_micro))
message(sprintf("Censo 2000: %d pessoas | %d municípios | %d microrregiões | sem microrregião: %d",
                nrow(pop), n_distinct(pop$cod_mun), n_distinct(pop$cod_micro, na.rm = TRUE), sem_micro))
if (sem_micro > 0) warning(sprintf("%d pessoas em municípios fora da tabela do IBGE (descartadas).", sem_micro))
pop <- pop |> filter(!is.na(cod_micro))

# Intensidade por microrregião ----

# Calcula as medidas de intensidade para um subconjunto (amostra completa ou
# uma metade dos domicílios).
medidas_intensidade <- function(d, sufixo = "") {
  meninas <- d |> filter(sexo == 2L, !is.na(idade), !is.na(uniao))
  b <- meninas |>
    filter(idade >= 13L, idade <= 15L) |>
    group_by(cod_micro) |>
    summarise(n_13_15      = n(),
              n_uniao_13_15 = sum(uniao),
              int_B        = sum(peso * uniao * (16 - idade)) / sum(peso),
              prev_13_15   = weighted.mean(uniao, peso),
              idade_media_uniao = if (any(uniao == 1L)) weighted.mean(idade[uniao == 1L], peso[uniao == 1L]) else NA_real_,
              .groups = "drop")
  b12 <- meninas |>
    filter(idade >= 12L, idade <= 15L) |>
    group_by(cod_micro) |>
    summarise(int_B12 = sum(peso * uniao * (16 - idade)) / sum(peso), .groups = "drop")
  a <- meninas |>
    filter(idade >= 13L, idade <= 18L) |>
    group_by(cod_micro) |>
    summarise(int_A = weighted.mean(uniao, peso), .groups = "drop")
  out <- b |> full_join(b12, by = "cod_micro") |> full_join(a, by = "cod_micro") |>
    mutate(int_B_z   = as.numeric(scale(int_B)),
           int_B12_z = as.numeric(scale(int_B12)),
           int_A_z   = as.numeric(scale(int_A)))
  if (nzchar(sufixo)) names(out)[-1] <- paste0(names(out)[-1], sufixo)
  out
}

int_completa <- medidas_intensidade(pop)
int_half0    <- medidas_intensidade(pop |> filter(half == 0L), sufixo = "_half0")

# Identidade da decomposição: int_B = prevalência x (16 - idade média em união)
conf <- int_completa |> filter(!is.na(idade_media_uniao))
stopifnot(max(abs(conf$int_B - conf$prev_13_15 * (16 - conf$idade_media_uniao))) < 1e-10)

# Controles regionais ----

controles <- pop |>
  group_by(cod_micro) |>
  summarise(
    urbanizacao    = weighted.mean(urbano, peso, na.rm = TRUE),
    renda_pc_media = weighted.mean(renda_pc, peso, na.rm = TRUE),
    escol_mulheres = weighted.mean(if_else(sexo == 2L & idade >= 25L & anos_est <= 17L, anos_est, NA_integer_),
                                   peso, na.rm = TRUE),
    pop_total      = sum(peso),
    .groups = "drop"
  ) |>
  mutate(log_renda_pc     = log(renda_pc_media),
         urbanizacao_z    = as.numeric(scale(urbanizacao)),
         log_renda_pc_z   = as.numeric(scale(log_renda_pc)),
         escol_mulheres_z = as.numeric(scale(escol_mulheres)))

intensidade_micro <- int_completa |>
  left_join(int_half0, by = "cod_micro") |>
  left_join(controles, by = "cod_micro") |>
  left_join(mapa_micro |> distinct(cod_micro, nome_micro), by = "cod_micro") |>
  relocate(cod_micro, nome_micro)

# Diagnósticos e saídas ----

q <- function(v) paste(formatC(quantile(v, c(0, .1, .5, .9, 1), na.rm = TRUE), format = "g", digits = 3), collapse = " / ")
message("\n== Microrregiões: ", nrow(intensidade_micro))
message("Quantis (min / p10 / mediana / p90 / max):")
message("  uniões 13-15 na amostra:  ", q(intensidade_micro$n_uniao_13_15))
message("  int_B:                    ", q(intensidade_micro$int_B))
message("  prevalência 13-15:        ", q(intensidade_micro$prev_13_15))
message("  idade média em união:     ", q(intensidade_micro$idade_media_uniao))
message("  urbanização:              ", q(intensidade_micro$urbanizacao))
message("  renda pc (SM):            ", q(intensidade_micro$renda_pc_media))
message("  escolaridade mulheres 25+: ", q(intensidade_micro$escol_mulheres))
message(sprintf("  microrregiões sem união 13-15 (idade média ausente): %d",
                sum(is.na(intensidade_micro$idade_media_uniao))))

vars_cor <- c("int_B", "int_B12", "int_A", "prev_13_15", "idade_media_uniao", "int_B_half0",
              "urbanizacao", "log_renda_pc", "escol_mulheres")
m_cor <- cor(intensidade_micro[, vars_cor], use = "pairwise.complete.obs")
message("\n== Correlações entre microrregiões (Pearson):")
print(round(m_cor, 2))
tab_cor <- as.data.frame(round(m_cor, 3)) |> tibble::rownames_to_column("variavel")

saveRDS(intensidade_micro, ARQ_CACHE, compress = "xz")
write.csv(intensidade_micro, file.path(DIR_TAB, "tab_intensidade_micro_2000.csv"), row.names = FALSE)
write.csv(tab_cor, file.path(DIR_TAB, "tab_intensidade_micro_correlacoes.csv"), row.names = FALSE)
message("\nSalvo: ", ARQ_CACHE)
message("censo_23_intensidade_micro.R concluído.")
