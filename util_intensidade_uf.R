# =============================================================================
# util_intensidade_uf.R
# =============================================================================
# Intensidade B e controles regionais do Censo 2000 por UF, usados por censo_11b,
# censo_28 e pnadc_03. Mesma fórmula do censo_23, meninas de 13 a 15 anos:
#   Int_B = soma de w U (16 - idade) / soma de w
# Padronizada (média 0, DP 1) entre as 27 UFs: um DP de UF não equivale a um DP
# de microrregião.
#
# Controles: médias dos valores de microrregião do censo_23, ponderadas pela
# população total. Em escol_mulheres, é uma aproximação, porque o peso exato
# seria o das mulheres de 25 anos ou mais.
#
# Depende de: censo_ddd_2000_individual_cache_13a30.rds (censo_25) e
# censo_intensidade_micro_2000.rds (censo_23).
# =============================================================================

carregar_intensidade_uf <- function(arq_2000 = file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30.rds"),
                                    arq_int  = file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds")) {
  for (f in c(arq_2000, arq_int))
    if (!file.exists(f)) stop("Arquivo não encontrado: ", f, "\nRode censo_25 e censo_23 antes.")

  d <- data.table::as.data.table(readRDS(arq_2000))
  d <- d[idade >= 13L & idade <= 15L & !is.na(em_uniao)]
  d[, uf := uf_to_sigla(substr(as.character(cod_mun), 1, 2))]
  calc <- function(x) x[, list(int_B = sum(peso * em_uniao * (16 - idade)) / sum(peso),
                               n_uniao_13_15 = sum(em_uniao)), by = uf]
  completa <- as_tibble(calc(d))
  metade0  <- as_tibble(calc(d[half == 0L])) |> select(uf, int_B_half0 = int_B)
  rm(d); invisible(gc())

  controles <- readRDS(arq_int) |>
    mutate(uf = uf_to_sigla(substr(as.character(cod_micro), 1, 2))) |>
    group_by(uf) |>
    summarise(urbanizacao = weighted.mean(urbanizacao, pop_total),
              log_renda_pc = log(weighted.mean(renda_pc_media, pop_total)),
              escol_mulheres = weighted.mean(escol_mulheres, pop_total),
              .groups = "drop")

  z <- function(x) as.numeric(scale(x))
  saida <- completa |> inner_join(metade0, by = "uf") |> inner_join(controles, by = "uf") |>
    mutate(int_B_z = z(int_B), int_B_z_half0 = z(int_B_half0),
           urbanizacao_z = z(urbanizacao), log_renda_pc_z = z(log_renda_pc), escol_mulheres_z = z(escol_mulheres))
  stopifnot(nrow(saida) == n_distinct(saida$uf), !anyNA(saida$uf))
  saida
}
