# =============================================================================
# util_rc.R: Registro Civil e população feminina, prontos para os modelos
# =============================================================================
# carregar_rc()   casamentos por unidade de registro, UF, ano e idade da noiva,
#                 com a microrregião. Colunas: unidade, cod_mun, uf, ano,
#                 idade ("u15", "15", ..., "19"), n, cod_micro
# pop_feminina()  mulheres por UF, ano e idade (13 a 19 anos), projeções IBGE
#                 2024. Colunas: uf, ano, idade, pop
# =============================================================================

source(here::here("scripts", "util_microrregiao.R"))

# Rótulos de idade da noiva no arquivo bruto e os códigos curtos usados nos
# scripts. "Menos de 15 anos" é uma faixa aberta.
IDADES_RC <- c(
  "Menos de 15 anos" = "u15", "15 anos" = "15", "16 anos" = "16",
  "17 anos" = "17", "18 anos" = "18", "19 anos" = "19"
)

# Código IBGE da UF (2 primeiros dígitos do município) e a sigla
UF_COD <- c(
  "11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA", "16" = "AP",
  "17" = "TO", "21" = "MA", "22" = "PI", "23" = "CE", "24" = "RN", "25" = "PB",
  "26" = "PE", "27" = "AL", "28" = "SE", "29" = "BA", "31" = "MG", "32" = "ES",
  "33" = "RJ", "35" = "SP", "41" = "PR", "42" = "SC", "43" = "RS", "50" = "MS",
  "51" = "MT", "52" = "GO", "53" = "DF"
)

carregar_rc <- function(arquivo = file.path(CACHE_DIR, "rc_raw_cache.rds")) {
  casamentos <- readRDS(arquivo) |>
    dplyr::filter(idade_m %in% names(IDADES_RC)) |>
    dplyr::group_by(
      unidade = nome_mun,
      cod_mun = as.numeric(cod_mun),
      uf,
      ano = as.integer(ano),
      idade = unname(IDADES_RC[idade_m])
    ) |>
    dplyr::summarise(n = sum(n_total_row, na.rm = TRUE), .groups = "drop")

  # Microrregião de cada unidade. O cruzamento usa os 6 primeiros dígitos do
  # código do município, porque nos códigos corrigidos de homônimos o 7º dígito
  # é só um marcador. A UF do mapa tem de bater com a UF do registro.
  mapa <- carregar_mapa_microrregiao() |>
    dplyr::transmute(
      cod6 = cod_mun %/% 10L,
      cod_micro,
      uf_mapa = unname(UF_COD[substr(cod_mun, 1, 2)])
    )

  unidades <- casamentos |>
    dplyr::distinct(unidade, cod_mun, uf) |>
    dplyr::mutate(cod6 = as.integer(cod_mun %/% 10)) |>
    dplyr::inner_join(mapa, by = "cod6") |>
    dplyr::filter(uf_mapa == uf) |>
    dplyr::distinct(unidade, cod_micro)
  stopifnot(!anyDuplicated(unidades$unidade))  # cada unidade em uma só microrregião

  dplyr::left_join(casamentos, unidades, by = "unidade")
}

pop_feminina <- function(arquivo = ARQ_PROJECOES) {
  projecoes <- readxl::read_excel(arquivo, skip = 5)
  names(projecoes)[1:5] <- c("idade", "sexo", "cod", "sigla", "local")

  projecoes |>
    dplyr::filter(sexo == "Mulheres", sigla %in% UF_COD) |>
    dplyr::mutate(idade = suppressWarnings(as.integer(idade))) |>
    dplyr::filter(idade %in% 13:19) |>
    dplyr::select(sigla, idade, tidyselect::matches("^\\d{4}$")) |>
    tidyr::pivot_longer(-c(sigla, idade), names_to = "ano", values_to = "pop") |>
    dplyr::transmute(uf = sigla, ano = as.integer(ano), idade, pop = as.numeric(pop))
}
