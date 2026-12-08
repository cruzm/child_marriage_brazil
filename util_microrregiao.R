# =============================================================================
# util_microrregiao.R
# =============================================================================
# Tabela município -> microrregião do IBGE, usada por censo_07 e censo_23.
# Os parquets do Censo 2000 e 2010 (censobr) não trazem a microrregião, e o
# Censo 2022 traz (P0040). Para usar a MESMA definição nos três anos, todos os
# municípios são mapeados pela API de localidades do IBGE (559 microrregiões,
# códigos de 5 dígitos, iguais aos de P0040). A tabela fica em cache em
# data/cache/mapa_municipio_microrregiao_ibge.csv; a API só é consultada se o
# arquivo não existir.
# =============================================================================

carregar_mapa_microrregiao <- function(arquivo = file.path(CACHE_DIR, "mapa_municipio_microrregiao_ibge.csv")) {
  if (!file.exists(arquivo)) {
    message("Baixando a tabela município -> microrregião da API de localidades do IBGE...")
    js <- jsonlite::fromJSON("https://servicodados.ibge.gov.br/api/v1/localidades/municipios",
                             simplifyVector = FALSE)
    mapa <- data.table::rbindlist(lapply(js, function(m) {
      mi <- m$microrregiao
      data.table::data.table(cod_mun    = m$id,
                             cod_micro  = if (is.null(mi)) NA_integer_ else mi$id,
                             nome_micro = if (is.null(mi)) NA_character_ else mi$nome)
    }))
    data.table::fwrite(mapa, arquivo)
  }
  mapa <- data.table::fread(arquivo, encoding = "UTF-8")
  mapa <- tibble::as_tibble(mapa)
  mapa$cod_mun   <- as.integer(mapa$cod_mun)
  mapa$cod_micro <- as.integer(mapa$cod_micro)
  stopifnot(!anyDuplicated(mapa$cod_mun))
  mapa
}
