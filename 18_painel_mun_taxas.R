# =============================================================================
# 18_painel_mun_taxas.R
# Taxa de casamento registrado por município, ano e grupo de idade
# =============================================================================
#
# O que faz
#   Junta as contagens do Registro Civil (12) com a população feminina do
#   DATASUS (17) e calcula casamentos por 10 mil mulheres da mesma idade. A
#   população só existe de 2012 em diante; antes disso a taxa fica NA. A taxa
#   de 2012-2018 é a intensidade "C" usada no Censo (censo_07).
#
# Entradas  data/cache/painel_mun_rc.rds (12), painel_mun_pop_denom.rds (17)
# Saídas    data/cache/painel_mun_taxas.rds; outputs/paineis/painel_mun_taxas.csv
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Dados ----

arquivo_contagens <- file.path(CACHE_DIR, "painel_mun_rc.rds")
arquivo_populacao <- file.path(CACHE_DIR, "painel_mun_pop_denom.rds")
if (!file.exists(arquivo_contagens)) stop("Rode 12_painel_rc_municipios.R primeiro.")
if (!file.exists(arquivo_populacao)) stop("Rode 17_painel_mun_pop_denom.R primeiro.")

contagens <- readRDS(arquivo_contagens)
populacao <- readRDS(arquivo_populacao)


# Taxa por 10 mil ----

painel_mun_taxas <- contagens |>
  select(cod_mun, nome_mun, uf, regiao, ano, grupo_etario, n_casamentos) |>
  left_join(select(populacao, cod_mun, ano, grupo_etario, pop_estimada),
            by = c("cod_mun", "ano", "grupo_etario")) |>
  mutate(taxa_rc_10k = n_casamentos / pop_estimada * 10000) |>
  arrange(cod_mun, ano, grupo_etario)

message(sprintf("painel_mun_taxas: %d linhas, %d municípios, %.1f%% com taxa",
                nrow(painel_mun_taxas), n_distinct(painel_mun_taxas$cod_mun),
                100 * mean(!is.na(painel_mun_taxas$taxa_rc_10k))))


# Gravação ----

saveRDS(painel_mun_taxas, file.path(CACHE_DIR, "painel_mun_taxas.rds"), compress = "xz")
dir.create(file.path(OUT_DIR, "paineis"), showWarnings = FALSE, recursive = TRUE)
write.csv(painel_mun_taxas, file.path(OUT_DIR, "paineis", "painel_mun_taxas.csv"), row.names = FALSE)

message("18_painel_mun_taxas.R concluído.")
