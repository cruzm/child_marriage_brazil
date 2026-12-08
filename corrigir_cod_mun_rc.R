# =============================================================================
# corrigir_cod_mun_rc.R
# =============================================================================
# Aplica a correção de cod_mun em rc_raw_cache.rds, para todos os municípios
# confirmados em diagnostico_cod_mun_datasus.R (data/manual/colisoes_cod_mun_confirmadas.csv)
# -- não só as capitais, que já foram corrigidas em 12_painel_rc_municipios.R.
#
# Faz backup do cache original antes de sobrescrever (rc_raw_cache_original.rds),
# então nada é perdido -- pode reverter apagando o novo e renomeando o backup.
#
# NOTA sobre o 7º dígito do cod_mun corrigido: só temos o código de 6 dígitos
# confiável (vindo do DATASUS). O 7º dígito real do IBGE é um dígito
# verificador calculado a partir dos outros 6 -- não usado em nenhum lugar
# deste pipeline (12, 17, 18 truncam ou casam por nome), então usamos um
# placeholder (aciona-se "0" ao final). Isso é seguro porque os 6 primeiros
# dígitos já identificam o município de forma única -- nenhum outro município
# real compartilha esse prefixo.
#
# Entradas  data/cache/rc_raw_cache.rds (01_importacao)
#           data/manual/colisoes_cod_mun_confirmadas.csv (revisada à mão)
# Saídas    data/cache/rc_raw_cache.rds sobrescrito;
#           data/cache/rc_raw_cache_original.rds (backup, só na 1ª vez)
# Rodar sempre logo depois do 01_importacao. Rodar de novo não muda nada.
# =============================================================================

source(here::here("scripts", "00_setup.R"))

rc_raw_cache <- file.path(CACHE_DIR, "rc_raw_cache.rds")
colisoes_path <- here::here("data", "manual", "colisoes_cod_mun_confirmadas.csv")

if (!file.exists(rc_raw_cache))
  stop("rc_raw_cache.rds não encontrado.")
if (!file.exists(colisoes_path))
  stop("colisoes_cod_mun_confirmadas.csv não encontrado. Rode diagnostico_cod_mun_datasus.R primeiro.")

message("Carregando rc_raw_cache.rds...")
rc_raw <- readRDS(rc_raw_cache)

colisoes <- read.csv(colisoes_path, stringsAsFactors = FALSE) |>
  mutate(cod_mun_corrigido = cod_mun6_correto * 10L)   # placeholder no 7º dígito

message(sprintf("  %d correções a aplicar (por nome_mun).", nrow(colisoes)))

# ── Aplica a correção por nome_mun (chave confiável, já usada no diagnóstico)
antes <- n_distinct(rc_raw$cod_mun)

for (i in seq_len(nrow(colisoes))) {
  alvo <- colisoes$nome_mun[i]
  n_linhas <- sum(rc_raw$nome_mun == alvo, na.rm = TRUE)
  if (n_linhas == 0) next
  rc_raw$cod_mun[rc_raw$nome_mun == alvo] <- colisoes$cod_mun_corrigido[i]
}

depois <- n_distinct(rc_raw$cod_mun)
message(sprintf("  cod_mun únicos: %d -> %d", antes, depois))

# ── Verificação: ainda existem colisões (mesmo cod_mun, nome_mun diferentes)?
colisoes_restantes <- rc_raw |>
  distinct(cod_mun, nome_mun) |>
  count(cod_mun) |>
  filter(n > 1)

if (nrow(colisoes_restantes) > 0) {
  warning(sprintf(
    "AVISO: ainda restam %d cod_mun com mais de 1 nome_mun associado -- provavelmente os 14 casos 'nome não encontrado' do diagnóstico, que não foram corrigidos automaticamente.",
    nrow(colisoes_restantes)
  ))
} else {
  message("Nenhuma colisão de cod_mun restante. OK.")
}

# ── Backup do original antes de sobrescrever ─────────────────────────────────
backup_path <- file.path(CACHE_DIR, "rc_raw_cache_original.rds")
if (!file.exists(backup_path)) {
  file.copy(rc_raw_cache, backup_path)
  message(sprintf("Backup do original salvo em: %s", backup_path))
} else {
  message("Backup já existe (rc_raw_cache_original.rds) -- não sobrescrito.")
}

saveRDS(rc_raw, rc_raw_cache, compress = TRUE)
message("rc_raw_cache.rds atualizado com os códigos corrigidos.")

message(paste0(
  "\nPRÓXIMO PASSO: como rc_raw mudou, TODOS os painéis derivados dele\n",
  "precisam ser recalculados. Apague os caches downstream e rode de novo:\n",
  "  unlink(file.path(CACHE_DIR, 'painel_mun_rc.rds'))\n",
  "  unlink(file.path(CACHE_DIR, 'painel_capital_rc.rds'))\n",
  "  unlink(file.path(CACHE_DIR, 'painel_mun_pop_denom.rds'))\n",
  "  unlink(file.path(CACHE_DIR, 'painel_mun_taxas.rds'))\n",
  "  unlink(file.path(CACHE_DIR, 'painel_capital_pop_pnadc.rds'))\n",
  "  unlink(file.path(CACHE_DIR, 'painel_capital_taxas.rds'))\n",
  "Depois: 12 -> 17 -> 18 -> 13 -> 14 -> 15 -> 16 -> 20 -> 21, na ordem de sempre."
))
