# =============================================================================
# run_all.R — roda o fluxo do relatório, dos dados brutos às tabelas e figuras
# =============================================================================
# Cada script roda numa sessão R nova (callr), a partir da raiz do projeto, na
# ordem abaixo. O fluxo para no primeiro erro e grava o tempo de cada etapa em
# outputs/run_all_log.csv.
#
# Tipos de etapa:
#   "download"   baixa dados de APIs/FTP (PNADC, PNS, SINASC) ou importa o Registro
#                Civil; demora e pode falhar por rede.
#   "microdados" lê microdados brutos: Censo 2022 (acesso restrito, CENSO2022_DIR
#                no .Renviron) e arquivos .dbc do SINASC.
#   "cache"      lê só caches de data/cache e tabelas de outputs/.
#   "manual"     nunca roda sozinha (exige revisão humana); listada para registro.
#
# Uso: ajuste GRUPOS e TIPOS abaixo e rode
#   source(here::here("scripts", "run_all.R"))
# ou, no terminal, a partir da raiz do projeto:
#   Rscript scripts/run_all.R
# Para rodar um script só: APENAS <- "rc_02_tendencia_bootstrap".
# =============================================================================

GRUPOS <- c("importacao", "rc", "sinasc", "censo", "pnadc", "pns", "desc")
TIPOS  <- c("cache")          # acrescente "download" e/ou "microdados" para refazer do bruto
APENAS <- character(0)        # nomes de scripts (sem .R); vazio = todos os selecionados
if (nzchar(Sys.getenv("RUN_APENAS"))) APENAS <- strsplit(Sys.getenv("RUN_APENAS"), ",")[[1]]  # ex.: RUN_APENAS=desc_01_limite_dose,desc_02_equivalencia

# ── Etapas, em ordem de execução ─────────────────────────────────────────────
e <- function(script, grupo, tipo, env = character(0), nota = "")
  data.frame(script = script, grupo = grupo, tipo = tipo,
             env = paste(names(env), env, sep = "=", collapse = ";"), nota = nota)

ETAPAS <- rbind(
  # Importação
  e("01_importacao",               "importacao", "download",   nota = "Registro Civil (xlsx) e PNADC (API IBGE)"),
  e("diagnostico_cod_mun_datasus", "importacao", "manual",     nota = "lista colisões de código; revisar e salvar data/manual/colisoes_cod_mun_confirmadas.csv"),
  e("corrigir_cod_mun_rc",         "importacao", "download",   nota = "corrige códigos no rc_raw_cache; rodar sempre depois do 01"),
  e("sinasc_00_download",          "importacao", "download",   nota = "SINASC 2012-2024 (FTP DATASUS)"),
  # Registro Civil
  e("12_painel_rc_municipios",     "rc", "cache"),
  e("17_painel_mun_pop_denom",     "rc", "cache"),
  e("18_painel_mun_taxas",         "rc", "cache"),
  e("rc_00_descritivas",           "rc", "cache"),
  e("rc_01_primeiro_estagio",      "rc", "cache"),
  e("rc_02_tendencia_bootstrap",   "rc", "cache", nota = "bootstrap 9.999 réplicas"),
  # SINASC
  e("sinasc_01_qualidade",         "sinasc", "microdados", nota = "lê os .dbc e grava o cache de mães 10-24"),
  e("sinasc_02_diff_disc",         "sinasc", "cache"),
  e("sinasc_04_didc_picchetti",    "sinasc", "cache"),
  e("sinasc_05_proporcional",      "sinasc", "cache"),
  e("sinasc_07_inferencia",        "sinasc", "cache", nota = "lento: wild bootstrap"),
  e("sinasc_08_tendencia_pre",     "sinasc", "cache", nota = "lê só tab_sn07_anos"),
  e("sinasc_09_heterogeneidade",   "sinasc", "cache", nota = "lento: wild bootstrap"),
  # Censo
  e("censo_01_uniao",              "censo", "microdados", nota = "Censo 2022"),
  e("censo_07_ddd_prep",           "censo", "microdados", nota = "painel 13-30"),
  e("censo_07_ddd_prep",           "censo", "microdados", c(CENSO07_IDADE_MIN = "13", CENSO07_IDADE_MAX = "22"), "painel 13-22"),
  e("censo_07_ddd_prep",           "censo", "microdados", c(CENSO07_IDADE_MIN = "13", CENSO07_IDADE_MAX = "18"), "painel 13-18"),
  e("censo_23_intensidade_micro",  "censo", "cache", nota = "Censo 2000 via censobr"),
  e("censo_13_descritivas_intensidade", "censo", "cache"),
  e("censo_18_descritivas_idade",  "censo", "cache"),
  e("censo_25_pretendencia_le",    "censo", "cache", nota = "grava o cache individual de 2000"),
  e("censo_21b_formal_informal_13a30", "censo", "cache"),
  e("censo_24_event_study_le",     "censo", "cache"),
  e("censo_26_did_idade_micro",    "censo", "cache"),
  e("censo_28_modelo_uf",          "censo", "cache"),
  e("censo_29_mudanca_nacional_uf","censo", "cache"),
  e("censo_30_controles_2010",     "censo", "cache"),
  e("censo_31_civil_religioso",    "censo", "cache"),
  e("censo_32_civil_coorte",       "censo", "cache"),
  e("censo_35_robustez_intensidade","censo","cache", nota = "lento: bootstrap e permutação"),
  e("censo_27_descritivas_13a30",  "censo", "cache", nota = "lê tabelas do 13, 21b, 25 e 28"),
  # PNADC
  e("pnadc_01_coorte_ano",         "pnadc", "cache"),
  e("pnadc_04_descritivas",        "pnadc", "cache", nota = "1a vez lê o cache completo (7,8 GB de RAM) e grava o reduzido"),
  e("censo_11b_razao_pnadc_censo_uf", "pnadc", "cache"),
  # PNS
  e("pns_03_uniao",                "pns", "cache"),
  e("pns_04_inicio_uniao",         "pns", "cache", nota = "lê tab_cu28_intensidade (censo_28)"),
  e("pns_05_descritivas",          "pns", "cache"),
  # Entre fontes
  e("desc_00_sintese",             "desc", "cache"),
  e("desc_01_limite_dose",         "desc", "cache"),
  e("desc_02_equivalencia",        "desc", "cache")
)

# ── Execução ─────────────────────────────────────────────────────────────────
local({
  raiz <- here::here()
  sel <- ETAPAS[ETAPAS$grupo %in% GRUPOS & ETAPAS$tipo %in% TIPOS & ETAPAS$tipo != "manual", ]
  if (length(APENAS)) sel <- ETAPAS[ETAPAS$script %in% APENAS, ]
  stopifnot(all(file.exists(file.path(raiz, "scripts", paste0(sel$script, ".R")))))

  message(sprintf("run_all: %d etapas (grupos: %s; tipos: %s)", nrow(sel),
                  paste(GRUPOS, collapse = ", "), paste(TIPOS, collapse = ", ")))
  log <- data.frame()
  for (i in seq_len(nrow(sel))) {
    s <- sel[i, ]
    env <- if (nzchar(s$env)) {
      kv <- strsplit(strsplit(s$env, ";")[[1]], "=")
      setNames(vapply(kv, `[`, "", 2), vapply(kv, `[`, "", 1))
    } else character(0)
    message(sprintf("[%d/%d] %s %s", i, nrow(sel), s$script, if (nzchar(s$env)) paste0("(", s$env, ")") else ""))
    t0 <- Sys.time()
    res <- tryCatch({
      callr::rscript(file.path(raiz, "scripts", paste0(s$script, ".R")), wd = raiz,
                     env = c(callr::rcmd_safe_env(), env), show = TRUE, fail_on_status = TRUE)
      "ok"
    }, error = function(err) conditionMessage(err))
    min <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
    log <- rbind(log, data.frame(script = s$script, env = s$env, status = substr(res, 1, 200),
                                 minutos = min, inicio = format(t0)))
    data.table::fwrite(log, file.path(raiz, "outputs", "run_all_log.csv"))
    if (res != "ok") stop(sprintf("Falhou em %s: %s", s$script, res))
  }
  message("run_all: concluído. Log em outputs/run_all_log.csv")
})
