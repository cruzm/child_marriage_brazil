# =============================================================================
# 01_importacao.R
# Importa o Registro Civil (planilhas do IBGE) e a PNADC anual (API do IBGE)
# =============================================================================
#
# Registro Civil
#   Um xlsx por ano (2003-2024): casamentos por município, idade da mulher e
#   idade do homem. Padroniza os nomes das colunas, acrescenta UF e região e
#   converte as contagens dos homens em número.
#
# PNADC
#   Visita 1 de cada ano em PNADC_YEARS, baixada com PNADcIBGE::get_pnadc().
#   Cada ano é salvo à parte (pnadc_AAAA.rds) e, quando todos baixam, eles são
#   juntados num cache só e os arquivos por ano são apagados.
#   Se o cache já existe, nada é baixado nem carregado (o arquivo tem ~7,8 GB).
#
# A categorização dos domicílios e os módulos de trabalho e educação, que
# alimentavam desenhos antigos, estão em _archive/01b_importacao_pnadc_extras.R.
#
# Entradas  data/raw/registro_civil/RCIVIL_*.xlsx; API do IBGE (PNADC)
# Saídas    data/cache/rc_raw_cache.rds (corrigido depois por corrigir_cod_mun_rc.R)
#           data/cache/pnadc_anual_cache.rds
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Registro Civil ----

rc_years <- 2003:2024
rc_files <- file.path(RC_DIR, paste0("RCIVIL_", rc_years, ".xlsx"))

message("Lendo arquivos do Registro Civil...")
rc_raw <- map2_dfr(rc_years, rc_files, function(yr, fp) {
  if (!file.exists(fp)) {
    warning(sprintf("Arquivo RC não encontrado: %s", fp)); return(NULL)
  }
  read_xlsx(fp) |>
    mutate(across(starts_with("h_") | where(is.logical), as.character)) |>
    mutate(ano = yr)
})

# Nomes das colunas variam entre os anos; padroniza os principais
rc_raw <- rc_raw |>
  rename_if_exists("^[Cc]od",              "cod_mun") |>
  rename_if_exists("^[Mm]unic",            "nome_mun") |>
  rename_if_exists("[Ii]dade.*[Mm]ulher",  "idade_m") |>
  rename_if_exists("h.*<.*15|h.*men.*15",  "h_men15")

# Tabela IBGE: primeiros 2 dígitos do código → sigla da UF
uf_lookup <- c(
  "11"="RO","12"="AC","13"="AM","14"="RR","15"="PA","16"="AP","17"="TO",
  "21"="MA","22"="PI","23"="CE","24"="RN","25"="PB","26"="PE",
  "27"="AL","28"="SE","29"="BA",
  "31"="MG","32"="ES","33"="RJ","35"="SP",
  "41"="PR","42"="SC","43"="RS",
  "50"="MS","51"="MT","52"="GO","53"="DF"
)

rc_raw <- rc_raw |>
  mutate(
    uf = dplyr::coalesce(
      if ("nome_mun" %in% names(pick(everything())))
        stringr::str_extract(nome_mun, "(?<=\\()[A-Z]{2}(?=\\))")
      else
        NA_character_,
      uf_lookup[stringr::str_pad(substr(as.character(cod_mun), 1, 2), 2, pad = "0")]
    ),
    regiao = get_regiao(uf)
  )

# Faixas etárias da mulher (linhas) e do homem (colunas h_*)
idade_menor_m <- c("Menos de 15 anos", "15 anos", "16 anos", "17 anos")
idade_maior_m <- c("18 anos", "19 anos", "20 a 24 anos", "25 a 29 anos",
                   "30 a 34 anos", "35 a 39 anos", "40 a 44 anos", "45 a 49 anos",
                   "50 a 54 anos", "55 a 59 anos", "60 a 64 anos", "65 anos ou mais")

cols_h_menor  <- c("h_men15", "h_15", "h_16", "h_17")
cols_h_18plus <- c("h_18", "h_19", "h_20_24", "h_25_29",
                   "h_30_34", "h_35_39", "h_40_44", "h_45_49",
                   "h_50_54", "h_55_59", "h_60_64", "h_65+")
cols_h_all    <- c(cols_h_menor, cols_h_18plus)

# Coerce para numérico (Excel pode ler "-" ou em branco como character)
rc_raw <- rc_raw |>
  mutate(across(any_of(cols_h_all), ~ suppressWarnings(as.numeric(.)))) |>
  mutate(
    is_minor_w  = idade_m %in% idade_menor_m,
    n_h_minor   = rowSums(across(any_of(cols_h_menor)),  na.rm = TRUE),
    n_h_adult   = rowSums(across(any_of(cols_h_18plus)), na.rm = TRUE),
    n_total_row = n_h_minor + n_h_adult
  )

message(sprintf("rc_raw: %d linhas | anos: %d–%d",
                nrow(rc_raw), min(rc_raw$ano), max(rc_raw$ano)))

# Só grava se o cache não existe: o arquivo atual já passou pelo
# corrigir_cod_mun_rc.R e não deve ser sobrescrito pela versão sem correção.
rc_raw_cache <- file.path(CACHE_DIR, "rc_raw_cache.rds")
if (!file.exists(rc_raw_cache)) {
  message("Salvando cache de rc_raw...")
  saveRDS(rc_raw, rc_raw_cache, compress = TRUE)
}


# PNADC anual (visita 1) ----
# Variáveis pedidas à API; o get_pnadc() acrescenta as de desenho (Estrato,
# V1014 etc.), que os scripts pnadc_01, pnadc_04 e censo_11b usam.

PNADC_VARS <- c(
  "Ano", "UF",
  "UPA",           # Unidade Primária de Amostragem
  "V1008",         # Número do domicílio
  "V1022",         # Situação do domicílio (urbano/rural)
  "V1031",         # Peso sem calibração
  "V1032",         # Peso calibrado (usar para inferência)
  "V2001",         # Tamanho do domicílio
  "V2003",         # Número de ordem da pessoa
  "V2005",         # Condição no domicílio
  "V2007",         # Sexo
  "V2009",         # Idade
  "V2010",         # Cor/raça
  "V3001",         # Sabe ler e escrever
  "V3002",         # Frequenta escola
  "V4001",         # Tem trabalho remunerado
  "V4005",         # Afastado do trabalho
  "V4006",         # Motivo do afastamento (renomeado para V4006A pós-2016)
  "V403312",       # Rendimento mensal do trabalho principal (R$)
  "V4039",         # Horas efetivamente trabalhadas na semana
  "V4074",         # Motivo de não buscar trabalho
  "V4078"          # Motivo de não querer trabalho
)

import_pnadc_year <- function(yr) {
  message(sprintf("  Importando PNADC %d (visita 1)...", yr))
  df <- tryCatch(
    get_pnadc(year = yr, interview = 1, vars = PNADC_VARS, design = FALSE),
    error = function(e) { warning(sprintf("  Falhou %d: %s", yr, e$message)); NULL }
  )
  if (is.null(df)) return(NULL)

  df <- df |>
    rename(any_of(c(
      pes_semcalib            = "V1031",
      pes_comcalib            = "V1032",
      num_pessoas             = "V2001",
      num_ordem               = "V2003",
      condno_domic            = "V2005",
      sexo                    = "V2007",
      idade                   = "V2009",
      cor_raca                = "V2010",
      ler_escrever            = "V3001",
      freq_esc                = "V3002",
      trab_remun              = "V4001",
      afastd                  = "V4005",
      rend                    = "V403312",
      horas_trabalhadas_seman = "V4039",
      motivo_nao_provid       = "V4074",
      motivo_nao_trab         = "V4078",
      sit_domic               = "V1022",
      n_domic                 = "V1008"
    )))

  # V4006 renomeada para V4006A a partir de 2019
  if ("V4006" %in% names(df)) {
    df <- rename(df, motivo_afast = V4006)
  } else if ("V4006A" %in% names(df)) {
    df <- rename(df, motivo_afast = V4006A)
  } else {
    df <- mutate(df, motivo_afast = NA_character_)
  }

  df |>
    mutate(
      sexo = case_when(
        sexo %in% c("Mulher", "Feminino")  ~ "Feminino",
        sexo %in% c("Homem",  "Masculino") ~ "Masculino",
        TRUE ~ sexo
      ),
      domic_id  = paste(UF, UPA, n_domic, sep = "_"),
      pessoa_id = paste(domic_id, num_ordem, sep = "_"),
      regiao    = get_regiao(as.character(UF))
    ) |>
    # UPA e Estrato são mantidos — necessários para o desenho amostral (Parte 3)
    select(-any_of(c("V4006", "V4006A", "Trimestre")))
}

# Baixa ano a ano, guardando cada ano, e junta tudo no fim
cache_file <- file.path(CACHE_DIR, "pnadc_anual_cache.rds")

if (file.exists(cache_file)) {
  message("Cache da PNADC já existe; nada a baixar: ", cache_file)
} else {
  message("Baixando PNADC ano a ano (pode demorar ~20 min)...")
  pnadc_list <- vector("list", length(PNADC_YEARS))
  names(pnadc_list) <- as.character(PNADC_YEARS)

  for (yr in PNADC_YEARS) {
    yr_cache <- file.path(CACHE_DIR, sprintf("pnadc_%d.rds", yr))
    if (file.exists(yr_cache)) {
      message(sprintf("  Ano %d: carregando do cache.", yr))
      pnadc_list[[as.character(yr)]] <- readRDS(yr_cache)
    } else {
      df_yr <- import_pnadc_year(yr)
      if (!is.null(df_yr)) {
        saveRDS(df_yr, yr_cache, compress = "xz")
        message(sprintf("  Ano %d: salvo em cache.", yr))
      } else {
        message(sprintf("  Ano %d: falhou — será ignorado.", yr))
      }
      pnadc_list[[as.character(yr)]] <- df_yr
    }
  }

  anos_ok   <- Filter(Negate(is.null), pnadc_list)
  anos_fail <- names(Filter(is.null, pnadc_list))
  if (length(anos_fail) > 0)
    warning("Anos não importados: ", paste(anos_fail, collapse = ", "))

  pnadc_anual <- bind_rows(anos_ok)
  rm(pnadc_list, anos_ok); gc()   # libera cópias individuais antes de continuar

  if (length(anos_fail) == 0) {
    saveRDS(pnadc_anual, cache_file, compress = "xz")
    message("Cache consolidado salvo em: ", cache_file)
    yr_caches <- file.path(CACHE_DIR, sprintf("pnadc_%d.rds", PNADC_YEARS))
    file.remove(yr_caches[file.exists(yr_caches)])
    message("Caches individuais por ano removidos.")
  } else {
    message("Cache consolidado NÃO salvo — anos faltando: ",
            paste(anos_fail, collapse = ", "))
  }
}

message("01_importacao.R concluído.")
