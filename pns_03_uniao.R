# =============================================================================
# pns_03_uniao.R
# Monta o cache de união conjugal da PNS 2013 e 2019 (mulheres)
# =============================================================================
#
# O que faz
#   Baixa da PNS (pacote PNSIBGE) as variáveis de união das mulheres e grava
#   data/cache/pns_uniao_cache.rds, lido pelo pns_04 e pelo pns_05. Se o cache
#   já existe, só o carrega. Também grava a tabela "casada legalmente vs
#   qualquer união" de 2019, aos 13-18 anos.
#
# Variáveis
#   C011    estado civil legal (2013 e 2019): "Casado(a)", sem união consensual
#   C014    tipo da união atual (só 2019): casamento civil ou união estável
#   C018    se sabe a idade em que começou a viver com o primeiro cônjuge (2019)
#   C01801  essa idade (2019). É a idade da PRIMEIRA união, não da atual.
#   V0028   peso do domicílio, válido para todos os moradores. (V00281 é o peso
#           da pessoa selecionada, um por domicílio; não serve aqui.)
#
# A análise retroativa que este script fazia (idade de início por coorte só
# entre as que já se uniram) tinha o denominador errado e foi substituída pelo
# pns_04 e pelo pns_05. A versão antiga está em _archive/pns_03_uniao_completo_antigo.R.
#
# Entradas  API do IBGE (PNSIBGE), só se o cache não existir
# Saídas    data/cache/pns_uniao_cache.rds (e pns_uniao_2013.rds, pns_uniao_2019.rds);
#           outputs/pub2/tab_pns_uniao_legal_vs_qualquer_2019.csv
# =============================================================================

source(here::here("scripts", "00_setup.R"))
library(PNSIBGE)


# Parâmetros ----

ARQUIVO_CACHE <- file.path(CACHE_DIR, "pns_uniao_cache.rds")
PASTA_SAIDA   <- file.path(OUT_DIR, "pub2")
dir.create(PASTA_SAIDA, showWarnings = FALSE, recursive = TRUE)

VARIAVEIS_BASE <- c(
  "V0001",   # UF
  "C006",    # sexo
  "C008",    # idade
  "C00701",  # dia de nascimento
  "C00702",  # mês de nascimento
  "C00703",  # ano de nascimento
  "C009",    # cor ou raça
  "C011",    # estado civil legal
  "V0028",   # peso do domicílio
  "V00281"   # peso da pessoa selecionada
)
VARIAVEIS_2019 <- c(VARIAVEIS_BASE, "C014", "C018", "C01801")


# Importação ----

# Baixa uma edição da PNS e devolve as mulheres com peso válido. Grava um cache
# por edição para não baixar de novo.
importar_pns <- function(ano) {
  cache_ano <- file.path(CACHE_DIR, sprintf("pns_uniao_%d.rds", ano))
  if (file.exists(cache_ano)) {
    message(sprintf("  PNS %d: carregando do cache.", ano))
    return(readRDS(cache_ano))
  }

  message(sprintf("  PNS %d: baixando...", ano))
  variaveis <- if (ano == 2019L) VARIAVEIS_2019 else VARIAVEIS_BASE
  bruto <- tryCatch(
    get_pns(year = ano, vars = variaveis, design = FALSE),
    error = function(e) {
      warning(sprintf("PNS %d falhou: %s", ano, e$message))
      NULL
    }
  )
  if (is.null(bruto)) return(NULL)

  # As variáveis só de 2019 entram vazias em 2013, para empilhar as edições.
  for (coluna in c("C014", "C01801", "C018")) {
    if (!coluna %in% names(bruto)) bruto[[coluna]] <- NA_character_
  }

  mulheres <- bruto |>
    rename(uf = V0001, sexo = C006, idade = C008, nasc_dia = C00701, nasc_mes = C00702,
           nasc_ano = C00703, cor_raca = C009, estado_civil = C011,
           peso_domic = V0028, peso_indiv = V00281) |>
    mutate(
      Ano                  = ano,
      sexo                 = as.character(sexo),
      idade                = suppressWarnings(as.integer(as.character(idade))),
      estado_civil         = as.character(estado_civil),
      casado_legal         = as.integer(grepl("(?i)casad", estado_civil, perl = TRUE)),
      nasc_ano_n           = suppressWarnings(as.integer(as.character(nasc_ano))),
      tipo_uniao           = as.character(C014),
      age_inicio_uniao_fmt = as.character(C01801),
      inicio_sabe          = as.character(C018),
      age_inicio_uniao     = suppressWarnings(as.numeric(age_inicio_uniao_fmt)),
      # Em união: tipo de união informado; em 2013, quem é casada legalmente.
      em_uniao = case_when(
        !is.na(tipo_uniao) & !grepl("(?i)ignor", tipo_uniao, perl = TRUE) ~ 1L,
        is.na(tipo_uniao) & casado_legal == 1L ~ 1L,
        TRUE ~ 0L
      ),
      tipo_uniao_cat = case_when(
        grepl("(?i)civil", tipo_uniao, perl = TRUE) ~ "Casamento civil",
        grepl("(?i)est.vel|consensual|conviv", tipo_uniao, perl = TRUE) ~ "União estável",
        casado_legal == 1L & is.na(tipo_uniao) ~ "Casado(a) [2013]",
        TRUE ~ NA_character_
      ),
      uniao_menor18 = as.integer(!is.na(age_inicio_uniao) & age_inicio_uniao < 18),
      uniao_menor16 = as.integer(!is.na(age_inicio_uniao) & age_inicio_uniao < 16)
    ) |>
    filter(grepl("(?i)mulher|femin", sexo, perl = TRUE), !is.na(peso_domic)) |>
    select(Ano, uf, sexo, idade, nasc_ano_n, cor_raca, estado_civil, casado_legal,
           tipo_uniao, tipo_uniao_cat, em_uniao, age_inicio_uniao, inicio_sabe,
           uniao_menor18, uniao_menor16, peso_domic, peso_indiv)

  message(sprintf("  PNS %d: %d mulheres.", ano, nrow(mulheres)))
  saveRDS(mulheres, cache_ano, compress = "xz")
  mulheres
}

if (file.exists(ARQUIVO_CACHE)) {
  message("Carregando o cache de união já existente...")
  pns_uniao <- readRDS(ARQUIVO_CACHE)
} else {
  pns_uniao <- map(c(2013L, 2019L), importar_pns) |> compact() |> list_rbind()
  saveRDS(pns_uniao, ARQUIVO_CACHE, compress = "xz")
  message(sprintf("Cache gravado: %d linhas, edições %s",
                  nrow(pns_uniao), paste(sort(unique(pns_uniao$Ano)), collapse = ", ")))
}


# Casada legalmente vs qualquer união, 13-18 anos, 2019 ----

legal_vs_qualquer <- pns_uniao |>
  filter(Ano == 2019L, between(idade, 13L, 18L)) |>
  group_by(Age = idade) |>
  summarise(
    N_sample           = n(),
    Pct_legal_marriage = weighted.mean(casado_legal, peso_domic, na.rm = TRUE) * 100,
    Pct_any_union      = weighted.mean(em_uniao, peso_domic, na.rm = TRUE) * 100,
    Diff_pp            = Pct_any_union - Pct_legal_marriage,
    .groups = "drop"
  )
write_csv(legal_vs_qualquer, file.path(PASTA_SAIDA, "tab_pns_uniao_legal_vs_qualquer_2019.csv"))
print(legal_vs_qualquer)

message("\npns_03_uniao.R concluído.")
