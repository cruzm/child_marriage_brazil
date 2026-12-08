# =============================================================================
# sinasc_09_heterogeneidade.R
# O degrau aos 16 caiu mais onde a lei pesava mais?
# =============================================================================
#
# Ideia
#   Se a lei reduziu o casamento declarado, a queda deve aparecer onde o
#   casamento abaixo de 16 era mais comum antes dela ("dose").
#
# Doses por UF (padronizadas entre as 27 UFs, cada UF com o mesmo peso)
#   RC  casamentos registrados com noiva abaixo de 16 por 100 mil meninas de
#       13-15, 2012-2015 (Registro Civil e projeções IBGE 2024). Fonte
#       independente do SINASC.
#   SN  parcela de mães abaixo de 16 declaradas casadas, 2012-2014 (SINASC).
#       Com esta dose, o período antes da lei começa em 12/03/2015, para a
#       medida não usar os mesmos partos da estimativa (reversão à média).
#
# Estimadores (casada e união consensual)
#   1. Picchetti por grupo: diferença de RDs no terço de UFs com dose mais alta
#      e nas demais, e em Paraná e Mato Grosso do Sul (as UFs com mais registros
#      abaixo de 16 depois da lei); diferença entre grupos com variâncias somadas.
#   2. Grembi com dose contínua (h = 1 e 0,5): todos os termos do diff-in-disc
#      interagidos com a dose; o coeficiente de pos x abaixo x dose é a mudança
#      no degrau por DP de dose. Erro agrupado por UF e wild cluster bootstrap.
#
# Idade pelo calendário e definições iguais às do sinasc_07. Usa data.table.
#
# Entradas  data/cache/sinasc_maes_10a24.rds (sinasc_01); Registro Civil e
#           projeções (util_rc.R)
# Saídas    outputs/tab_sn09_dose.csv, tab_sn09_grupos.csv, tab_sn09_continuo.csv
# Opções    SINASC09_CACHE, SINASC09_OUT, SINASC09_B (padrão 9999),
#           SINASC09_DOSE_RC (csv uf, dose_rc_bruta, para teste sem o Registro Civil)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_rc.R"))
source(here::here("scripts", "util_sinasc.R"))
library(data.table)
library(fixest)
library(rdrobust)


# Parâmetros ----

ARQUIVO_MAES <- Sys.getenv("SINASC09_CACHE", file.path(CACHE_DIR, "sinasc_maes_10a24.rds"))
PASTA_SAIDA  <- Sys.getenv("SINASC09_OUT", OUT_DIR)
REPLICAS     <- as.integer(Sys.getenv("SINASC09_B", "9999"))
ARQUIVO_DOSE_RC <- Sys.getenv("SINASC09_DOSE_RC")
DESFECHOS    <- c(casada = "Married", consensual = "Consensual union")
INICIO_DOSE_SN <- as.Date("2015-03-12")
set.seed(20240101)


# Dados (como no sinasc_07) ----
# Começa em 2012-01-01 porque a dose SN usa os partos de 2012-2014.

partos <- carregar_maes_perto_do_corte(ARQUIVO_MAES, inicio = as.Date("2012-01-01"), folga = 0.1)
partos[, idade := idade_calendario(dtnasc, dtnascmae)]
partos <- partos[idade >= IDADE_DE_CORTE - 2 & idade < IDADE_DE_CORTE + 2]
partos[, `:=`(
  casada     = as.integer(estciv == 2L),
  consensual = as.integer(estciv == 5L),
  x          = IDADE_DE_CORTE - idade - 1e-9,
  r          = idade - IDADE_DE_CORTE,
  abaixo     = as.integer(idade < IDADE_DE_CORTE),
  pos        = as.integer(dtnasc >= DATA_DA_LEI),
  mes        = format(dtnasc, "%Y-%m")
)]
stopifnot(all(partos$uf %in% UF_COD))
message(sprintf("Partos de mães de 14-18 anos (calendário), 2012-2024: %d", nrow(partos)))


# Doses por UF ----

# SN: casadas entre as mães abaixo de 16 no parto, 2012-2014.
dose_sn <- partos[abaixo == 1L & dtnasc < as.Date("2015-01-01"),
                  .(dose_sn_bruta = mean(casada), n_sn = .N), by = uf]

# RC: casamentos abaixo de 16 por 100 mil meninas de 13-15, 2012-2015.
if (nzchar(ARQUIVO_DOSE_RC)) {
  dose_rc <- fread(ARQUIVO_DOSE_RC)
} else {
  casamentos <- as.data.table(carregar_rc())[
    ano %between% c(2012L, 2015L) & idade %in% c("u15", "15"), .(cas = sum(n)), by = uf]
  meninas <- as.data.table(pop_feminina())[
    ano %between% c(2012L, 2015L) & idade %between% c(13L, 15L), .(pop = sum(pop)), by = uf]
  dose_rc <- merge(casamentos, meninas, by = "uf", all.y = TRUE)
  dose_rc[is.na(cas), cas := 0]
  dose_rc <- dose_rc[, .(uf, dose_rc_bruta = 1e5 * cas / pop)]
}

dose <- merge(dose_sn, dose_rc, by = "uf")
stopifnot(nrow(dose) == 27L)
dose[, `:=`(dose_sn = as.numeric(scale(dose_sn_bruta)),
            dose_rc = as.numeric(scale(dose_rc_bruta)))]
dose[, `:=`(
  alto_sn = as.integer(frank(-dose_sn_bruta, ties.method = "first") <= 9L),  # terço superior
  alto_rc = as.integer(frank(-dose_rc_bruta, ties.method = "first") <= 9L),
  pr_ms   = as.integer(uf %in% c("PR", "MS"))
)]
fwrite(dose[order(-dose_rc_bruta)], file.path(PASTA_SAIDA, "tab_sn09_dose.csv"))
message(sprintf("Correlação entre as doses: %.2f", dose[, cor(dose_sn_bruta, dose_rc_bruta)]))

partos <- merge(partos, dose[, .(uf, dose_sn, dose_rc, alto_sn, alto_rc, pr_ms)], by = "uf")


# Picchetti por grupo de UFs ----

# tau de um grupo de UFs: RD depois menos RD antes.
tau_do_grupo <- function(dados, y) {
  rd_antes  <- rd_local(dados[pos == 0L], y)
  rd_depois <- rd_local(dados[pos == 1L], y)
  c(tau = rd_depois$bc - rd_antes$bc,
    se  = sqrt(rd_depois$se_rb^2 + rd_antes$se_rb^2),
    n   = rd_antes$n + rd_depois$n)
}

DIVISOES <- list(
  list(coluna = "alto_rc", rotulo = "RC dose, top third of states",     inicio = INICIO_DA_JANELA),
  list(coluna = "alto_sn", rotulo = "SINASC dose, top third of states", inicio = INICIO_DOSE_SN),
  list(coluna = "pr_ms",   rotulo = "Parana and Mato Grosso do Sul",    inicio = INICIO_DA_JANELA)
)

grupos <- rbindlist(lapply(DIVISOES, function(divisao) {
  rbindlist(lapply(names(DESFECHOS), function(y) {
    dados <- partos[dtnasc >= divisao$inicio]
    alto  <- tau_do_grupo(dados[get(divisao$coluna) == 1L], y)
    resto <- tau_do_grupo(dados[get(divisao$coluna) == 0L], y)
    diferenca <- alto[["tau"]] - resto[["tau"]]
    se_diferenca <- sqrt(alto[["se"]]^2 + resto[["se"]]^2)
    data.table(divisao = divisao$rotulo, desfecho = y,
               tau_alto = alto[["tau"]], se_alto = alto[["se"]], n_alto = alto[["n"]],
               tau_resto = resto[["tau"]], se_resto = resto[["se"]], n_resto = resto[["n"]],
               diferenca = diferenca, se_diferenca = se_diferenca,
               p = 2 * pnorm(-abs(diferenca / se_diferenca)))
  }))
}))
fwrite(grupos, file.path(PASTA_SAIDA, "tab_sn09_grupos.csv"))

message("\nPicchetti por grupo (p.p.):")
print(grupos[, .(divisao, desfecho, alto = round(100 * tau_alto, 2), resto = round(100 * tau_resto, 2),
                 dif = round(100 * diferenca, 2), ep_dif = round(100 * se_diferenca, 2), p = round(p, 3))])


# Grembi com dose contínua e wild cluster bootstrap ----
# Regressores: o diff-in-disc (abaixo, r, ar, pos x [abaixo, r, ar]) e cada
# termo vezes a dose (z_*). O testado é dose x pos x abaixo.

OUTROS <- c("abaixo", "r", "ar", "D_abaixo", "D_r", "D_ar",
            "z_abaixo", "z_r", "z_ar", "z_D", "z_D_r", "z_D_ar")

grembi_dose <- function(y, banda, coluna_dose, inicio) {
  dados <- partos[abs(r) < banda & dtnasc >= inicio]
  dados[, `:=`(w = 1 - abs(r) / banda, dz = get(coluna_dose))]
  dados[, `:=`(
    ar = abaixo * r, D_abaixo = pos * abaixo, D_r = pos * r, D_ar = pos * abaixo * r,
    z_abaixo = dz * abaixo, z_r = dz * r, z_ar = dz * abaixo * r, z_D = dz * pos,
    z_D_r = dz * pos * r, z_D_ar = dz * pos * abaixo * r,
    alvo = dz * pos * abaixo
  )]
  resultado <- p_wild_grembi(dados, y, "alvo", OUTROS, REPLICAS)
  data.table(desfecho = y, dose = coluna_dose, h = banda, coef = resultado$coef,
             se_cr1 = se(resultado$modelo)[["alvo"]], p_cr1 = pvalue(resultado$modelo)[["alvo"]],
             p_wild = resultado$p_wild,
             media_degrau_pos = coef(resultado$modelo)[["D_abaixo"]],  # degrau na dose média
             G = resultado$G, n = nrow(dados))
}

continuo <- rbindlist(lapply(names(DESFECHOS), function(y) rbind(
  grembi_dose(y, 1,   "dose_rc", INICIO_DA_JANELA),
  grembi_dose(y, 0.5, "dose_rc", INICIO_DA_JANELA),
  grembi_dose(y, 1,   "dose_sn", INICIO_DOSE_SN),
  grembi_dose(y, 0.5, "dose_sn", INICIO_DOSE_SN)
)))
fwrite(continuo, file.path(PASTA_SAIDA, "tab_sn09_continuo.csv"))

message("\nGrembi, pos x abaixo x dose (p.p. por DP de dose):")
print(continuo[, .(desfecho, dose, h, coef = round(100 * coef, 3), se = round(100 * se_cr1, 3),
                   p_cr1 = round(p_cr1, 3), p_wild = round(p_wild, 3), n)])

message("\nsinasc_09_heterogeneidade.R concluído.")
