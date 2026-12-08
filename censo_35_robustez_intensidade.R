# =============================================================================
# censo_35_robustez_intensidade.R
# Robustez do modelo regional do Censo: efeitos fixos saturados, erro de medida
# da intensidade, dose de casamento civil e inferência com poucos grupos
# =============================================================================
#
# Estimando
#   Mudança 2010-2022 na união das idades expostas (13-18, ou só 13-15) contra
#   20-30, por DP de intensidade pré-lei (tripla diferença, Le et al. 2024).
#   A lei é nacional: a intensidade mede o quanto ela poderia pegar. O
#   coeficiente só é efeito causal sob tendências paralelas "fortes" entre
#   níveis de intensidade (Callaway, Goodman-Bacon e Sant'Anna 2024).
#
# Partes
#   A. Efeitos fixos saturados (microrregião x idade, microrregião x ano,
#      idade x ano), com e sem controles; resumo 13-18 e 13-15 contra 20-30;
#      estudo de evento. Linear e Poisson; erro agrupado por microrregião.
#   B. Erro de medida da intensidade. A intensidade B vem da amostra de 2000,
#      com mediana de 21 uniões aos 13-15 por microrregião, o que atenua o
#      coeficiente. Com as duas metades dos domicílios (Z0, Z1), cada metade
#      instrumenta a outra (ORIV; Gillen, Snowberg e Yariv 2019). A
#      confiabilidade cov(Z0, Z1) / var(Z) corrige o Poisson de forma aproximada.
#   C. Dose de casamento civil: parcela das meninas de 13-15 em casamento civil
#      em 2000, por UF. Desfechos: casamento civil e, para comparar, união
#      consensual. Com 27 UFs: p-valor por bootstrap de escore e por permutação.
#   D. Contrastes da equação do censo_31 com bootstrap de escore por UF.
#
# Usa data.table (exceção do guia de estilo).
#
# Entradas  painel 13-30 (censo_07), intensidade e controles (censo_23),
#           Censo 2000 (parquet do censobr)
# Saídas    outputs/tab_ce35_saturado.csv, _evento, _oriv, _dose_civil,
#           _contrastes, _amostra
# Opções    CENSO35_PAINEL, CENSO35_INT, CENSO35_2000 (rds de teste), CENSO35_OUT,
#           CENSO35_B (réplicas do bootstrap, padrão 9999)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_microrregiao.R"))
source(here::here("scripts", "util_inferencia.R"))
source(here::here("scripts", "util_censo.R"))
library(fixest)
library(data.table)


# Parâmetros ----

ARQUIVO_PAINEL <- Sys.getenv("CENSO35_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO35_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO35_2000", "")
PASTA_SAIDA    <- Sys.getenv("CENSO35_OUT", OUT_DIR)
REPLICAS       <- as.integer(Sys.getenv("CENSO35_B", "9999"))
PERMUTACOES    <- 999L
IDADE_REFERENCIA <- "20"
CONTROLES <- c("urbanizacao_z", "log_renda_pc_z", "escol_mulheres_z")
FAMILIAS  <- c("LPM", "Poisson")
set.seed(20240101)

for (arquivo in c(ARQUIVO_PAINEL, ARQUIVO_INT)) {
  if (!file.exists(arquivo)) stop("Arquivo não encontrado: ", arquivo)
}

etapas <- list()
registrar <- function(rotulo, n) etapas[[length(etapas) + 1]] <<- data.table(etapa = rotulo, n = n)


# Células microrregião x idade x ano, 2010 e 2022 ----

painel <- as.data.table(readRDS(ARQUIVO_PAINEL))
registrar("Painel 2010/2022, 13-30 anos", nrow(painel))
painel <- painel[feminino == 1L]
registrar("Meninas e mulheres", nrow(painel))
registrar("  sem microrregião (descartadas)", painel[is.na(cod_micro), .N])
painel <- painel[!is.na(cod_micro)]
painel[, `:=`(civil      = as.integer(em_uniao == 1L & natureza %in% 1:2),
              consensual = as.integer(em_uniao == 1L & natureza == 4L))]

celulas <- painel[, .(uniao      = sum(peso * em_uniao) / sum(peso),
                      civil      = sum(peso * civil) / sum(peso),
                      consensual = sum(peso * consensual) / sum(peso),
                      peso       = sum(peso),
                      n_ind      = .N),
                  by = .(cod_micro, uf, idade, ano)]
rm(painel)
invisible(gc())
stopifnot(!anyDuplicated(celulas[, .(cod_micro, idade, ano)]))  # cada microrregião numa só UF

intensidade <- as.data.table(readRDS(ARQUIVO_INT))[, c("cod_micro", "int_B", "int_B_z", CONTROLES), with = FALSE]
celulas <- merge(celulas, intensidade, by = "cod_micro", all.x = TRUE)
registrar("Células com intensidade B", celulas[!is.na(int_B_z), .N])
celulas[, `:=`(
  post    = as.integer(ano == 2022L),
  exposto = fifelse(idade <= 18L, 1L, fifelse(idade >= 20L, 0L, NA_integer_)),  # 13-18 vs 20-30
  e1315   = fifelse(idade <= 15L, 1L, fifelse(idade >= 20L, 0L, NA_integer_)),  # 13-15 vs 20-30
  idade_f = relevel(factor(idade), ref = IDADE_REFERENCIA)
)]


# Censo 2000: intensidade por metade e dose de casamento civil por UF ----

pessoas_2000 <- if (nzchar(ARQUIVO_2000)) {
  as.data.table(readRDS(ARQUIVO_2000))
} else {
  as.data.table(ler_parquet_2000(c("code_muni", "V0300", "P001", "V0401", "V4752", "V0436", "V0437")))
}
pessoas_2000 <- pessoas_2000[as.integer(V0401) == 2L & as.integer(V4752) %in% 13:30,
                             .(cod_mun  = as.integer(code_muni),
                               half     = as.integer(as.numeric(V0300) %% 2),
                               peso     = as.numeric(P001),
                               idade    = as.integer(V4752),
                               conviv   = as.integer(V0436),
                               natureza = as.integer(V0437))]
registrar("Censo 2000, mulheres 13-30", nrow(pessoas_2000))
registrar("  sem resposta de convivência (fora)", pessoas_2000[is.na(conviv), .N])
pessoas_2000 <- pessoas_2000[!is.na(peso) & !is.na(conviv) & !is.na(cod_mun)]
pessoas_2000[, `:=`(
  uniao      = as.integer(conviv == 1L),
  civil      = as.integer(conviv == 1L & natureza %in% 1:2),
  consensual = as.integer(conviv == 1L & natureza == 4L),
  uf         = uf_to_sigla(substr(as.character(cod_mun), 1, 2))
)]
pessoas_2000 <- merge(pessoas_2000, as.data.table(carregar_mapa_microrregiao())[, .(cod_mun, cod_micro)],
                      by = "cod_mun", all.x = TRUE)

# Intensidade B em cada metade dos domicílios (mesma fórmula do censo_23)
metades <- dcast(
  pessoas_2000[idade <= 15L & !is.na(cod_micro),
               .(intB = sum(peso * uniao * (16 - idade)) / sum(peso)), by = .(cod_micro, half)],
  cod_micro ~ half, value.var = "intB"
)
setnames(metades, c("0", "1"), c("Z0", "Z1"))
metades <- merge(metades, intensidade[, .(cod_micro, int_B)], by = "cod_micro")[!is.na(Z0) & !is.na(Z1)]

covariancia_metades <- cov(metades$Z0, metades$Z1)
confiabilidade <- c(
  corr_metades     = cor(metades$Z0, metades$Z1),
  confiab_metade   = covariancia_metades / mean(c(var(metades$Z0), var(metades$Z1))),
  confiab_completa = covariancia_metades / var(metades$int_B),
  dp_completa      = sd(metades$int_B),
  dp_verdadeira    = sqrt(max(covariancia_metades, 0))
)
message("Confiabilidade da intensidade B:")
print(round(confiabilidade, 3))

# Dose por UF: parcela das meninas de 13-15 em casamento civil em 2000
dose_civil <- pessoas_2000[idade <= 15L, .(civil_1315 = sum(peso * civil) / sum(peso), casos = sum(civil)), by = uf]
dose_civil[, dose_civil_z := as.numeric(scale(civil_1315))]


# Funções ----

ajustar <- function(formula, dados, familia, cluster = "cod_micro") {
  formula <- as.formula(formula)
  agrupamento <- as.formula(paste0("~", cluster))
  tryCatch(
    if (familia == "LPM") {
      feols(formula, data = dados, weights = ~peso, cluster = agrupamento, notes = FALSE)
    } else {
      fepois(formula, data = dados, weights = ~peso, cluster = agrupamento, notes = FALSE)
    },
    error = function(e) {
      warning(familia, ": ", conditionMessage(e))
      NULL
    }
  )
}

# Uma linha com o coeficiente `termo` e os rótulos passados em `...`.
linha_do_termo <- function(modelo, termo, ...) {
  if (is.null(modelo) || !termo %in% names(coef(modelo))) return(NULL)
  data.table(..., termo, estimativa = coef(modelo)[[termo]], erro_padrao = se(modelo)[[termo]],
             valor_p = pvalue(modelo)[[termo]], n_celulas = nobs(modelo))
}

# Bootstrap de escore por grupo (Kline e Santos 2012), pesos de Webb, para o
# linear e o Poisson ponderados. Estima o modelo restrito (sem `testado`),
# projeta `testado` fora dos efeitos fixos e dos `outros` (pesos w no linear,
# w x ajustado no Poisson), soma o escore w x (y - ajustado) por grupo e
# compara a estatística observada com as réplicas.
p_bootstrap_escore_ponderado <- function(dados, desfecho, testado, outros = character(), efeitos_fixos,
                                         familia, cluster, B = REPLICAS) {
  lado_direito <- if (length(outros)) paste(outros, collapse = " + ") else "1"
  formula_restrita <- as.formula(sprintf("%s ~ %s | %s", desfecho, lado_direito, efeitos_fixos))
  restrito <- if (familia == "LPM") {
    feols(formula_restrita, data = dados, weights = ~peso, notes = FALSE)
  } else {
    fepois(formula_restrita, data = dados, weights = ~peso, notes = FALSE)
  }
  usadas <- dados[obs(restrito)]
  ajustados <- fitted(restrito)
  peso_projecao <- if (familia == "LPM") usadas$peso else usadas$peso * ajustados

  termos_fe <- strsplit(efeitos_fixos, "\\s*\\+\\s*")[[1]]
  fatores_fe <- as.data.frame(lapply(termos_fe, function(termo) {
    do.call(paste, c(lapply(strsplit(termo, "\\^")[[1]], function(coluna) usadas[[coluna]]), sep = "_"))
  }))
  sem_fe <- fixest::demean(as.matrix(usadas[, c(testado, outros), with = FALSE]), f = fatores_fe,
                           weights = peso_projecao)
  testado_residual <- if (length(outros)) {
    lm.wfit(sem_fe[, outros, drop = FALSE], sem_fe[, testado], peso_projecao)$residuals
  } else {
    sem_fe[, testado]
  }

  escore <- rowsum(usadas$peso * testado_residual * (usadas[[desfecho]] - ajustados), usadas[[cluster]])[, 1]
  t_observado <- sum(escore) / sqrt(sum(escore^2))
  sorteio <- matrix(sample(PESOS_WEBB, length(escore) * B, replace = TRUE), length(escore), B)
  t_replicas <- colSums(sorteio * escore) / sqrt(colSums(sorteio^2 * escore^2))
  c(t_escore = t_observado, p_boot = mean(abs(t_replicas) >= abs(t_observado)), G = length(escore))
}

EF_SATURADOS <- "cod_micro^idade + cod_micro^ano + idade^ano"
TERMOS_CONTROLES <- paste(sprintf("%s:exposto:post", CONTROLES), collapse = " + ")


# A. Efeitos fixos saturados ----

com_intensidade <- celulas[!is.na(int_B_z)]
com_intensidade[, `:=`(post_int       = post * int_B_z,
                       exp_post_int   = exposto * post * int_B_z,
                       e1315_post_int = e1315 * post * int_B_z)]
com_controles <- com_intensidade[complete.cases(com_intensidade[, ..CONTROLES])]

saturado <- list()
evento <- list()
for (familia in FAMILIAS) {
  for (y in c("uniao", "civil", "consensual")) {
    saturado[[length(saturado) + 1]] <- linha_do_termo(
      ajustar(sprintf("%s ~ exp_post_int | %s", y, EF_SATURADOS), com_intensidade[!is.na(exposto)], familia),
      "exp_post_int", familia = familia, desfecho = y, espec = "13-18 vs 20-30, saturated FE")
    saturado[[length(saturado) + 1]] <- linha_do_termo(
      ajustar(sprintf("%s ~ exp_post_int + %s | %s", y, TERMOS_CONTROLES, EF_SATURADOS),
              com_controles[!is.na(exposto)], familia),
      "exp_post_int", familia = familia, desfecho = y, espec = "13-18 vs 20-30, saturated FE + controls")
    saturado[[length(saturado) + 1]] <- linha_do_termo(
      ajustar(sprintf("%s ~ e1315_post_int | %s", y, EF_SATURADOS), com_intensidade[!is.na(e1315)], familia),
      "e1315_post_int", familia = familia, desfecho = y, espec = "13-15 vs 20-30, saturated FE")

    if (y == "uniao") {
      modelo <- ajustar(sprintf("uniao ~ i(idade_f, post_int, ref = '%s') | %s", IDADE_REFERENCIA, EF_SATURADOS),
                        com_intensidade, familia)
      if (!is.null(modelo)) {
        coefs <- as.data.table(coeftable(modelo), keep.rownames = "termo")
        evento[[length(evento) + 1]] <- coefs[, .(familia = familia,
                                                  idade = as.integer(sub("^idade_f::([0-9]+):.*$", "\\1", termo)),
                                                  estimativa = Estimate, erro_padrao = `Std. Error`)]
      }
    }
  }
}
saturado <- rbindlist(saturado)
evento <- rbindlist(evento)
fwrite(saturado, file.path(PASTA_SAIDA, "tab_ce35_saturado.csv"))
fwrite(evento,   file.path(PASTA_SAIDA, "tab_ce35_evento.csv"))


# B. Erro de medida: ORIV e correção pela confiabilidade ----

com_metades <- merge(celulas, metades[, .(cod_micro, Z0, Z1)], by = "cod_micro")[!is.na(exposto)]
for (k in c("int_B", "Z0", "Z1")) com_metades[, (paste0("ep_", k)) := exposto * post * get(k)]

# ORIV: duas cópias empilhadas; em cada uma, uma metade é o regressor e a
# outra o instrumento.
empilhado <- rbind(
  com_metades[, .(cod_micro, idade, ano, uniao, peso, copia = 0L, endog = ep_Z0, inst = ep_Z1)],
  com_metades[, .(cod_micro, idade, ano, uniao, peso, copia = 1L, endog = ep_Z1, inst = ep_Z0)]
)
EF_EMPILHADO <- "cod_micro^idade^copia + cod_micro^ano^copia + idade^ano^copia"

ols_completa <- feols(as.formula(sprintf("uniao ~ ep_int_B | %s", EF_SATURADOS)),
                      data = com_metades, weights = ~peso, cluster = ~cod_micro)
ols_metade   <- feols(as.formula(sprintf("uniao ~ ep_Z0 | %s", EF_SATURADOS)),
                      data = com_metades, weights = ~peso, cluster = ~cod_micro)
oriv_modelo  <- feols(as.formula(sprintf("uniao ~ 1 | %s | endog ~ inst", EF_EMPILHADO)),
                      data = empilhado, weights = ~peso, cluster = ~cod_micro)
F_primeiro_estagio <- tryCatch({
  estatisticas <- unlist(fitstat(oriv_modelo, "ivf1"))
  unname(estatisticas[grep("stat$", names(estatisticas))][1])
}, error = function(e) NA_real_)

oriv <- rbind(
  data.table(metodo = "OLS, full-sample intensity",
             coef_bruto = coef(ols_completa)[[1]], ep_bruto = se(ols_completa)[[1]]),
  data.table(metodo = "OLS, half-sample intensity (Z0)",
             coef_bruto = coef(ols_metade)[[1]], ep_bruto = se(ols_metade)[[1]]),
  data.table(metodo = "ORIV, each half instruments the other",
             coef_bruto = coef(oriv_modelo)[["fit_endog"]], ep_bruto = se(oriv_modelo)[["fit_endog"]])
)
# Por DP da intensidade medida (amostra inteira) e por DP da intensidade verdadeira
oriv[, `:=`(
  por_dp_medida      = coef_bruto * confiabilidade[["dp_completa"]],
  ep_dp_medida       = ep_bruto * confiabilidade[["dp_completa"]],
  por_dp_verdadeira  = coef_bruto * confiabilidade[["dp_verdadeira"]],
  ep_dp_verdadeira   = ep_bruto * confiabilidade[["dp_verdadeira"]],
  F_primeiro_estagio = c(NA, NA, F_primeiro_estagio)
)]

# Poisson: correção aproximada, coeficiente / confiabilidade (exata só no linear)
poisson_completa <- fepois(as.formula(sprintf("uniao ~ ep_int_B | %s", EF_SATURADOS)),
                           data = com_metades, weights = ~peso, cluster = ~cod_micro)
oriv <- rbind(oriv, data.table(
  metodo     = c("Poisson, full-sample intensity", "Poisson, divided by reliability (approx.)"),
  coef_bruto = c(coef(poisson_completa)[[1]], coef(poisson_completa)[[1]] / confiabilidade[["confiab_completa"]]),
  ep_bruto   = c(se(poisson_completa)[[1]], se(poisson_completa)[[1]] / confiabilidade[["confiab_completa"]])
), fill = TRUE)
oriv[metodo %like% "^Poisson", `:=`(por_dp_medida = coef_bruto * confiabilidade[["dp_completa"]],
                                    ep_dp_medida = ep_bruto * confiabilidade[["dp_completa"]])]
oriv[, names(confiabilidade) := as.list(confiabilidade)]
fwrite(oriv, file.path(PASTA_SAIDA, "tab_ce35_oriv.csv"))


# C. Dose de casamento civil por UF ----

por_uf <- celulas[, .(civil      = sum(peso * civil) / sum(peso),
                      consensual = sum(peso * consensual) / sum(peso),
                      uniao      = sum(peso * uniao) / sum(peso),
                      peso       = sum(peso)),
                  by = .(uf, idade, ano)]
por_uf <- merge(por_uf, dose_civil[, .(uf, dose_civil_z)], by = "uf")
por_uf[, `:=`(post    = as.integer(ano == 2022L),
              exposto = fifelse(idade <= 18L, 1L, fifelse(idade >= 20L, 0L, NA_integer_)),
              e1315   = fifelse(idade <= 15L, 1L, fifelse(idade >= 20L, 0L, NA_integer_)))]
EF_UF <- "uf^idade + uf^ano + idade^ano"

resultado_dose <- list()
for (grupo in c("exposto", "e1315")) {
  for (familia in FAMILIAS) {
    for (y in c("civil", "consensual")) {
      dados <- por_uf[!is.na(get(grupo))][, xdose := get(grupo) * post * dose_civil_z]
      if (familia == "LPM") dados[, (y) := 100 * get(y)]  # linear em p.p.
      formula <- sprintf("%s ~ xdose | %s", y, EF_UF)
      modelo <- ajustar(formula, dados, familia, cluster = "uf")
      if (is.null(modelo)) next

      bootstrap <- p_bootstrap_escore_ponderado(dados, y, "xdose", efeitos_fixos = EF_UF,
                                                familia = familia, cluster = "uf")

      # Permutação: sorteia a dose entre as UFs
      doses <- unique(dados[, .(uf, dose_civil_z)])
      permutados <- vapply(seq_len(PERMUTACOES), function(b) {
        sorteada <- setNames(sample(doses$dose_civil_z), doses$uf)
        dados_permutados <- copy(dados)[, xdose := get(grupo) * post * sorteada[uf]]
        modelo_permutado <- if (familia == "LPM") {
          feols(as.formula(formula), dados_permutados, weights = ~peso, notes = FALSE)
        } else {
          fepois(as.formula(formula), dados_permutados, weights = ~peso, notes = FALSE)
        }
        coef(modelo_permutado)[["xdose"]]
      }, numeric(1))

      resultado_dose[[length(resultado_dose) + 1]] <- data.table(
        grupo = if_else(grupo == "exposto", "13-18 vs 20-30", "13-15 vs 20-30"),
        familia = familia, desfecho = y,
        estimativa = coef(modelo)[["xdose"]], ep_cr1 = se(modelo)[["xdose"]], p_cr1 = pvalue(modelo)[["xdose"]],
        p_boot = bootstrap[["p_boot"]], p_perm = mean(abs(permutados) >= abs(coef(modelo)[["xdose"]])),
        G = bootstrap[["G"]])
    }
  }
}
resultado_dose <- rbindlist(resultado_dose)
fwrite(resultado_dose, file.path(PASTA_SAIDA, "tab_ce35_dose_civil.csv"))


# D. Contrastes da equação do censo_31 com bootstrap de escore ----

celulas_2000_uf <- pessoas_2000[idade <= 23L, .(civil      = sum(peso * civil) / sum(peso),
                                                consensual = sum(peso * consensual) / sum(peso),
                                                peso       = sum(peso)),
                                by = .(uf, idade)][, ano := 2000L]
celulas_2010_2022_uf <- celulas[idade <= 23L, .(civil      = sum(peso * civil) / sum(peso),
                                                consensual = sum(peso * consensual) / sum(peso),
                                                peso       = sum(peso)),
                                by = .(uf, idade, ano)]
tres_censos <- rbind(celulas_2000_uf, celulas_2010_2022_uf, use.names = TRUE)

CONTRASTES <- list(`13-15 vs 16-17` = list(t = 13:15, c = 16:17), `15 vs 16` = list(t = 15L, c = 16L))
contrastes <- list()
for (nome in names(CONTRASTES)) {
  for (familia in FAMILIAS) {
    idades <- CONTRASTES[[nome]]
    dados <- tres_censos[idade %in% c(idades$t, idades$c)]
    dados[, trat := as.integer(idade %in% idades$t)]
    dados[, `:=`(t_00 = trat * (ano == 2000L), t_22 = trat * (ano == 2022L))]

    for (y in c("civil", "consensual")) {
      dados_y <- copy(dados)
      if (familia == "LPM") dados_y[, (y) := 100 * get(y)]
      modelo <- ajustar(sprintf("%s ~ t_00 + t_22 | uf^idade + uf^ano", y), dados_y, familia, cluster = "uf")
      if (is.null(modelo)) next
      bootstrap <- p_bootstrap_escore_ponderado(dados_y, y, "t_22", outros = "t_00", efeitos_fixos = "uf^idade + uf^ano",
                                                familia = familia, cluster = "uf")
      contrastes[[length(contrastes) + 1]] <- data.table(
        contraste = nome, familia = familia, desfecho = y, estimativa = coef(modelo)[["t_22"]],
        ep_cr1 = se(modelo)[["t_22"]], p_cr1 = pvalue(modelo)[["t_22"]], p_boot = bootstrap[["p_boot"]])
    }

    # Civil menos consensual: empilha os dois tipos
    empilhado <- rbind(dados[, .(uf, idade, ano, t_00, t_22, peso, y = civil, tipo = "civil")],
                       dados[, .(uf, idade, ano, t_00, t_22, peso, y = consensual, tipo = "consensual")])
    if (familia == "LPM") empilhado[, y := 100 * y]
    empilhado[, `:=`(c_00 = (tipo == "civil") * t_00, c_22 = (tipo == "civil") * t_22)]
    modelo <- ajustar("y ~ t_00 + t_22 + c_00 + c_22 | tipo^uf^idade + tipo^uf^ano", empilhado, familia, cluster = "uf")
    if (!is.null(modelo)) {
      bootstrap <- p_bootstrap_escore_ponderado(empilhado, "y", "c_22", outros = c("t_00", "t_22", "c_00"),
                                                efeitos_fixos = "tipo^uf^idade + tipo^uf^ano",
                                                familia = familia, cluster = "uf")
      contrastes[[length(contrastes) + 1]] <- data.table(
        contraste = nome, familia = familia, desfecho = "civil minus consensual",
        estimativa = coef(modelo)[["c_22"]], ep_cr1 = se(modelo)[["c_22"]], p_cr1 = pvalue(modelo)[["c_22"]],
        p_boot = bootstrap[["p_boot"]])
    }
  }
}
contrastes <- rbindlist(contrastes)
fwrite(contrastes, file.path(PASTA_SAIDA, "tab_ce35_contrastes.csv"))

etapas <- rbindlist(etapas)
fwrite(etapas, file.path(PASTA_SAIDA, "tab_ce35_amostra.csv"))
print(etapas)

message("\ncenso_35_robustez_intensidade.R concluído.")
