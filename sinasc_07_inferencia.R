# =============================================================================
# sinasc_07_inferencia.R
# Diff-in-disc aos 16 anos: estimativa principal, validade e inferência
# =============================================================================
#
# Estimando
#   tau = mudança no degrau aos 16 (abaixo - acima) depois da Lei 13.811/2019,
#   em p.p., para casada e união consensual declaradas no parto. Sem a lei, o
#   degrau aos 16 seria o mesmo depois de 2019. As mães antes e depois são
#   outras (corte transversal repetido), então var(tau) = soma das variâncias.
#
# O que faz
#   1. Idade pelo calendário (aniversário exato), e não dias / 365,25.
#   2. Diferença de RDs (Picchetti): principal; agrupado por UF com as mesmas
#      bandas; sem o primeiro ano depois da lei; "depois" pela concepção (só
#      gestações que começaram depois da lei, porque no primeiro ano ainda pode
#      haver casamentos feitos na gravidez, antes da lei).
#      Concepção = parto - semanas de gestação + 14 dias.
#   3. Degraus por ano com a mesma banda, Wald, c2, limites [tau ± c2] e com
#      erro amostral; efeito mínimo detectável (80%, 5%).
#   4. Densidade de partos aos 16, antes e depois (rddensity; sem o pacote,
#      contagens por semana de idade com Poisson de cada lado).
#   5. Grembi (OLS, h = 1 e 0,5) com wild cluster bootstrap por UF.
#
# Usa data.table (exceção do guia de estilo).
#
# Entradas  data/cache/sinasc_maes_10a24.rds (sinasc_01)
# Saídas    outputs/tab_sn07_amostra.csv, _picchetti, _anos, _limites,
#           _densidade, _wild
# Opções    SINASC07_CACHE, SINASC07_OUT, SINASC07_B (réplicas; padrão 9999)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_sinasc.R"))
library(data.table)
library(fixest)
library(rdrobust)


# Parâmetros ----

ARQUIVO_MAES <- Sys.getenv("SINASC07_CACHE", file.path(CACHE_DIR, "sinasc_maes_10a24.rds"))
PASTA_SAIDA  <- Sys.getenv("SINASC07_OUT", OUT_DIR)
REPLICAS     <- as.integer(Sys.getenv("SINASC07_B", "9999"))
DESFECHOS    <- c(casada = "Married", consensual = "Consensual union")
set.seed(20240101)


# Amostra, com o número de partos em cada etapa ----

etapas <- list()
registrar <- function(dados, rotulo) {
  etapas[[length(etapas) + 1]] <<- data.table(etapa = rotulo, n = nrow(dados))
  dados
}

maes <- readRDS(ARQUIVO_MAES)
setDT(maes)
partos <- registrar(maes, "Cache: mães de 10-24 anos (IDADEMAE)")
partos <- registrar(partos[dtnasc >= INICIO_DA_JANELA], "Partos a partir de 12/03/2012")
partos <- registrar(partos[!is.na(dtnascmae)], "Com data de nascimento da mãe")
partos <- registrar(partos[!is.na(estciv) & estciv != 9L], "Com estado civil (sem ignorado)")
rm(maes)
invisible(gc())

# A idade pelo calendário é lenta; antes, um filtro largo por dias / 365,25.
partos[, idade_dias := as.numeric(dtnasc - dtnascmae) / 365.25]
partos <- partos[idade_dias > IDADE_DE_CORTE - 2.1 & idade_dias < IDADE_DE_CORTE + 2.1]
partos[, idade := idade_calendario(dtnasc, dtnascmae)]
message(sprintf("Idade pelo calendário x dias/365,25: lados diferentes do corte em %d partos.",
                partos[(idade < IDADE_DE_CORTE) != (idade_dias < IDADE_DE_CORTE), .N]))
partos <- registrar(partos[idade >= IDADE_DE_CORTE - 2 & idade < IDADE_DE_CORTE + 2],
                    "Idade no parto de 14 a 18 (calendário)")

partos[, `:=`(
  casada     = as.integer(estciv == 2L),
  consensual = as.integer(estciv == 5L),
  x          = IDADE_DE_CORTE - idade - 1e-9,  # lado direito do rdrobust = abaixo de 16
  r          = idade - IDADE_DE_CORTE,
  abaixo     = as.integer(idade < IDADE_DE_CORTE),
  pos        = as.integer(dtnasc >= DATA_DA_LEI),
  ano_lei    = floor(as.numeric(dtnasc - DATA_DA_LEI) / 365.25),
  dtconc     = dtnasc - 7L * semanas + 14L,
  mes        = format(dtnasc, "%Y-%m"),
  ufn        = as.integer(factor(uf))
)]

etapas <- rbindlist(etapas)
fwrite(etapas, file.path(PASTA_SAIDA, "tab_sn07_amostra.csv"))
print(etapas)


# Diferença de RDs (Picchetti) ----

# tau = RD depois - RD antes, com correção de viés e erro robusto.
diferenca_de_rds <- function(espec, antes, depois, desfecho, banda_antes = NULL,
                             banda_depois = NULL, cluster = FALSE) {
  rd_antes  <- rd_local(antes, desfecho, banda_antes, cluster)
  rd_depois <- rd_local(depois, desfecho, banda_depois, cluster)
  tau <- rd_depois$bc - rd_antes$bc
  se  <- sqrt(rd_depois$se_rb^2 + rd_antes$se_rb^2)
  data.table(espec, desfecho = desfecho, tau, se, ic_inf = tau - 1.96 * se, ic_sup = tau + 1.96 * se,
             p = 2 * pnorm(-abs(tau / se)), mde_80 = 2.8 * se,
             h_antes = rd_antes$h, h_depois = rd_depois$h, n_antes = rd_antes$n, n_depois = rd_depois$n)
}

antes            <- partos[pos == 0]
depois           <- partos[pos == 1]
depois_sem_ano_0 <- partos[pos == 1 & ano_lei >= 1]
depois_concepcao <- partos[pos == 1 & !is.na(semanas) & dtconc >= DATA_DA_LEI]
message(sprintf("Depois da lei: %d partos; %d sem o ano 0; %d com concepção depois da lei.",
                nrow(depois), nrow(depois_sem_ano_0), nrow(depois_concepcao)))

picchetti <- rbindlist(lapply(names(DESFECHOS), function(y) {
  principal <- diferenca_de_rds("Main, calendar age, MSE-optimal h", antes, depois, y)
  rbind(
    principal,
    diferenca_de_rds("Clustered by state, same bandwidths", antes, depois, y,
                     banda_antes = principal$h_antes, banda_depois = principal$h_depois, cluster = TRUE),
    diferenca_de_rds("Excluding year 0 after the law", antes, depois_sem_ano_0, y),
    diferenca_de_rds("Post = conception after the law", antes, depois_concepcao, y),
    diferenca_de_rds("Post = conception after the law, clustered", antes, depois_concepcao, y, cluster = TRUE)
  )
}))
fwrite(picchetti, file.path(PASTA_SAIDA, "tab_sn07_picchetti.csv"))

message("\nPicchetti, em p.p.:")
print(picchetti[, .(espec, desfecho, tau = round(100 * tau, 3), se = round(100 * se, 3),
                    p = round(p, 3), mde = round(100 * mde_80, 2))])


# Degraus por ano, Wald, c2 e limites ----
# Mesma banda em todos os anos: a ótima do período antes da lei, por desfecho.

banda_comum <- sapply(names(DESFECHOS), function(y) rd_local(antes, y)$h)

degraus_por_ano <- rbindlist(lapply(names(DESFECHOS), function(y) {
  rbindlist(lapply(sort(unique(partos$ano_lei)), function(k) {
    rd <- rd_local(partos[ano_lei == k], y, banda = banda_comum[[y]])
    data.table(desfecho = y, ano_lei = k, degrau = rd$bc, se = rd$se_rb, h = rd$h, n = rd$n)
  }))
}))
fwrite(degraus_por_ano, file.path(PASTA_SAIDA, "tab_sn07_anos.csv"))

limites <- degraus_por_ano[ano_lei < 0, {
  teste <- teste_wald_degraus(degrau, se)
  .(wald = teste$wald, gl = teste$gl, p_wald = teste$p, c2 = teste$c2,
    se_medio_ano = mean(se), mde_ano_80 = 2.8 * mean(se))
}, by = desfecho]
limites <- merge(limites, picchetti[espec == "Main, calendar age, MSE-optimal h", .(desfecho, tau, se)],
                 by = "desfecho")
limites[, `:=`(
  lim_inf    = tau - c2,
  lim_sup    = tau + c2,
  lim_inf_ic = tau - c2 - 1.96 * se,
  lim_sup_ic = tau + c2 + 1.96 * se
)]
fwrite(limites, file.path(PASTA_SAIDA, "tab_sn07_limites.csv"))


# Densidade aos 16 ----
# Se a lei levasse a declarar a idade errada, os partos se acumulariam de um
# lado de 16 depois da lei.

testar_densidade <- function(dados, periodo) {
  dados <- dados[abs(x) < 1]
  if (requireNamespace("rddensity", quietly = TRUE)) {
    teste <- rddensity::rddensity(X = dados$x, c = 0)
    return(data.table(periodo, metodo = "rddensity", estat = teste$test$t_jk,
                      p = teste$test$p_jk, n = nrow(dados)))
  }
  # Sem o pacote: contagens por semana de idade, Poisson com uma reta de cada lado.
  dados[, semana := floor(x * 52)]
  contagens <- dados[, .N, by = semana][, `:=`(x_centro = (semana + 0.5) / 52, lado = as.integer(semana >= 0))]
  modelo <- glm(N ~ lado * x_centro, family = poisson, data = contagens)
  linha <- summary(modelo)$coefficients["lado", ]
  data.table(periodo, metodo = "Poisson on weekly counts (log jump)", estat = linha[1], p = linha[4],
             n = nrow(dados))
}
densidade <- rbind(testar_densidade(antes, "Before the law"), testar_densidade(depois, "After the law"))
fwrite(densidade, file.path(PASTA_SAIDA, "tab_sn07_densidade.csv"))


# Grembi com wild cluster bootstrap por UF ----

grembi_wild <- function(y, banda) {
  dados <- partos[abs(r) < banda]
  dados[, `:=`(w = 1 - abs(r) / banda, ar = abaixo * r, D_abaixo = pos * abaixo,
               D_r = pos * r, D_ar = pos * abaixo * r)]
  resultado <- p_wild_grembi(dados, y, "D_abaixo", c("abaixo", "r", "ar", "D_r", "D_ar"), REPLICAS)
  data.table(desfecho = y, h = banda, coef = resultado$coef,
             se_cr1 = se(resultado$modelo)[["D_abaixo"]], p_cr1 = pvalue(resultado$modelo)[["D_abaixo"]],
             coef_fixest = coef(resultado$modelo)[["D_abaixo"]],
             t = resultado$t, p_wild = resultado$p_wild, B = REPLICAS, G = resultado$G, n = nrow(dados))
}
wild <- rbindlist(lapply(names(DESFECHOS), function(y) rbind(grembi_wild(y, 1), grembi_wild(y, 0.5))))
fwrite(wild, file.path(PASTA_SAIDA, "tab_sn07_wild.csv"))

message("\nGrembi (pos x abaixo), p.p.: erro agrupado comum e wild cluster bootstrap:")
print(wild[, .(desfecho, h, coef = round(100 * coef, 3), se_cr1 = round(100 * se_cr1, 3),
               p_cr1 = round(p_cr1, 3), p_wild = round(p_wild, 3), G, n)])

message("\nsinasc_07_inferencia.R concluído.")
