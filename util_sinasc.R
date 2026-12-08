# =============================================================================
# util_sinasc.R: peças comuns dos scripts do SINASC
# =============================================================================
# DATA_DA_LEI, IDADE_DE_CORTE       12/03/2019 e 16 anos
# carregar_maes_perto_do_corte()    partos de mães de 14 a 18 anos, com estado civil
# idade_calendario(parto, nasc_mae) idade exata pelo aniversário
# rd_local(...)                     um RD com rdrobust (banda MSE ou fixa)
# p_wild_grembi(...)                wild cluster bootstrap por UF para a regressão
#                                   de Grembi (OLS com efeitos fixos de mês e UF)
# teste_wald_degraus(...)           Wald de degraus anuais iguais e c2
#
# Convenção de sinal nos RDs: x = 16 - idade, então o lado direito do rdrobust é
# "abaixo de 16" e o degrau é (abaixo - acima).
# =============================================================================

DATA_DA_LEI     <- as.Date("2019-03-12")
IDADE_DE_CORTE  <- 16
INICIO_DA_JANELA <- as.Date("2012-03-12")  # sete anos antes da lei
PESOS_WEBB <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))


# Dados ----

# Lê o cache de mães (sinasc_01) e devolve os partos a partir de `inicio`, com
# data de nascimento da mãe e estado civil informado (sem "ignorado"), de mães
# entre 14 e 18 anos pela idade em dias / 365,25. Colunas: uf, dtnasc,
# dtnascmae, estciv, semanas, dias, idade_parto.
carregar_maes_perto_do_corte <- function(arquivo, inicio = INICIO_DA_JANELA, folga = 0) {
  maes <- readRDS(arquivo)
  data.table::setDT(maes)
  maes <- maes[!is.na(dtnascmae) & !is.na(estciv) & estciv != 9L & dtnasc >= inicio,
               .(uf = as.character(uf), dtnasc, dtnascmae, estciv, semanas,
                 dias = as.integer(dtnasc - dtnascmae))]
  maes[, idade_parto := dias / 365.25]
  maes[idade_parto >= IDADE_DE_CORTE - 2 - folga & idade_parto < IDADE_DE_CORTE + 2 + folga]
}


# Idade pelo calendário ----
# Anos completos + fração do ano de idade em curso, contada entre o último e o
# próximo aniversário. Assim a mãe tem 16,000 exatamente no 16º aniversário
# (dias / 365,25 pode deixá-la um dia abaixo). Quem nasceu em 29/02 faz
# aniversário em 01/03 nos anos não bissextos.

data_segura <- function(ano, mes, dia) {
  data <- as.Date(sprintf("%04d-%02d-%02d", ano, mes, dia), optional = TRUE)
  invalida <- is.na(data)
  data[invalida] <- as.Date(sprintf("%04d-03-01", ano[invalida]))
  data
}

idade_calendario <- function(parto, nascimento_mae) {
  p <- as.POSIXlt(parto)
  m <- as.POSIXlt(nascimento_mae)
  ainda_nao_fez_aniversario <- p$mon < m$mon | (p$mon == m$mon & p$mday < m$mday)
  anos_completos <- (p$year - m$year) - as.integer(ainda_nao_fez_aniversario)

  ano_ultimo <- m$year + 1900L + anos_completos
  ultimo_aniversario  <- data_segura(ano_ultimo, m$mon + 1L, m$mday)
  proximo_aniversario <- data_segura(ano_ultimo + 1L, m$mon + 1L, m$mday)

  anos_completos + as.numeric(parto - ultimo_aniversario) /
    as.numeric(proximo_aniversario - ultimo_aniversario)
}


# RD local ----

# Um RD linear local com kernel triangular. `banda` NULL ou NA escolhe a banda
# por MSE; `cluster` TRUE agrupa por UF (coluna ufn). Devolve a estimativa
# convencional e a com correção de viés, os dois erros-padrão, a banda e o
# número de partos dentro da banda.
rd_local <- function(dados, desfecho, banda = NULL, cluster = FALSE) {
  argumentos <- list(y = dados[[desfecho]], x = dados$x, c = 0, p = 1, kernel = "triangular")
  if (!is.null(banda) && !is.na(banda)) argumentos$h <- banda else argumentos$bwselect <- "mserd"
  if (cluster) argumentos$cluster <- dados$ufn
  # Idade em dias tem pontos de massa; o rdrobust ajusta sozinho.
  ajuste <- suppressWarnings(do.call(rdrobust::rdrobust, argumentos))
  list(
    conv    = ajuste$coef[1],
    bc      = ajuste$coef[2],
    se_conv = ajuste$se[1],
    se_rb   = ajuste$se[3],
    h       = ajuste$bws[1, 1],
    n       = sum(ajuste$N_h),
    ajuste  = ajuste
  )
}


# Wald dos degraus anuais antes da lei ----

# H0: os degraus dos anos antes da lei são iguais (anos independentes).
# Devolve a estatística, os graus de liberdade, o p-valor, a média ponderada e
# c2, o maior desvio de um ano em relação à média.
teste_wald_degraus <- function(degrau, erro_padrao) {
  peso <- 1 / erro_padrao^2
  media <- sum(peso * degrau) / sum(peso)
  estatistica <- sum(peso * (degrau - media)^2)
  graus <- length(degrau) - 1L
  list(wald = estatistica, gl = graus, p = pchisq(estatistica, graus, lower.tail = FALSE),
       media = media, c2 = max(abs(degrau - media)))
}


# Wild cluster bootstrap por UF ----
# Bootstrap restrito (WCR; Cameron, Gelbach e Miller 2008; MacKinnon e Webb
# 2018) com pesos de Webb. Com 27 UFs, o erro agrupado comum rejeita demais.
#
# Pelo teorema de Frisch-Waugh-Lovell, depois de tirar uma vez os efeitos fixos
# (mês e UF) e os outros regressores, cada réplica é só álgebra com matrizes
# G x G: rápido mesmo com milhões de partos. O t de cada réplica usa o mesmo
# erro agrupado (fator G/(G-1)) do t original.
#
# dados:    data.table com o desfecho, o regressor testado, os outros, o peso
#           do kernel (w) e as colunas mes e uf
# Devolve: coeficiente, t, p-valor do bootstrap, número de UFs e o modelo do
# fixest (com erro agrupado por UF) para conferência.
p_wild_grembi <- function(dados, desfecho, testado, outros, replicas) {
  formula <- as.formula(paste(desfecho, "~", paste(c(testado, outros), collapse = " + "), "| mes + uf"))
  modelo <- fixest::feols(formula, data = dados, weights = ~ w, cluster = ~ uf)

  efeitos_fixos <- dados[, .(mes, uf)]
  peso <- dados$w
  uf <- dados$uf
  G <- data.table::uniqueN(uf)

  sem_fe <- fixest::demean(as.matrix(dados[, c(desfecho, testado, outros), with = FALSE]),
                           f = efeitos_fixos, weights = peso)
  Z <- sem_fe[, outros]
  residuo <- function(M) as.matrix(lm.wfit(Z, M, peso)$residuals)

  x_til <- residuo(sem_fe[, testado])[, 1]
  y_til <- residuo(sem_fe[, desfecho])[, 1]  # = resíduo do modelo restrito (coeficiente = 0)
  S <- sum(peso * x_til^2)
  beta <- sum(peso * x_til * y_til) / S

  estatistica_t <- function(b, escores) b / (sqrt(colSums(escores^2) * G / (G - 1)) / S)
  t_observado <- estatistica_t(beta, rowsum(peso * x_til * (y_til - x_til * beta), uf))

  # A[, k] = resíduo restrito só na UF k, depois de tirar efeitos fixos e Z.
  ufs <- sort(unique(uf))
  por_uf <- vapply(ufs, function(k) y_til * (uf == k), numeric(length(y_til)))
  A <- residuo(fixest::demean(por_uf, f = efeitos_fixos, weights = peso))
  numerador <- colSums(peso * x_til * A)
  escores   <- rowsum(peso * x_til * A, uf)[ufs, , drop = FALSE]
  peso_uf   <- rowsum(peso * x_til^2, uf)[ufs, 1]

  sorteio <- matrix(sample(PESOS_WEBB, G * replicas, replace = TRUE), G, replicas)
  beta_estrela <- drop(numerador %*% sorteio) / S
  escores_estrela <- escores %*% sorteio - outer(peso_uf, beta_estrela)
  t_estrela <- beta_estrela / (sqrt(colSums(escores_estrela^2) * G / (G - 1)) / S)

  stopifnot(abs(beta - coef(modelo)[[testado]]) < 1e-8)  # a álgebra reproduz o fixest
  list(coef = beta, t = t_observado, p_wild = mean(abs(t_estrela) >= abs(t_observado)),
       G = G, modelo = modelo)
}
