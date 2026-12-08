# =============================================================================
# util_inferencia.R: inferência com poucos clusters (27 UFs)
# =============================================================================
# Com 27 UFs, o erro-padrão agrupado comum rejeita a hipótese nula com
# frequência maior do que deveria. Por isso os scripts reportam também p-valores
# de bootstrap por UF. Este arquivo reúne as peças comuns.
#
#   PESOS_WEBB                       pesos de Webb (6 pontos), bons com poucos clusters
#   efeito_minimo_detectavel(ep)     2,8 erros-padrão: poder de 80% num teste bilateral a 5%
#   p_bootstrap_escore_poisson(...)  bootstrap de escore restrito (Kline e Santos 2012)
#                                    para um coeficiente de um modelo Poisson com
#                                    efeitos fixos (fixest::fepois)
# =============================================================================

PESOS_WEBB <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))

efeito_minimo_detectavel <- function(erro_padrao) 2.8 * erro_padrao

# p-valor do bootstrap de escore para H0: coeficiente de `testado` = 0.
#
# Passos:
#   1. Estima o modelo restrito, sem `testado` (impõe H0).
#   2. Tira de `testado` os efeitos fixos e os outros regressores (Frisch-Waugh),
#      com os pesos do Poisson (valores ajustados).
#   3. Soma o escore (regressor residualizado x resíduo) dentro de cada cluster.
#   4. Compara a estatística observada com B estatísticas em que o escore de cada
#      cluster é multiplicado por um peso de Webb sorteado.
#
# dados:     tabela (tibble ou data.table) com o desfecho, os regressores, as
#            colunas dos efeitos fixos e a coluna de cluster
# desfecho:  nome da coluna de contagens
# testado:   nome do regressor testado
# outros:    nomes dos demais regressores (podem ser nenhum)
# efeitos_fixos: texto no formato do fixest, ex. "lugar^trat + lugar^ano"
# cluster:   nome da coluna de cluster
# offset:    fórmula de offset do fixest (ex. ~lpop) ou NULL
p_bootstrap_escore_poisson <- function(dados, desfecho, testado, outros, efeitos_fixos,
                                       cluster = "uf", B = 9999, offset = NULL) {
  lado_direito <- if (length(outros)) paste(outros, collapse = " + ") else "1"
  formula_restrita <- as.formula(sprintf("%s ~ %s | %s", desfecho, lado_direito, efeitos_fixos))
  modelo_restrito <- fixest::fepois(formula_restrita, data = dados, offset = offset, notes = FALSE)

  usadas <- dados[fixest::obs(modelo_restrito), ]
  ajustados <- fitted(modelo_restrito)

  # Cada termo de efeito fixo ("lugar^ano") vira um fator com os valores colados.
  termos_fe <- strsplit(efeitos_fixos, "\\s*\\+\\s*")[[1]]
  fatores_fe <- as.data.frame(lapply(termos_fe, function(termo) {
    colunas <- strsplit(termo, "\\^")[[1]]
    do.call(paste, c(lapply(colunas, function(coluna) usadas[[coluna]]), sep = "_"))
  }))

  regressores <- as.matrix(as.data.frame(usadas)[, c(testado, outros), drop = FALSE])
  sem_fe <- fixest::demean(regressores, f = fatores_fe, weights = ajustados)
  testado_residual <- if (length(outros)) {
    lm.wfit(sem_fe[, outros, drop = FALSE], sem_fe[, testado], ajustados)$residuals
  } else {
    sem_fe[, testado]
  }

  escore_por_cluster <- rowsum(testado_residual * (usadas[[desfecho]] - ajustados), usadas[[cluster]])[, 1]
  estatistica_observada <- sum(escore_por_cluster) / sqrt(sum(escore_por_cluster^2))

  pesos <- matrix(sample(PESOS_WEBB, length(escore_por_cluster) * B, replace = TRUE),
                  nrow = length(escore_por_cluster), ncol = B)
  estatisticas_bootstrap <- colSums(pesos * escore_por_cluster) /
    sqrt(colSums(pesos^2 * escore_por_cluster^2))

  mean(abs(estatisticas_bootstrap) >= abs(estatistica_observada))
}
