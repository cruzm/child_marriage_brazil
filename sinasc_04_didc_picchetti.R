# =============================================================================
# sinasc_04_didc_picchetti.R
# Diff-in-disc aos 16 anos pelo arcabouço de Picchetti, Pinto e Shinoki
# =============================================================================
#
# Método
#   Polinômio local, banda ótima por MSE e intervalos robustos com correção de
#   viés (rdrobust). O SINASC não é painel (as mães mudam de um período para o
#   outro), então o estimador é adaptado de duas formas:
#   (a) diferença de RDs: RD depois - RD antes, cada um com sua banda; como as
#       amostras são independentes, as variâncias somam;
#   (b) RD das diferenças: a unidade é a idade exata em dias; em cada dia de
#       idade, diferença = proporção depois - proporção antes, e o RD roda nela.
#   O degrau é (abaixo - acima de 16), como no sinasc_02.
#
# Validade
#   Degrau aos 16 a cada ano, com a mesma banda, e Wald de degraus iguais nos
#   anos antes da lei. Sensibilidade: c2 = maior desvio de um ano pré-lei em
#   relação à média, e o intervalo [tau - c2, tau + c2].
#
# Usa data.table (exceção do guia de estilo). Idade em dias / 365,25; a versão
# com idade pelo calendário e inferência completa é o sinasc_07.
#
# Entradas  data/cache/sinasc_maes_10a24.rds (sinasc_01)
# Saídas    outputs/tab_sn04_principal.csv, tab_sn04_anos.csv, tab_sn04_wald.csv;
#           fig_sinasc_didc_years, fig_sinasc_didc_cells
# Opções    SINASC04_CACHE, SINASC04_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_sinasc.R"))
library(data.table)
library(rdrobust)


# Parâmetros ----

ARQUIVO_MAES <- Sys.getenv("SINASC04_CACHE", file.path(CACHE_DIR, "sinasc_maes_10a24.rds"))
PASTA_SAIDA  <- Sys.getenv("SINASC04_OUT", OUT_DIR)
INICIO_CURTO <- as.Date("2016-03-12")  # versão com só 3 anos antes da lei
DESFECHOS <- c(casada = "Married", consensual = "Consensual union", uniao = "Married or consensual")


# Dados ----

partos <- carregar_maes_perto_do_corte(ARQUIVO_MAES)
partos[, `:=`(
  casada     = as.integer(estciv == 2L),
  consensual = as.integer(estciv == 5L),
  uniao      = as.integer(estciv %in% c(2L, 5L)),
  x          = IDADE_DE_CORTE - idade_parto - 1e-9,  # 16 anos exatos ficam acima do corte
  pos        = as.integer(dtnasc >= DATA_DA_LEI),
  ano_lei    = floor(as.numeric(dtnasc - DATA_DA_LEI) / 365.25),
  ufn        = as.integer(factor(uf))
)]
message(sprintf("%d partos de mães entre 14 e 18 anos.", nrow(partos)))

antes       <- partos[pos == 0]
depois      <- partos[pos == 1]
antes_curto <- partos[pos == 0 & dtnasc >= INICIO_CURTO]


# Funções ----

# Uma linha da tabela principal.
linha_resultado <- function(metodo, desfecho, conv, bc, se_conv, se_rb, h0, h1, n0, n1) {
  data.table(metodo, desfecho = desfecho, coef = conv, se = se_conv, coef_bc = bc, se_robusto = se_rb,
             ic_inf = bc - 1.96 * se_rb, ic_sup = bc + 1.96 * se_rb,
             p_robusto = 2 * pnorm(-abs(bc / se_rb)),
             h_antes = h0, h_depois = h1, n_antes = n0, n_depois = n1)
}

# (a) Diferença de RDs: RD depois menos RD antes, variâncias somadas.
diferenca_de_rds <- function(metodo, antes, depois, desfecho, banda = NULL, cluster = FALSE) {
  rd_antes  <- rd_local(antes, desfecho, banda, cluster)
  rd_depois <- rd_local(depois, desfecho, banda, cluster)
  linha_resultado(metodo, desfecho,
                  conv    = rd_depois$conv - rd_antes$conv,
                  bc      = rd_depois$bc - rd_antes$bc,
                  se_conv = sqrt(rd_depois$se_conv^2 + rd_antes$se_conv^2),
                  se_rb   = sqrt(rd_depois$se_rb^2 + rd_antes$se_rb^2),
                  h0 = rd_antes$h, h1 = rd_depois$h, n0 = rd_antes$n, n1 = rd_depois$n)
}

# (b) Células de idade em dias: proporção depois menos proporção antes.
celulas_por_dia <- function(antes, depois) {
  medias_antes  <- antes[, lapply(.SD, mean), by = dias, .SDcols = names(DESFECHOS)]
  medias_depois <- depois[, lapply(.SD, mean), by = dias, .SDcols = names(DESFECHOS)]
  celulas <- merge(medias_antes, medias_depois, by = "dias", suffixes = c("_antes", "_depois"))
  for (y in names(DESFECHOS)) {
    celulas[, (y) := get(paste0(y, "_depois")) - get(paste0(y, "_antes"))]
  }
  celulas[, x := IDADE_DE_CORTE - dias / 365.25 - 1e-9][]
}

rd_das_diferencas <- function(metodo, celulas, desfecho) {
  rd <- rd_local(celulas, desfecho)
  linha_resultado(metodo, desfecho, rd$conv, rd$bc, rd$se_conv, rd$se_rb, rd$h, rd$h, rd$n, rd$n)
}


# Estimativas principais ----

celulas       <- celulas_por_dia(antes, depois)
celulas_curto <- celulas_por_dia(antes_curto, depois)

principal <- rbindlist(lapply(names(DESFECHOS), function(y) rbind(
  diferenca_de_rds("(a) Difference of RDs, MSE-optimal h", antes, depois, y),
  diferenca_de_rds("(a) Difference of RDs, 3 years before", antes_curto, depois, y),
  diferenca_de_rds("(a) Difference of RDs, h = 1", antes, depois, y, banda = 1),
  diferenca_de_rds("(a) Difference of RDs, clustered by state", antes, depois, y, cluster = TRUE),
  rd_das_diferencas("(b) RD of differences, day-of-age cells", celulas, y),
  rd_das_diferencas("(b) RD of differences, 3 years before", celulas_curto, y)
)))


# Degrau por ano e teste de Wald ----
# Mesma banda em todos os anos: a ótima do período antes inteiro, por desfecho.

banda_comum <- sapply(names(DESFECHOS), function(y) rd_local(antes, y)$h)

anos <- rbindlist(lapply(names(DESFECHOS), function(y) {
  rbindlist(lapply(sort(unique(partos$ano_lei)), function(k) {
    rd <- rd_local(partos[ano_lei == k], y, banda = banda_comum[[y]])
    data.table(desfecho = y, ano_lei = k, degrau = rd$conv, se = rd$se_conv,
               degrau_bc = rd$bc, se_robusto = rd$se_rb, h = rd$h, n = rd$n)
  }))
}))
fwrite(anos, file.path(PASTA_SAIDA, "tab_sn04_anos.csv"))

wald <- anos[ano_lei < 0, {
  teste <- teste_wald_degraus(degrau_bc, se_robusto)
  .(wald = teste$wald, gl = teste$gl, p = teste$p, media_pre = teste$media, c2 = teste$c2)
}, by = desfecho]
fwrite(wald, file.path(PASTA_SAIDA, "tab_sn04_wald.csv"))

principal <- merge(principal, wald[, .(desfecho, c2)], by = "desfecho", sort = FALSE)
principal[, `:=`(limite_inf_c2 = coef_bc - c2, limite_sup_c2 = coef_bc + c2)]
fwrite(principal, file.path(PASTA_SAIDA, "tab_sn04_principal.csv"))

message("\nDiff-in-disc (abaixo - acima, depois - antes), em p.p.:")
print(principal[, .(metodo, desfecho, coef_bc = round(100 * coef_bc, 2),
                    se_rob = round(100 * se_robusto, 2), p_rob = round(p_robusto, 3))])


# Figuras ----

copiar <- PASTA_SAIDA == OUT_DIR

pontos_anos <- anos[desfecho != "uniao"][, desfecho := factor(DESFECHOS[desfecho], DESFECHOS)]
grafico_anos <- ggplot(pontos_anos, aes(ano_lei, 100 * degrau_bc)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = -0.5, linetype = "dashed", linewidth = 0.3) +
  geom_errorbar(aes(ymin = 100 * (degrau_bc - 1.96 * se_robusto), ymax = 100 * (degrau_bc + 1.96 * se_robusto)),
                width = 0.15, linewidth = 0.3) +
  geom_point(size = 1.3) +
  facet_wrap(~ desfecho, scales = "free_y") +
  scale_x_continuous(breaks = sort(unique(pontos_anos$ano_lei))) +
  labs(x = "Years since the law (birth date)", y = "Gap below minus above 16 (p.p.)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_anos, "fig_sinasc_didc_years", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = copiar)

# Diferença depois - antes por idade, em médias mensais de idade
pontos_celulas <- melt(celulas[, .(dias, x, casada, consensual)], id.vars = c("dias", "x"))
pontos_celulas <- pontos_celulas[, .(value = mean(value)),
                                 by = .(variable, idade = floor(dias / 365.25 * 12) / 12 + 1 / 24)]
pontos_celulas[, `:=`(variable = factor(DESFECHOS[as.character(variable)], DESFECHOS[1:2]),
                      lado = idade < IDADE_DE_CORTE)]

grafico_celulas <- ggplot(pontos_celulas, aes(idade, 100 * value)) +
  geom_vline(xintercept = IDADE_DE_CORTE, linetype = "dashed", linewidth = 0.3) +
  geom_point(size = 0.8, colour = "grey30") +
  geom_smooth(aes(group = lado), method = "lm", formula = y ~ x, se = FALSE,
              linewidth = 0.4, colour = "#2a78d6") +
  facet_wrap(~ variable, scales = "free_y") +
  labs(x = "Exact age at birth", y = "After minus before the law (p.p.)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_celulas, "fig_sinasc_didc_cells", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\nsinasc_04_didc_picchetti.R concluído.")
