# =============================================================================
# sinasc_05_proporcional.R
# Diff-in-disc aos 16 anos em escala proporcional (log)
# =============================================================================
#
# Por quê
#   O casamento caiu cerca de metade em todas as idades. Se a tendência comum é
#   proporcional, os dois lados do corte perdem pontos diferentes só porque
#   partem de níveis diferentes, e o diff-in-disc em p.p. confunde isso com
#   efeito. Em log, a hipótese passa a ser: sem a lei, os dois lados cairiam na
#   mesma proporção.
#
# Parte A, Grembi em Poisson: a equação do sinasc_02 com
#   E[y] = exp(abaixo + r + abaixo:r + pos:abaixo + pos:r + pos:abaixo:r + mês + UF).
#   pos:abaixo em log-pontos; exp(coef) - 1 = variação proporcional a mais
#   abaixo de 16. Mesmas especificações, degrau por ano e placebos do sinasc_02.
#
# Parte B, Picchetti em razão: em cada período, os limites de cada lado do
#   corte (mu abaixo e mu acima, com correção de viés do rdrobust) e
#   L = log(mu abaixo) - log(mu acima); tau = L depois - L antes, variância pelo
#   método delta. Bandas: as do sinasc_04, se as tabelas existirem (poupa a
#   escolha de banda, que é lenta). Degrau por ano, Wald e c2.
#
# Donut: sem os partos de 16,00 a 16,17 anos (e de 15,83 a 16,17), em p.p.,
#   Poisson e razão, h = 1.
#
# Descritiva: variação percentual antes/depois por mês de idade no parto.
#
# Usa data.table (exceção do guia de estilo). Idade em dias / 365,25.
#
# Entradas  data/cache/sinasc_maes_10a24.rds (sinasc_01); tab_sn04_principal.csv
#           e tab_sn04_anos.csv (sinasc_04), opcionais
# Saídas    outputs/tab_sn05_donut.csv, _poisson, _poisson_anos, _poisson_placebos,
#           _razao, _razao_anos, _razao_wald, _bins; fig_sinasc_prop_bins,
#           fig_sinasc_prop_years, fig_sinasc_prop_didc_years
# Opções    SINASC05_CACHE, SINASC05_OUT, SINASC05_SN04 (pasta das tabelas do
#           sinasc_04), SINASC05_SO_DONUT=1 (roda só o donut)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_sinasc.R"))
library(data.table)
library(fixest)
library(rdrobust)


# Parâmetros ----

ARQUIVO_MAES <- Sys.getenv("SINASC05_CACHE", file.path(CACHE_DIR, "sinasc_maes_10a24.rds"))
PASTA_SAIDA  <- Sys.getenv("SINASC05_OUT", OUT_DIR)
PASTA_SN04   <- Sys.getenv("SINASC05_SN04", OUT_DIR)
SO_DONUT     <- Sys.getenv("SINASC05_SO_DONUT", "0") == "1"
USAR_BANDAS_DO_04 <- TRUE  # FALSE: escolhe as bandas de novo (lento)
INICIO_CURTO <- as.Date("2016-03-12")
DESFECHOS <- c(casada = "Married", consensual = "Consensual union", uniao = "Married or consensual")

DONUTS <- list(
  "No donut"                     = c(IDADE_DE_CORTE, IDADE_DE_CORTE),
  "Donut above: 16.00-16.17"     = c(IDADE_DE_CORTE, IDADE_DE_CORTE + 2 / 12),
  "Symmetric donut: 15.83-16.17" = c(IDADE_DE_CORTE - 2 / 12, IDADE_DE_CORTE + 2 / 12)
)


# Dados ----

partos <- carregar_maes_perto_do_corte(ARQUIVO_MAES)
partos[, `:=`(
  casada     = as.integer(estciv == 2L),
  consensual = as.integer(estciv == 5L),
  uniao      = as.integer(estciv %in% c(2L, 5L)),
  mes        = format(dtnasc, "%Y-%m"),
  t          = as.numeric(dtnasc - DATA_DA_LEI) / 365.25,
  x          = IDADE_DE_CORTE - idade_parto - 1e-9  # lado direito do rdrobust = abaixo de 16
)]
partos[, `:=`(pos = as.integer(t >= 0), ano_lei = floor(t))]
message(sprintf("%d partos de mães entre 14 e 18 anos.", nrow(partos)))


# Funções ----

# log(mu abaixo) - log(mu acima) num período, com correção de viés e variância
# robusta pelo método delta.
log_razao <- function(dados, desfecho, banda = NULL) {
  ajuste <- rd_local(dados, desfecho, banda)$ajuste
  mu_acima  <- ajuste$beta_Y_p_l[1] - ajuste$bias[1]  # esquerda = acima de 16
  mu_abaixo <- ajuste$beta_Y_p_r[1] - ajuste$bias[2]
  list(L = log(mu_abaixo) - log(mu_acima),
       V = ajuste$V_rb_r[1, 1] / mu_abaixo^2 + ajuste$V_rb_l[1, 1] / mu_acima^2,
       mu_ab = mu_abaixo, mu_ac = mu_acima, h = ajuste$bws[1, 1], n = sum(ajuste$N_h))
}

# Acrescenta os regressores do diff-in-disc (Grembi) dentro da banda.
preparar_grembi <- function(base, corte, banda, tratamento) {
  dados <- base[abs(idade_parto - corte) < banda]
  dados[, `:=`(r = idade_parto - corte, abaixo = as.integer(idade_parto < corte),
               w = 1 - abs(idade_parto - corte) / banda)]
  dados[, D := get(tratamento)]
  dados[, `:=`(ar = abaixo * r, D_abaixo = D * abaixo, D_r = D * r, D_ar = D * abaixo * r)]
  dados
}

# Grembi em OLS ou Poisson, h = 1, para o donut: coeficiente e erro de pos:abaixo.
grembi_donut <- function(base, desfecho, familia) {
  dados <- preparar_grembi(base, IDADE_DE_CORTE, 1, "pos")
  formula <- as.formula(paste0(desfecho, " ~ abaixo + r + ar + D_abaixo + D_r + D_ar | mes + uf"))
  modelo <- if (familia == "ols") {
    feols(formula, data = dados, weights = ~ w, cluster = ~ uf)
  } else {
    fepois(formula, data = dados, weights = ~ w, cluster = ~ uf)
  }
  linha <- coeftable(modelo)["D_abaixo", ]
  c(coef = unname(linha[1]), se = unname(linha[2]), n = nobs(modelo))
}


# Donut ----
# Na escala proporcional, o efeito vem dos dois primeiros meses depois dos 16,
# que caem menos que o resto. O donut tira esses partos e estima o degrau
# extrapolando até o corte.

donut <- rbindlist(lapply(names(DONUTS), function(nome) {
  limites <- DONUTS[[nome]]
  base <- partos[!(idade_parto >= limites[1] & idade_parto < limites[2])]
  rbindlist(lapply(names(DESFECHOS), function(y) {
    ols     <- grembi_donut(base, y, "ols")
    poisson <- grembi_donut(base, y, "pois")
    razao_antes  <- log_razao(base[pos == 0], y, banda = 1)
    razao_depois <- log_razao(base[pos == 1], y, banda = 1)
    data.table(donut = nome, desfecho = y,
               ols = ols[["coef"]], se_ols = ols[["se"]],
               pois = poisson[["coef"]], se_pois = poisson[["se"]],
               razao = razao_depois$L - razao_antes$L, se_razao = sqrt(razao_depois$V + razao_antes$V),
               n = ols[["n"]])
  }))
}))
donut[, `:=`(p_ols   = 2 * pnorm(-abs(ols / se_ols)),
             p_pois  = 2 * pnorm(-abs(pois / se_pois)),
             p_razao = 2 * pnorm(-abs(razao / se_razao)))]
fwrite(donut, file.path(PASTA_SAIDA, "tab_sn05_donut.csv"))

# Com SINASC05_SO_DONUT=1 o script para aqui.
if (SO_DONUT) {
  message("\nsinasc_05_proporcional.R concluído (só o donut).")
  if (interactive()) stop("Parado de propósito: SINASC05_SO_DONUT=1.") else quit(save = "no")
}


# Parte A: Grembi em Poisson ----

estimar_poisson <- function(base, desfecho, corte = IDADE_DE_CORTE, banda = 1,
                            tratamento = "pos", com_tendencia = FALSE) {
  dados <- preparar_grembi(base, corte, banda, tratamento)
  tendencia <- if (com_tendencia) " + abaixo:t + r:t" else ""
  formula <- as.formula(paste0(desfecho, " ~ abaixo + r + ar + D_abaixo + D_r + D_ar", tendencia, " | mes + uf"))
  modelo <- fepois(formula, data = dados, weights = ~ w, cluster = ~ uf)
  linha <- coeftable(modelo)["D_abaixo", ]
  data.table(desfecho = desfecho, coef = linha[1], se = linha[2], p = linha[4], n = nobs(modelo),
             media_abaixo_antes = dados[abaixo == 1 & D == 0, mean(get(desfecho))])
}

para_os_desfechos <- function(rotulo, coluna_rotulo, ...) {
  resultado <- rbindlist(lapply(names(DESFECHOS), function(y) estimar_poisson(desfecho = y, ...)))
  resultado[, (coluna_rotulo) := rotulo]
  resultado
}

primeiro_ano <- partos[!(t >= 0 & t < 1)]
sem_pandemia <- partos[!format(dtnasc, "%Y") %in% c("2020", "2021")]

poisson <- rbind(
  para_os_desfechos("Main (h = 1)",         "espec", base = partos,       banda = 1),
  para_os_desfechos("h = 0.5",              "espec", base = partos,       banda = 0.5),
  para_os_desfechos("h = 0.75",             "espec", base = partos,       banda = 0.75),
  para_os_desfechos("Excluding 2020-21",    "espec", base = sem_pandemia, banda = 1),
  para_os_desfechos("Excluding first year", "espec", base = primeiro_ano, banda = 1),
  para_os_desfechos("Side-specific trend",  "espec", base = partos,       banda = 1, com_tendencia = TRUE)
)
poisson[, prop := exp(coef) - 1]
fwrite(poisson, file.path(PASTA_SAIDA, "tab_sn05_poisson.csv"))

# Degrau por ano em Poisson, relativo ao ano -1
poisson_anos <- rbindlist(lapply(names(DESFECHOS), function(y) {
  dados <- partos[abs(idade_parto - IDADE_DE_CORTE) < 1]
  dados[, `:=`(r = idade_parto - IDADE_DE_CORTE, abaixo = as.integer(idade_parto < IDADE_DE_CORTE),
               w = 1 - abs(idade_parto - IDADE_DE_CORTE))]
  dados[, ar := abaixo * r]
  formula <- as.formula(paste0(
    y, " ~ abaixo + r + ar + i(ano_lei, abaixo, ref = -1) + i(ano_lei, r, ref = -1)",
    " + i(ano_lei, ar, ref = -1) | mes + uf"))
  modelo <- fepois(formula, data = dados, weights = ~ w, cluster = ~ uf)
  coefs <- as.data.table(coeftable(modelo), keep.rownames = "termo")[grepl("^ano_lei::-?[0-9]+:abaixo$", termo)]
  coefs[, .(desfecho = y, ano_lei = as.integer(sub("^ano_lei::(-?[0-9]+):abaixo$", "\\1", termo)),
            coef = Estimate, se = `Std. Error`)]
}))
poisson_anos <- rbind(poisson_anos, data.table(desfecho = names(DESFECHOS), ano_lei = -1L, coef = 0, se = 0))[
  order(desfecho, ano_lei)]
fwrite(poisson_anos, file.path(PASTA_SAIDA, "tab_sn05_poisson_anos.csv"))

# Placebos em Poisson
antes_da_lei <- partos[t < 0]
antes_da_lei[, `:=`(lei2015 = as.integer(dtnasc >= as.Date("2015-03-12")),
                    lei2016 = as.integer(dtnasc >= as.Date("2016-03-12")))]
poisson_placebos <- rbind(
  para_os_desfechos("Cutoff at 15 (h = 0.5)",           "placebo", base = partos, corte = 15, banda = 0.5),
  para_os_desfechos("Cutoff at 17 (h = 0.5)",           "placebo", base = partos, corte = 17, banda = 0.5),
  para_os_desfechos("Cutoff at 16 (h = 0.5), true law", "placebo", base = partos, banda = 0.5),
  para_os_desfechos("Fake law 2015, pre-law births",    "placebo", base = antes_da_lei, tratamento = "lei2015"),
  para_os_desfechos("Fake law 2016, pre-law births",    "placebo", base = antes_da_lei, tratamento = "lei2016")
)
fwrite(poisson_placebos, file.path(PASTA_SAIDA, "tab_sn05_poisson_placebos.csv"))


# Parte B: Picchetti em razão ----

# Bandas do sinasc_04, se as tabelas existirem.
bandas_04 <- NULL
bandas_04_anos <- NULL
if (USAR_BANDAS_DO_04 && file.exists(file.path(PASTA_SN04, "tab_sn04_principal.csv"))) {
  bandas_04      <- fread(file.path(PASTA_SN04, "tab_sn04_principal.csv"))
  bandas_04_anos <- fread(file.path(PASTA_SN04, "tab_sn04_anos.csv"))
  message("Usando as bandas do sinasc_04.")
}
banda_do_04 <- function(metodo_04, y, lado) {
  if (is.null(bandas_04)) return(NULL)
  # Atenção: o argumento não pode se chamar "desfecho", que é o nome da coluna.
  valor <- bandas_04[[lado]][bandas_04$metodo == metodo_04 & bandas_04$desfecho == y]
  if (length(valor)) valor[1] else NULL
}

# tau = L depois - L antes. Banda fixa, ou a do método correspondente do sinasc_04.
diferenca_de_razoes <- function(metodo, antes, depois, desfecho, banda_fixa = NULL, metodo_04 = NULL) {
  banda_antes  <- if (!is.null(banda_fixa)) banda_fixa else if (!is.null(metodo_04)) banda_do_04(metodo_04, desfecho, "h_antes")
  banda_depois <- if (!is.null(banda_fixa)) banda_fixa else if (!is.null(metodo_04)) banda_do_04(metodo_04, desfecho, "h_depois")
  r0 <- log_razao(antes, desfecho, banda_antes)
  r1 <- log_razao(depois, desfecho, banda_depois)
  tau <- r1$L - r0$L
  se  <- sqrt(r1$V + r0$V)
  data.table(metodo, desfecho = desfecho, tau = tau, se = se, p = 2 * pnorm(-abs(tau / se)),
             ic_inf = tau - 1.96 * se, ic_sup = tau + 1.96 * se,
             mu_abaixo_antes = r0$mu_ab, mu_acima_antes = r0$mu_ac,
             mu_abaixo_depois = r1$mu_ab, mu_acima_depois = r1$mu_ac,
             h_antes = r0$h, h_depois = r1$h, n_antes = r0$n, n_depois = r1$n)
}

antes       <- partos[pos == 0]
depois      <- partos[pos == 1]
antes_curto <- partos[pos == 0 & dtnasc >= INICIO_CURTO]

razao <- rbindlist(lapply(names(DESFECHOS), function(y) rbind(
  diferenca_de_razoes("(a) Log ratio, MSE-optimal h", antes, depois, y,
                      metodo_04 = "(a) Difference of RDs, MSE-optimal h"),
  diferenca_de_razoes("(a) Log ratio, 3 years before", antes_curto, depois, y,
                      metodo_04 = "(a) Difference of RDs, 3 years before"),
  diferenca_de_razoes("(a) Log ratio, h = 1", antes, depois, y, banda_fixa = 1)
)))

# Por ano, com a banda comum do período antes inteiro.
banda_comum <- sapply(names(DESFECHOS), function(y) {
  if (!is.null(bandas_04_anos)) bandas_04_anos[desfecho == y, h[1]] else log_razao(antes, y)$h
})
razao_anos <- rbindlist(lapply(names(DESFECHOS), function(y) {
  rbindlist(lapply(sort(unique(partos$ano_lei)), function(k) {
    r <- log_razao(partos[ano_lei == k], y, banda = banda_comum[[y]])
    data.table(desfecho = y, ano_lei = k, L = r$L, se = sqrt(r$V),
               mu_abaixo = r$mu_ab, mu_acima = r$mu_ac, h = r$h, n = r$n)
  }))
}))
fwrite(razao_anos, file.path(PASTA_SAIDA, "tab_sn05_razao_anos.csv"))

wald <- razao_anos[ano_lei < 0, {
  teste <- teste_wald_degraus(L, se)
  .(wald = teste$wald, gl = teste$gl, p = teste$p, media_pre = teste$media, c2 = teste$c2)
}, by = desfecho]
fwrite(wald, file.path(PASTA_SAIDA, "tab_sn05_razao_wald.csv"))

razao <- merge(razao, wald[, .(desfecho, c2)], by = "desfecho", sort = FALSE)
razao[, `:=`(prop = exp(tau) - 1, limite_inf_c2 = tau - c2, limite_sup_c2 = tau + c2)]
fwrite(razao, file.path(PASTA_SAIDA, "tab_sn05_razao.csv"))

message("\nPicchetti em razão (log abaixo/acima, depois - antes):")
print(razao[, .(metodo, desfecho, tau = round(tau, 3), se = round(se, 3), p = round(p, 3),
                prop_pct = round(100 * prop, 1))])


# Descritiva: variação percentual por mês de idade ----

por_mes_de_idade <- partos[abs(idade_parto - IDADE_DE_CORTE) < 1,
                           .(casada = mean(casada), consensual = mean(consensual), n = .N),
                           by = .(idade = floor(idade_parto * 12) / 12 + 1 / 24, pos)]
por_mes_de_idade <- melt(por_mes_de_idade, id.vars = c("idade", "pos", "n"))
por_mes_de_idade <- dcast(por_mes_de_idade, idade + variable ~ pos, value.var = c("value", "n"))
setnames(por_mes_de_idade, c("value_0", "value_1", "n_0", "n_1"), c("p0", "p1", "n0", "n1"))
por_mes_de_idade[, `:=`(lr = log(p1 / p0),
                        se = sqrt((1 - p1) / (n1 * p1) + (1 - p0) / (n0 * p0)))]
fwrite(por_mes_de_idade, file.path(PASTA_SAIDA, "tab_sn05_bins.csv"))


# Figuras ----

tema <- tema_artigo(legenda_embaixo = TRUE)
copiar <- PASTA_SAIDA == OUT_DIR

pontos_meses <- copy(por_mes_de_idade)[, `:=`(
  variable = factor(DESFECHOS[as.character(variable)], DESFECHOS[1:2]),
  lado     = idade < IDADE_DE_CORTE
)]
grafico_meses <- ggplot(pontos_meses, aes(idade, 100 * (exp(lr) - 1))) +
  geom_vline(xintercept = IDADE_DE_CORTE, linetype = "dashed", linewidth = 0.3) +
  geom_errorbar(aes(ymin = 100 * (exp(lr - 1.96 * se) - 1), ymax = 100 * (exp(lr + 1.96 * se) - 1)),
                width = 0, linewidth = 0.3, colour = "grey60") +
  geom_point(size = 0.9) +
  geom_smooth(aes(group = lado), method = "lm", formula = y ~ x, se = FALSE,
              linewidth = 0.4, colour = "#2a78d6") +
  facet_wrap(~ variable, scales = "free_y") +
  labs(x = "Exact age at birth", y = "Change after vs before the law (%)") +
  tema
salvar_figura(grafico_meses, "fig_sinasc_prop_bins", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = copiar)

# Degrau por ano: Grembi em Poisson e Picchetti em razão
figura_por_ano <- function(tabela, coluna, rotulo_y, nome) {
  pontos <- tabela[desfecho != "uniao"][, desfecho := factor(DESFECHOS[desfecho], DESFECHOS)]
  grafico <- ggplot(pontos, aes(ano_lei, .data[[coluna]])) +
    geom_hline(yintercept = 0, linewidth = 0.3) +
    geom_vline(xintercept = -0.5, linetype = "dashed", linewidth = 0.3) +
    geom_errorbar(aes(ymin = .data[[coluna]] - 1.96 * se, ymax = .data[[coluna]] + 1.96 * se),
                  width = 0.15, linewidth = 0.3) +
    geom_point(size = 1.3) +
    facet_wrap(~ desfecho, scales = "free_y") +
    scale_x_continuous(breaks = sort(unique(pontos$ano_lei))) +
    labs(x = "Years since the law (birth date)", y = rotulo_y) +
    tema
  salvar_figura(grafico, nome, altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)
}
figura_por_ano(poisson_anos, "coef", "Change in log gap below 16, relative to year -1", "fig_sinasc_prop_years")
figura_por_ano(razao_anos, "L", "Log ratio below / above 16", "fig_sinasc_prop_didc_years")

message("\nsinasc_05_proporcional.R concluído.")
