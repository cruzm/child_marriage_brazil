# =============================================================================
# sinasc_02_diff_disc.R
# Diff-in-disc aos 16 anos (Grembi et al. 2016): o degrau no casamento
# declarado aos 16 mudou depois da lei?
# =============================================================================
#
# Modelo (linear local, kernel triangular, banda h em anos de idade)
#   y = abaixo + r + abaixo:r + pos:abaixo + pos:r + pos:abaixo:r | mês do parto + UF
#   r = idade no parto - 16; abaixo = 1[r < 0]; pos = parto a partir de 12/03/2019.
#   Coeficiente de interesse: pos:abaixo (negativo = o casamento caiu mais logo
#   abaixo de 16 do que logo acima). Erro agrupado por UF.
#
# Especificações: principal (h = 1), h = 0,5 e 0,75, sem 2020-2021, sem o
# primeiro ano depois da lei, com tendência diferente de cada lado.
# Por ano: o degrau em cada ano a partir da lei, relativo ao ano anterior a ela.
# Placebos: cortes aos 15 e 17 (h = 0,5) e leis falsas em 2015 e 2016, só com
# partos de antes da lei.
#
# Usa data.table (exceção do guia de estilo): o cache tem milhões de partos.
# Idade em dias / 365,25 (a versão com idade pelo calendário é o sinasc_07).
#
# Entradas  data/cache/sinasc_maes_10a24.rds (sinasc_01)
# Saídas    outputs/tab_sn02_principal.csv, tab_sn02_anos.csv, tab_sn02_placebos.csv;
#           fig_sinasc_rd_years, fig_sinasc_rd_bins
# Opções    SINASC02_CACHE, SINASC02_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_sinasc.R"))
library(data.table)
library(fixest)


# Parâmetros ----

ARQUIVO_MAES <- Sys.getenv("SINASC02_CACHE", file.path(CACHE_DIR, "sinasc_maes_10a24.rds"))
PASTA_SAIDA  <- Sys.getenv("SINASC02_OUT", OUT_DIR)
BANDA        <- 1
DESFECHOS <- c(casada = "Married", consensual = "Consensual union", uniao = "Married or consensual")


# Dados ----

partos <- carregar_maes_perto_do_corte(ARQUIVO_MAES)
partos[, `:=`(
  casada     = as.integer(estciv == 2L),
  consensual = as.integer(estciv == 5L),
  uniao      = as.integer(estciv %in% c(2L, 5L)),
  mes        = format(dtnasc, "%Y-%m"),
  t          = as.numeric(dtnasc - DATA_DA_LEI) / 365.25  # anos desde a lei
)]
partos[, `:=`(pos = as.integer(t >= 0), ano_lei = floor(t))]
message(sprintf("%d partos de mães entre 14 e 18 anos.", nrow(partos)))


# Função de estimação ----

# Diff-in-disc no corte `corte`, banda `banda`, com o "tratamento" na coluna
# `tratamento` (0/1). Devolve o coeficiente de tratamento x abaixo.
estimar_degrau <- function(base, desfecho, corte = IDADE_DE_CORTE, banda = BANDA,
                           tratamento = "pos", com_tendencia = FALSE) {
  dados <- base[abs(idade_parto - corte) < banda]
  dados[, `:=`(r = idade_parto - corte, abaixo = as.integer(idade_parto < corte),
               w = 1 - abs(idade_parto - corte) / banda)]
  dados[, D := get(tratamento)]
  dados[, `:=`(ar = abaixo * r, D_abaixo = D * abaixo, D_r = D * r, D_ar = D * abaixo * r)]

  tendencia <- if (com_tendencia) " + abaixo:t + r:t" else ""
  formula <- as.formula(paste0(desfecho, " ~ abaixo + r + ar + D_abaixo + D_r + D_ar", tendencia, " | mes + uf"))
  modelo <- feols(formula, data = dados, weights = ~ w, cluster = ~ uf)
  linha <- coeftable(modelo)["D_abaixo", ]

  data.table(desfecho = desfecho, coef = linha[1], se = linha[2], p = linha[4], n = nobs(modelo),
             media_abaixo_antes = dados[abaixo == 1 & D == 0, mean(get(desfecho))],
             degrau_antes = coef(modelo)["abaixo"])
}

# Aplica estimar_degrau aos três desfechos e marca a linha com um rótulo.
para_os_desfechos <- function(rotulo, coluna_rotulo, ...) {
  resultado <- rbindlist(lapply(names(DESFECHOS), function(y) estimar_degrau(desfecho = y, ...)))
  resultado[, (coluna_rotulo) := rotulo]
  resultado
}


# Principal e robustez ----

primeiro_ano <- partos[!(t >= 0 & t < 1)]
sem_pandemia <- partos[!format(dtnasc, "%Y") %in% c("2020", "2021")]

principal <- rbind(
  para_os_desfechos("Main (h = 1)",         "espec", base = partos,       banda = 1),
  para_os_desfechos("h = 0.5",              "espec", base = partos,       banda = 0.5),
  para_os_desfechos("h = 0.75",             "espec", base = partos,       banda = 0.75),
  para_os_desfechos("Excluding 2020-21",    "espec", base = sem_pandemia, banda = 1),
  para_os_desfechos("Excluding first year", "espec", base = primeiro_ano, banda = 1),
  para_os_desfechos("Side-specific trend",  "espec", base = partos,       banda = 1, com_tendencia = TRUE)
)
fwrite(principal, file.path(PASTA_SAIDA, "tab_sn02_principal.csv"))

message("\nDiff-in-disc (pos x abaixo de 16), em p.p.:")
print(principal[, .(espec, desfecho, coef = round(100 * coef, 2), se = round(100 * se, 2),
                    p = round(p, 3), n)])


# Degrau por ano ----
# Ano -1 (12/03/2018 a 11/03/2019) é a referência.

degrau_por_ano <- function(desfecho) {
  dados <- partos[abs(idade_parto - IDADE_DE_CORTE) < BANDA]
  dados[, `:=`(r = idade_parto - IDADE_DE_CORTE, abaixo = as.integer(idade_parto < IDADE_DE_CORTE),
               w = 1 - abs(idade_parto - IDADE_DE_CORTE) / BANDA)]
  dados[, ar := abaixo * r]
  formula <- as.formula(paste0(
    desfecho, " ~ abaixo + r + ar + i(ano_lei, abaixo, ref = -1) + i(ano_lei, r, ref = -1)",
    " + i(ano_lei, ar, ref = -1) | mes + uf"))
  modelo <- feols(formula, data = dados, weights = ~ w, cluster = ~ uf)

  coefs <- as.data.table(coeftable(modelo), keep.rownames = "termo")[grepl("^ano_lei::-?[0-9]+:abaixo$", termo)]
  coefs[, .(desfecho = desfecho,
            ano_lei  = as.integer(sub("^ano_lei::(-?[0-9]+):abaixo$", "\\1", termo)),
            coef     = Estimate,
            se       = `Std. Error`)]
}

anos <- rbind(
  rbindlist(lapply(names(DESFECHOS), degrau_por_ano)),
  data.table(desfecho = names(DESFECHOS), ano_lei = -1L, coef = 0, se = 0)
)[order(desfecho, ano_lei)]
fwrite(anos, file.path(PASTA_SAIDA, "tab_sn02_anos.csv"))


# Placebos ----

antes_da_lei <- partos[t < 0]
antes_da_lei[, `:=`(lei2015 = as.integer(dtnasc >= as.Date("2015-03-12")),
                    lei2016 = as.integer(dtnasc >= as.Date("2016-03-12")))]

placebos <- rbind(
  para_os_desfechos("Cutoff at 15 (h = 0.5)",            "placebo", base = partos, corte = 15, banda = 0.5),
  para_os_desfechos("Cutoff at 17 (h = 0.5)",            "placebo", base = partos, corte = 17, banda = 0.5),
  para_os_desfechos("Cutoff at 16 (h = 0.5), true law",  "placebo", base = partos, banda = 0.5),
  para_os_desfechos("Fake law 2015, pre-law births",     "placebo", base = antes_da_lei, tratamento = "lei2015"),
  para_os_desfechos("Fake law 2016, pre-law births",     "placebo", base = antes_da_lei, tratamento = "lei2016")
)
fwrite(placebos, file.path(PASTA_SAIDA, "tab_sn02_placebos.csv"))


# Figuras ----

copiar <- PASTA_SAIDA == OUT_DIR

pontos_anos <- anos[desfecho != "uniao"][, desfecho := factor(DESFECHOS[desfecho], DESFECHOS)]
grafico_anos <- ggplot(pontos_anos, aes(ano_lei, 100 * coef)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = -0.5, linetype = "dashed", linewidth = 0.3) +
  geom_errorbar(aes(ymin = 100 * (coef - 1.96 * se), ymax = 100 * (coef + 1.96 * se)),
                width = 0.15, linewidth = 0.3) +
  geom_point(size = 1.3) +
  facet_wrap(~ desfecho, scales = "free_y") +
  scale_x_continuous(breaks = sort(unique(pontos_anos$ano_lei))) +
  labs(x = "Years since the law (birth date)", y = "Change in gap below 16, relative to year -1 (p.p.)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_anos, "fig_sinasc_rd_years", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

# Médias por mês de idade, antes e depois da lei
medias <- partos[abs(idade_parto - IDADE_DE_CORTE) < BANDA,
                 .(casada = mean(casada), consensual = mean(consensual), n = .N),
                 by = .(faixa   = floor((idade_parto - IDADE_DE_CORTE) * 12) / 12 + 1 / 24,
                        periodo = fifelse(pos == 1, "After the law", "Before the law"))]
medias <- melt(medias, id.vars = c("faixa", "periodo", "n"))
medias[, `:=`(variable = factor(DESFECHOS[as.character(variable)], DESFECHOS[1:2]),
              periodo  = factor(periodo, c("Before the law", "After the law")),
              lado     = faixa < 0)]

grafico_medias <- ggplot(medias, aes(faixa + IDADE_DE_CORTE, 100 * value, colour = periodo)) +
  geom_vline(xintercept = IDADE_DE_CORTE, linetype = "dashed", linewidth = 0.3) +
  geom_point(size = 0.8) +
  geom_smooth(aes(group = interaction(periodo, lado)), method = "lm", formula = y ~ x,
              se = FALSE, linewidth = 0.4) +
  facet_wrap(~ variable, scales = "free_y") +
  scale_colour_manual(values = c("grey45", "#2a78d6")) +
  labs(x = "Exact age at birth", y = "Share of mothers (%)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_medias, "fig_sinasc_rd_bins", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = copiar)

message("\nsinasc_02_diff_disc.R concluído.")
