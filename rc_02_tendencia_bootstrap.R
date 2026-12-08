# =============================================================================
# rc_02_tendencia_bootstrap.R
# O casamento registrado abaixo de 16 anos caiu além da tendência pré-lei?
# =============================================================================
#
# Pergunta
#   Depois da lei (2020-2024), os casamentos de noivas abaixo de 16 anos caíram
#   mais do que os de idades próximas, além do que a tendência anterior previa?
#
# Modelo (Poisson; microrregião x grupo x ano; 2012-2024 sem 2019)
#   n = exp( delta * trat * pos
#            + soma dos eta_t * trat * (1[ano = t] - 1[ano = 2020])
#            + kappa * trat * (ano - 2018)
#            + efeitos fixos lugar x grupo + lugar x ano )
#   - trat = 1 para as idades tratadas (ex.: menos de 16) e 0 para o controle.
#   - Cada ano pós-lei tem seu coeficiente (delta + eta_t), e os eta somam zero.
#     Assim delta é a média dos anos pós-lei e kappa só pode ser estimada com
#     2012-2018. Com kappa, delta é o desvio em relação à reta pré-lei
#     projetada; sem kappa, em relação à média pré-lei.
#
# Inferência
#   Erro-padrão agrupado por UF e p-valor de bootstrap de escore por UF
#   (util_inferencia.R). Efeito mínimo detectável = 2,8 erros-padrão.
#
# Também estima
#   - a tendência com todos os anos (versão antiga do rc_01), para comparação;
#   - o estudo de evento (referência 2018) e o teste de Wald de 2012-2017;
#   - a comparação principal menos o placebo 16 vs 17 (modelos empilhados);
#   - a robustez com offset de população feminina.
#
# Entradas  data/cache/rc_raw_cache.rds e projeções IBGE 2024 (via util_rc.R)
# Saídas    outputs/tab_rc02_resumo.csv, tab_rc02_pretendencia.csv,
#           tab_rc02_anos.csv, tab_rc02_placebo.csv, fig_rc_trend_proj.{pdf,png}
# Opções    RC02_OUT (pasta de saída), RC02_B (réplicas do bootstrap; padrão 9999)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_rc.R"))
source(here::here("scripts", "util_inferencia.R"))
library(fixest)


# Parâmetros ----

PASTA_SAIDA    <- Sys.getenv("RC02_OUT", OUT_DIR)
REPLICAS       <- as.integer(Sys.getenv("RC02_B", "9999"))
PRIMEIRO_ANO   <- 2012L
ULTIMO_ANO     <- 2024L
ANO_DA_LEI     <- 2019L  # mistura meses antes e depois de 12/03/2019; fica fora
ANO_REFERENCIA <- 2018L  # último ano inteiro antes da lei
ANOS_POS       <- 2020:2024
EFEITOS_FIXOS  <- "lugar^trat + lugar^ano"

# Cada comparação: idades da noiva tratadas e de controle, e as idades das
# meninas usadas como população de cada grupo.
COMPARACOES <- list(
  "Under 16 vs 16-17" = list(tratadas = c("u15", "15"), controle = c("16", "17"),
                             pop_tratadas = 13:15, pop_controle = 16:17),
  "15 vs 16"          = list(tratadas = "15", controle = "16",
                             pop_tratadas = 15, pop_controle = 16),
  "Under 15 vs 16-17" = list(tratadas = "u15", controle = c("16", "17"),
                             pop_tratadas = 13:14, pop_controle = 16:17),
  "Placebo: 16 vs 17" = list(tratadas = "16", controle = "17",
                             pop_tratadas = 16, pop_controle = 17),
  "Placebo: 17 vs 18" = list(tratadas = "17", controle = "18",
                             pop_tratadas = 17, pop_controle = 18),
  "Placebo: 18 vs 19" = list(tratadas = "18", controle = "19",
                             pop_tratadas = 18, pop_controle = 19)
)
PLACEBO <- "Placebo: 16 vs 17"

set.seed(20240101)


# Dados ----

registro <- carregar_rc() |>
  filter(between(ano, PRIMEIRO_ANO, ULTIMO_ANO), !is.na(cod_micro))

populacao <- pop_feminina()


# Funções ----

# Painel microrregião x ano x grupo de uma comparação (trat = 1 tratadas,
# 0 controle), com zero onde não houve registro e a população do grupo na UF.
montar_painel <- function(comparacao) {
  populacao_grupos <- bind_rows(
    populacao |>
      filter(idade %in% comparacao$pop_tratadas) |>
      group_by(uf, ano) |>
      summarise(pop = sum(pop), trat = 1L, .groups = "drop"),
    populacao |>
      filter(idade %in% comparacao$pop_controle) |>
      group_by(uf, ano) |>
      summarise(pop = sum(pop), trat = 0L, .groups = "drop")
  )

  registro |>
    filter(idade %in% c(comparacao$tratadas, comparacao$controle)) |>
    mutate(trat = as.integer(idade %in% comparacao$tratadas)) |>
    group_by(lugar = cod_micro, uf, ano, trat) |>
    summarise(n = sum(n), .groups = "drop") |>
    complete(nesting(lugar, uf), ano = PRIMEIRO_ANO:ULTIMO_ANO, trat = 0:1,
             fill = list(n = 0)) |>
    inner_join(populacao_grupos, by = c("uf", "ano", "trat")) |>
    arrange(uf, ano, trat) |>  # ordem fixa das linhas
    mutate(lpop = log(pop), peso = 1, t = ano - ANO_REFERENCIA) |>
    filter(ano != ANO_DA_LEI)
}

# Acrescenta os regressores e devolve o painel e os nomes dos regressores
# além de tr_pos:
#   tr_pos    trat x depois da lei (coeficiente delta)
#   eta_AAAA  desvio de cada ano pós-lei, exceto o primeiro (somam zero)
#   tr_t      trat x (ano - 2018), se com_tendencia = TRUE
adicionar_regressores <- function(painel, anos_pos, com_tendencia) {
  painel <- painel |>
    filter(ano < ANO_DA_LEI | ano %in% anos_pos) |>
    mutate(tr_pos = trat * as.integer(ano %in% anos_pos))

  outros <- character()
  for (a in anos_pos[-1]) {
    coluna <- paste0("eta_", a)
    painel[[coluna]] <- painel$trat * (as.integer(painel$ano == a) - as.integer(painel$ano == anos_pos[1]))
    outros <- c(outros, coluna)
  }
  if (com_tendencia) {
    painel$tr_t <- painel$trat * painel$t
    outros <- c(outros, "tr_t")
  }
  list(painel = painel, outros = outros)
}

# Uma linha da tabela de resumo: delta, erro agrupado, bootstrap e MDE.
estimar_delta <- function(painel, anos_pos, com_tendencia, especificacao,
                          nome_comparacao, com_offset = FALSE) {
  dados <- adicionar_regressores(painel, anos_pos, com_tendencia)
  regressores <- paste(c("tr_pos", dados$outros), collapse = " + ")
  formula <- as.formula(paste("n ~", regressores, "|", EFEITOS_FIXOS))
  offset <- if (com_offset) ~lpop else NULL

  modelo <- fepois(formula, data = dados$painel, cluster = ~uf, offset = offset, notes = FALSE)
  p_boot <- p_bootstrap_escore_poisson(dados$painel, "n", "tr_pos", dados$outros,
                                       EFEITOS_FIXOS, B = REPLICAS, offset = offset)

  delta <- coef(modelo)[["tr_pos"]]
  erro  <- se(modelo)[["tr_pos"]]
  tibble(
    comparacao    = nome_comparacao,
    especificacao = especificacao,
    estimativa    = delta,
    erro_padrao   = erro,
    p_cr1         = pvalue(modelo)[["tr_pos"]],
    p_boot        = p_boot,
    mde           = efeito_minimo_detectavel(erro),
    pct           = 100 * (exp(delta) - 1),
    inclinacao    = if (com_tendencia) coef(modelo)[["tr_t"]] else NA_real_,
    ep_inclinacao = if (com_tendencia) se(modelo)[["tr_t"]] else NA_real_,
    n_obs         = nobs(modelo)
  )
}

# Versão antiga (rc_01): um coeficiente pós-lei e tendência estimada com todos
# os anos, inclusive os pós-lei. Entra na tabela só para comparação.
estimar_tendencia_todos_anos <- function(painel, nome_comparacao) {
  painel <- painel |>
    mutate(tr_pos = trat * as.integer(ano >= 2020L), tr_t = trat * t)
  modelo <- fepois(n ~ tr_pos + tr_t | lugar^trat + lugar^ano, data = painel,
                   cluster = ~uf, notes = FALSE)

  tibble(
    comparacao    = nome_comparacao,
    especificacao = "Trend over all years (rc_01)",
    estimativa    = coef(modelo)[["tr_pos"]],
    erro_padrao   = se(modelo)[["tr_pos"]],
    p_cr1         = pvalue(modelo)[["tr_pos"]],
    p_boot        = NA_real_,
    mde           = efeito_minimo_detectavel(se(modelo)[["tr_pos"]]),
    pct           = 100 * (exp(coef(modelo)[["tr_pos"]]) - 1),
    inclinacao    = coef(modelo)[["tr_t"]],
    ep_inclinacao = se(modelo)[["tr_t"]],
    n_obs         = nobs(modelo)
  )
}

# Estudo de evento (um coeficiente por ano, referência 2018) e Wald dos anos
# 2012-2017. Devolve as duas tabelas numa lista.
estimar_estudo_evento <- function(painel, nome_comparacao) {
  modelo <- fepois(n ~ i(ano, trat, ref = ANO_REFERENCIA) | lugar^trat + lugar^ano,
                   data = painel, cluster = ~uf, notes = FALSE)

  anos <- as_tibble(coeftable(modelo), rownames = "termo") |>
    transmute(
      comparacao  = nome_comparacao,
      ano         = as.integer(sub("^ano::([0-9]+):trat$", "\\1", termo)),
      estimativa  = Estimate,
      erro_padrao = `Std. Error`
    )

  anos_pre <- paste(PRIMEIRO_ANO:(ANO_REFERENCIA - 1L), collapse = "|")
  teste <- wald(modelo, keep = sprintf("^ano::(%s):trat$", anos_pre), print = FALSE)
  pretendencia <- tibble(comparacao = nome_comparacao, wald = teste$stat,
                         gl = teste$df1, p_wald = teste$p)

  list(anos = anos, pretendencia = pretendencia)
}

# Principal menos placebo. Empilha as duas comparações, cada uma com seus
# efeitos fixos e coeficientes; tr_pos_m mede delta_principal - delta_placebo.
estimar_contra_placebo <- function(nome_principal, com_tendencia) {
  pilhas <- map(c(nome_principal, PLACEBO), function(nome) {
    dados <- adicionar_regressores(montar_painel(COMPARACOES[[nome]]), ANOS_POS, com_tendencia)
    dados$painel |>
      mutate(pilha = as.integer(nome == nome_principal), lugar = paste(lugar, nome))
  })
  empilhado <- bind_rows(pilhas)

  outros_base <- c(paste0("eta_", ANOS_POS[-1]), if (com_tendencia) "tr_t")
  for (v in outros_base) {
    empilhado[[v]] <- coalesce(empilhado[[v]], 0)
    empilhado[[paste0(v, "_m")]] <- empilhado[[v]] * empilhado$pilha  # só a pilha principal
  }
  empilhado$tr_pos_m <- empilhado$tr_pos * empilhado$pilha
  outros <- c("tr_pos", outros_base, paste0(outros_base, "_m"))

  formula <- as.formula(paste("n ~ tr_pos_m +", paste(outros, collapse = " + "), "|", EFEITOS_FIXOS))
  modelo <- fepois(formula, data = empilhado, cluster = ~uf, notes = FALSE)

  tibble(
    comparacao    = paste(nome_principal, "minus", PLACEBO),
    especificacao = if (com_tendencia) "Projected pre-law trend" else "Pre-law mean",
    estimativa    = coef(modelo)[["tr_pos_m"]],
    erro_padrao   = se(modelo)[["tr_pos_m"]],
    p_cr1         = pvalue(modelo)[["tr_pos_m"]],
    p_boot        = p_bootstrap_escore_poisson(empilhado, "n", "tr_pos_m", outros,
                                               EFEITOS_FIXOS, B = REPLICAS)
  )
}


# Estimação por comparação ----
# A ordem das chamadas importa: o bootstrap sorteia pesos em sequência a partir
# da semente, e mudar a ordem muda os p-valores na terceira casa decimal.

resumo       <- list()
pretendencia <- list()
anos_evento  <- list()

for (nome in names(COMPARACOES)) {
  painel <- montar_painel(COMPARACOES[[nome]])

  linhas <- list(
    estimar_delta(painel, ANOS_POS, FALSE, "Pre-law mean", nome),
    estimar_delta(painel, ANOS_POS, TRUE, "Projected pre-law trend", nome)
  )
  if (!startsWith(nome, "Placebo")) {
    linhas <- c(linhas, list(
      estimar_delta(filter(painel, ano != 2023L), setdiff(ANOS_POS, 2023L), TRUE,
                    "Projected trend, without 2023", nome),
      estimar_delta(painel, 2022:2024, TRUE, "Projected trend, 2022-2024 only", nome),
      estimar_delta(painel, ANOS_POS, TRUE, "Projected trend, population offset", nome,
                    com_offset = TRUE)
    ))
  }
  resumo[[nome]] <- bind_rows(linhas, estimar_tendencia_todos_anos(painel, nome))

  evento <- estimar_estudo_evento(painel, nome)
  anos_evento[[nome]]  <- evento$anos
  pretendencia[[nome]] <- evento$pretendencia

  message("  ", nome, ": feito")
}

resumo       <- bind_rows(resumo)
pretendencia <- bind_rows(pretendencia)
anos_evento  <- bind_rows(anos_evento)


# Principal menos placebo ----

contra_placebo <- map(c("Under 16 vs 16-17", "15 vs 16"), function(nome) {
  bind_rows(
    estimar_contra_placebo(nome, com_tendencia = FALSE),
    estimar_contra_placebo(nome, com_tendencia = TRUE)
  )
}) |>
  bind_rows()


# Tabelas ----

write_csv(resumo,         file.path(PASTA_SAIDA, "tab_rc02_resumo.csv"), na = "")
write_csv(pretendencia,   file.path(PASTA_SAIDA, "tab_rc02_pretendencia.csv"), na = "")
write_csv(anos_evento,    file.path(PASTA_SAIDA, "tab_rc02_anos.csv"), na = "")
write_csv(contra_placebo, file.path(PASTA_SAIDA, "tab_rc02_placebo.csv"), na = "")

message("\nResumo (log pontos):")
resumo |>
  select(comparacao, especificacao, estimativa, erro_padrao, p_cr1, p_boot, mde, inclinacao) |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  print(n = Inf)

message("\nPrincipal menos placebo 16 vs 17:")
contra_placebo |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  print()


# Figura: estudo de evento com a reta pré-lei projetada ----
# A inclinação da reta é a kappa do modelo com tendência projetada (a mesma da
# tabela). O nível faz a reta ter a mesma média dos coeficientes de 2012-2018,
# contando 2018 = 0.

NA_FIGURA <- c("Under 16 vs 16-17", "15 vs 16", "Placebo: 16 vs 17")

pontos <- anos_evento |>
  filter(comparacao %in% NA_FIGURA) |>
  bind_rows(tibble(comparacao = NA_FIGURA, ano = ANO_REFERENCIA, estimativa = 0, erro_padrao = NA_real_))

inclinacoes <- resumo |>
  filter(especificacao == "Projected pre-law trend") |>
  select(comparacao, kappa = inclinacao)

retas <- pontos |>
  filter(ano <= ANO_REFERENCIA) |>
  inner_join(inclinacoes, by = "comparacao") |>
  group_by(comparacao) |>
  summarise(nivel = mean(estimativa - kappa * (ano - ANO_REFERENCIA)), kappa = first(kappa)) |>
  reframe(ano = PRIMEIRO_ANO:ULTIMO_ANO, proj = nivel + kappa * (ano - ANO_REFERENCIA),
          .by = comparacao)

pontos <- mutate(pontos, comparacao = factor(comparacao, NA_FIGURA))
retas  <- mutate(retas, comparacao = factor(comparacao, NA_FIGURA))

grafico <- ggplot(pontos, aes(ano, estimativa)) +
  annotate("rect", xmin = 2019, xmax = 2020, ymin = -Inf, ymax = Inf, fill = "grey93") +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_line(data = retas, aes(ano, proj), linewidth = 0.4, colour = "grey45", linetype = "dashed") +
  geom_errorbar(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                width = 0, linewidth = 0.5, colour = "#2a78d6", na.rm = TRUE) +
  geom_point(size = 1.5, colour = "#2a78d6") +
  facet_wrap(~ comparacao) +
  scale_x_continuous(breaks = seq(PRIMEIRO_ANO, ULTIMO_ANO, 2)) +
  labs(x = "Year", y = "Coefficient (log points, ref. 2018)") +
  tema_artigo()

salvar_figura(grafico, "fig_rc_trend_proj", altura = 7.5, pasta = PASTA_SAIDA)

message("\nrc_02_tendencia_bootstrap.R concluído.")
