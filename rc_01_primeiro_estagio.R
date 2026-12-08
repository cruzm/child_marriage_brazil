# =============================================================================
# rc_01_primeiro_estagio.R
# Primeiro estágio no Registro Civil: estudo de evento, níveis de agregação e dose
# =============================================================================
#
# Pergunta
#   Os casamentos de noivas abaixo de 16 anos caíram mais do que os das idades
#   vizinhas depois da lei? A comparação é proporcional (Poisson), porque em
#   níveis a queda absoluta maior das idades de controle domina.
#
# Modelos (fepois; erro agrupado por UF; 2012-2024; referência 2018)
#   Estudo de evento:   n ~ i(ano, trat, ref = 2018) | lugar^trat + lugar^ano
#   Resumo:             n ~ trat x pos (2020-2024)   | lugar^trat + lugar^ano
#   Resumo com tendência: acrescenta trat x (ano - 2018), estimada com todos os
#     anos. Substituída pela tendência pré-lei projetada do rc_02; fica aqui
#     para comparação.
#   Dose: o estudo de evento com trat x dose, em que a dose é a parcela de
#     casamentos abaixo de 16 entre os de 15-19 anos em 2008-2011, padronizada
#     (medida antes da janela, para limitar a reversão à média).
#   A unidade principal é a microrregião; município e UF entram como robustez.
#   2019 mistura meses antes e depois da lei e fica fora dos resumos.
#
# Entradas  data/cache/rc_raw_cache.rds (via util_rc.R)
# Saídas    outputs/tab_rc01_contagens.csv, tab_rc01_evento.csv,
#           tab_rc01_resumo.csv, tab_rc01_niveis.csv, tab_rc01_dose.csv;
#           fig_rc_counts, fig_rc_first_stage, fig_rc_placebo, fig_rc_dose
# Opções    RC01_OUT (pasta de saída); RC01_NIVEL (unidade principal:
#           "cod_micro", o padrão, ou "unidade" para município)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_rc.R"))
library(fixest)


# Parâmetros ----

PASTA_SAIDA    <- Sys.getenv("RC01_OUT", OUT_DIR)
NIVEL          <- Sys.getenv("RC01_NIVEL", "cod_micro")
PRIMEIRO_ANO   <- 2012L
ULTIMO_ANO     <- 2024L
ANO_REFERENCIA <- 2018L

# Idades tratadas e de controle (códigos de util_rc.R)
COMPARACOES <- list(
  "Under 16 vs 16-17" = list(tratadas = c("u15", "15"), controle = c("16", "17")),
  "15 vs 16"          = list(tratadas = "15",           controle = "16"),
  "Under 15 vs 16-17" = list(tratadas = "u15",          controle = c("16", "17")),
  "Placebo: 16 vs 17" = list(tratadas = "16",           controle = "17"),
  "Placebo: 17 vs 18" = list(tratadas = "17",           controle = "18"),
  "Placebo: 18 vs 19" = list(tratadas = "18",           controle = "19")
)


# Dados ----

registro <- carregar_rc()

message(sprintf(
  "Unidades: %d | sem microrregião: %d | casamentos sem microrregião (2012-2024): %d de %d",
  n_distinct(registro$unidade),
  n_distinct(registro$unidade[is.na(registro$cod_micro)]),
  sum(registro$n[is.na(registro$cod_micro) & registro$ano >= PRIMEIRO_ANO]),
  sum(registro$n[registro$ano >= PRIMEIRO_ANO])
))

contagens <- registro |>
  group_by(ano, idade) |>
  summarise(n = sum(n), .groups = "drop") |>
  pivot_wider(names_from = idade, values_from = n) |>
  mutate(menor16 = u15 + `15`, razao_15_16 = `15` / `16`, razao_16_17 = `16` / `17`)
write_csv(contagens, file.path(PASTA_SAIDA, "tab_rc01_contagens.csv"))


# Funções ----

# Painel lugar x ano x grupo de uma comparação, no nível de agregação pedido
# ("cod_micro", "unidade" ou "uf"). trat = 1 para as idades tratadas.
montar_painel <- function(comparacao, nivel = NIVEL) {
  registro |>
    filter(ano %in% PRIMEIRO_ANO:ULTIMO_ANO,
           idade %in% c(comparacao$tratadas, comparacao$controle),
           !is.na(.data[[nivel]])) |>
    mutate(trat = as.integer(idade %in% comparacao$tratadas), lugar = .data[[nivel]]) |>
    group_by(lugar, uf, ano, trat) |>
    summarise(n = sum(n), .groups = "drop") |>
    mutate(tr_pos = trat * as.integer(ano >= 2020L), tr_t = trat * (ano - ANO_REFERENCIA))
}

# Coeficientes de um estudo de evento como tabela: ano, estimativa, erro, p.
coeficientes_por_ano <- function(modelo, termo = "trat") {
  coefs <- as.data.frame(coeftable(modelo))
  coefs <- coefs[grepl(paste0(":", termo, "$"), rownames(coefs)), ]
  tibble(
    ano         = as.integer(sub(sprintf("^ano::([0-9]+):%s$", termo), "\\1", rownames(coefs))),
    estimativa  = coefs[[1]],
    erro_padrao = coefs[[2]],
    valor_p     = coefs[[4]]
  )
}

# Resumo com e sem tendência para uma amostra de anos.
estimar_resumo <- function(painel, amostra, nome_comparacao) {
  sem_2019 <- filter(painel, ano != 2019L)
  modelos <- list(
    "Post"               = fepois(n ~ tr_pos | lugar^trat + lugar^ano, data = sem_2019, cluster = ~uf),
    "Post + group trend" = fepois(n ~ tr_pos + tr_t | lugar^trat + lugar^ano, data = sem_2019, cluster = ~uf)
  )
  imap(modelos, function(modelo, especificacao) {
    tibble(
      comparacao    = nome_comparacao,
      amostra       = amostra,
      especificacao = especificacao,
      estimativa    = coef(modelo)[["tr_pos"]],
      erro_padrao   = se(modelo)[["tr_pos"]],
      valor_p       = pvalue(modelo)[["tr_pos"]],
      pct           = 100 * (exp(coef(modelo)[["tr_pos"]]) - 1),
      n_obs         = nobs(modelo)
    )
  }) |>
    list_rbind()
}


# Estudo de evento e resumos ----

message("Nível principal: ", NIVEL)
evento <- list()
resumo <- list()

for (nome in names(COMPARACOES)) {
  painel <- montar_painel(COMPARACOES[[nome]])

  modelo_evento <- fepois(n ~ i(ano, trat, ref = ANO_REFERENCIA) | lugar^trat + lugar^ano,
                          data = painel, cluster = ~uf)
  evento[[nome]] <- coeficientes_por_ano(modelo_evento) |>
    mutate(comparacao = nome, .before = 1)

  resumo[[nome]] <- bind_rows(
    estimar_resumo(painel, "2012-2024", nome),
    estimar_resumo(filter(painel, ano != 2023L), "Without 2023", nome),
    estimar_resumo(filter(painel, !ano %in% c(2020L, 2021L)), "Without 2020-2021", nome)
  )
  message("  ", nome, ": feito")
}

evento <- bind_rows(evento)
resumo <- bind_rows(resumo)
write_csv(evento, file.path(PASTA_SAIDA, "tab_rc01_evento.csv"))
write_csv(resumo, file.path(PASTA_SAIDA, "tab_rc01_resumo.csv"))


# Robustez: município, microrregião e UF ----
# No município há muitas células zero, e o Poisson com efeito fixo lugar^trat
# descarta lugares sem nenhum casamento no grupo tratado. Agregar reduz os
# zeros e muda o peso de cada lugar.

NIVEIS <- c("Municipality" = "unidade", "Microregion" = "cod_micro", "State" = "uf")
NA_ROBUSTEZ <- c("Under 16 vs 16-17", "15 vs 16", "Placebo: 16 vs 17", "Placebo: 17 vs 18")

niveis <- list()
for (rotulo_nivel in names(NIVEIS)) {
  for (nome in NA_ROBUSTEZ) {
    painel <- montar_painel(COMPARACOES[[nome]], nivel = NIVEIS[[rotulo_nivel]])
    sem_2019 <- filter(painel, ano != 2019L)

    modelo_pos      <- fepois(n ~ tr_pos | lugar^trat + lugar^ano, data = sem_2019, cluster = ~uf)
    modelo_tendencia <- fepois(n ~ tr_pos + tr_t | lugar^trat + lugar^ano, data = sem_2019, cluster = ~uf)
    modelo_evento   <- fepois(n ~ i(ano, trat, ref = ANO_REFERENCIA) | lugar^trat + lugar^ano,
                              data = painel, cluster = ~uf)

    resumos <- tibble(
      nivel            = rotulo_nivel,
      comparacao       = nome,
      tipo             = c("Post", "Post + group trend"),
      ano              = NA_integer_,
      estimativa       = c(coef(modelo_pos)[["tr_pos"]], coef(modelo_tendencia)[["tr_pos"]]),
      erro_padrao      = c(se(modelo_pos)[["tr_pos"]], se(modelo_tendencia)[["tr_pos"]]),
      valor_p          = c(pvalue(modelo_pos)[["tr_pos"]], pvalue(modelo_tendencia)[["tr_pos"]]),
      n_lugares        = n_distinct(sem_2019$lugar),
      n_lugares_usados = length(unique(modelo_pos$fixef_id$`lugar^trat`)) / 2
    )
    anos <- coeficientes_por_ano(modelo_evento) |>
      mutate(nivel = rotulo_nivel, comparacao = nome, tipo = "Event study", .before = 1)

    niveis[[length(niveis) + 1]] <- bind_rows(resumos, anos)
  }
  message("  nível ", rotulo_nivel, ": feito")
}
niveis <- bind_rows(niveis)
write_csv(niveis, file.path(PASTA_SAIDA, "tab_rc01_niveis.csv"))


# Dose por microrregião ----

dose <- registro |>
  filter(ano %in% 2008:2011, !is.na(cod_micro)) |>
  group_by(cod_micro) |>
  summarise(
    dose_bruta = sum(n[idade %in% c("u15", "15")]) / sum(n),
    n_dose     = sum(n),
    .groups = "drop"
  ) |>
  filter(n_dose > 0) |>
  mutate(dose = as.numeric(scale(dose_bruta)))
message(sprintf("Dose: %d microrregiões | mediana %.4f | p10 %.4f | p90 %.4f", nrow(dose),
                median(dose$dose_bruta), quantile(dose$dose_bruta, 0.1), quantile(dose$dose_bruta, 0.9)))

painel_dose <- registro |>
  filter(ano %in% PRIMEIRO_ANO:ULTIMO_ANO, !is.na(cod_micro), idade %in% c("u15", "15", "16", "17")) |>
  mutate(trat = as.integer(idade %in% c("u15", "15"))) |>
  group_by(cod_micro, uf, ano, trat) |>
  summarise(n = sum(n), .groups = "drop") |>
  inner_join(dose, by = "cod_micro") |>
  mutate(
    tr_dose     = trat * dose,
    pos         = as.integer(ano >= 2020L),
    tr_dose_pos = tr_dose * pos,
    tr_pos      = trat * pos
  )

modelo_dose_evento <- fepois(
  n ~ i(ano, tr_dose, ref = ANO_REFERENCIA) + i(ano, trat, ref = ANO_REFERENCIA) |
    cod_micro^trat + cod_micro^ano,
  data = painel_dose, cluster = ~uf
)
modelo_dose_resumo <- fepois(
  n ~ tr_dose_pos + tr_pos | cod_micro^trat + cod_micro^ano,
  data = filter(painel_dose, ano != 2019L), cluster = ~uf
)

tabela_dose <- bind_rows(
  coeficientes_por_ano(modelo_dose_evento, termo = "tr_dose") |> mutate(tipo = "evento", .before = 1),
  tibble(
    tipo        = "resumo",
    ano         = NA_integer_,
    estimativa  = coef(modelo_dose_resumo)[["tr_dose_pos"]],
    erro_padrao = se(modelo_dose_resumo)[["tr_dose_pos"]],
    valor_p     = pvalue(modelo_dose_resumo)[["tr_dose_pos"]]
  )
)
write_csv(tabela_dose, file.path(PASTA_SAIDA, "tab_rc01_dose.csv"))


# Figuras ----

tema <- tema_artigo(legenda_embaixo = TRUE) +
  theme(axis.text = element_text(colour = "grey20"),
        legend.key.width = unit(1.6, "lines"), legend.margin = margin(0, 0, 0, 0))
COR <- "#2a78d6"
marcas_da_lei <- list(
  annotate("rect", xmin = 2019, xmax = 2020, ymin = -Inf, ymax = Inf, fill = "grey93"),
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40")
)
eixo_anos <- scale_x_continuous(breaks = seq(PRIMEIRO_ANO, ULTIMO_ANO, 2))

# Estudo de evento de um conjunto de comparações, um painel para cada.
figura_evento <- function(nomes, arquivo) {
  pontos <- evento |>
    filter(comparacao %in% nomes) |>
    bind_rows(tibble(comparacao = nomes, ano = ANO_REFERENCIA, estimativa = 0)) |>
    mutate(comparacao = factor(comparacao, levels = nomes))

  grafico <- ggplot(pontos, aes(ano, estimativa)) +
    marcas_da_lei +
    geom_errorbar(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                  width = 0, linewidth = 0.5, colour = COR, na.rm = TRUE) +
    geom_point(size = 1.5, colour = COR) +
    facet_wrap(~ comparacao) +
    eixo_anos +
    labs(x = "Year", y = "Coefficient (log points, ref. 2018)") +
    tema
  salvar_figura(grafico, arquivo, altura = 7.5, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)
}

figura_evento(c("Under 16 vs 16-17", "15 vs 16", "Under 15 vs 16-17"), "fig_rc_first_stage")
figura_evento(c("Placebo: 16 vs 17", "Placebo: 17 vs 18", "Placebo: 18 vs 19"), "fig_rc_placebo")

contagens_figura <- registro |>
  filter(ano %in% 2008:ULTIMO_ANO, idade %in% c("u15", "15", "16", "17")) |>
  group_by(ano, idade) |>
  summarise(n = sum(n), .groups = "drop") |>
  mutate(idade = recode(idade, u15 = "Under 15"))

grafico_contagens <- ggplot(contagens_figura, aes(ano, n, colour = idade, shape = idade)) +
  annotate("rect", xmin = 2019, xmax = 2020, ymin = 0, ymax = Inf, fill = "grey93") +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1.4) +
  scale_y_log10(labels = scales::label_number(big.mark = ",")) +
  scale_colour_manual(values = c("Under 15" = "#eb6834", "15" = "#b0472a", "16" = "#2a78d6", "17" = "#7a7a7a")) +
  labs(x = "Year", y = "Registered marriages (log scale)") +
  tema
salvar_figura(grafico_contagens, "fig_rc_counts", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

pontos_dose <- tabela_dose |>
  filter(tipo == "evento") |>
  bind_rows(tibble(ano = ANO_REFERENCIA, estimativa = 0))

grafico_dose <- ggplot(pontos_dose, aes(ano, estimativa)) +
  marcas_da_lei +
  geom_errorbar(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                width = 0, linewidth = 0.5, colour = COR, na.rm = TRUE) +
  geom_point(size = 1.6, colour = COR) +
  eixo_anos +
  labs(x = "Year", y = "Under 16 × year × pre-law dose (log points per SD)") +
  tema
salvar_figura(grafico_dose, "fig_rc_dose", altura = 7.5, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\nrc_01_primeiro_estagio.R concluído.")
