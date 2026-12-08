# =============================================================================
# pnadc_01_coorte_ano.R
# Quando a queda da união precoce começou? Estudo de evento nacional na PNADC
# =============================================================================
#
# Dados: PNADC, visita 1, 2012-2019 e 2022-2025; mulheres de 13 a 30 anos.
#
# Comparação
#   A união é um estoque: quem tem 16-17 anos em 2022 tinha 13-14 em 2019 e
#   passou pela lei. Por isso 16-17 não serve de controle depois de 2019. O
#   grupo de comparação são as idades 24-30, que tinham pelo menos 17 anos em
#   março de 2019 mesmo em 2025.
#
# Medidas de união (a PNADC só identifica união pela condição no domicílio e
# não separa formal de informal)
#   conjuge   cônjuge ou companheira do responsável
#   ampla     conjuge + genro ou nora (jovens que moram com os sogros)
#   completa  ampla + responsável com cônjuge no domicílio
#   Moças em união que moram com os próprios pais não são identificadas.
#
# Modelos (Poisson, peso pes_comcalib, erro agrupado por UF; referência 2018)
#   Por grupo: y ~ soma dos i(ano, grupo, ref = 2018) | uf^idade + uf^ano
#   Por idade: o mesmo, uma idade de 13 a 23 por vez contra 24-30
#   Resumo:    grupo x pós (2022-2025), sem 2019, com e sem tendência do grupo
#
# Memória
#   O cache completo ocupa cerca de 7,8 GB. É lido sem cópia (setDT) e reduzido
#   às colunas usadas logo na leitura.
#
# Entradas  data/cache/pnadc_anual_cache.rds (01_importacao)
# Saídas    outputs/tab_pn01_prevalencia.csv (usada pelo desc_00), _evento,
#           _idade, _resumo; fig_pnadc_event_group, fig_pnadc_prevalence
# Opções    PNADC01_ANUAL (outro arquivo de entrada), PNADC01_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
library(fixest)


# Parâmetros ----

ARQUIVO_PNADC  <- Sys.getenv("PNADC01_ANUAL", file.path(CACHE_DIR, "pnadc_anual_cache.rds"))
PASTA_SAIDA    <- Sys.getenv("PNADC01_OUT", OUT_DIR)
ANO_REFERENCIA <- 2018L
MEDIDAS <- c(conjuge  = "Spouse of head",
             ampla    = "Spouse or child-in-law",
             completa = "Spouse, child-in-law or head with spouse")
GRUPOS <- c("13-15", "16-17", "18-19", "20-23")
COLUNAS_GRUPO <- paste0("g", sub("-", "_", GRUPOS))  # indicadores g13_15 etc.


# Dados ----
# Lidos sem cópia e reduzidos às colunas usadas, para não estourar a memória.

COLUNAS <- c("Ano", "UF", "UPA", "n_domic", "V1014", "pes_comcalib", "condno_domic", "sexo", "idade")
pnadc <- readRDS(ARQUIVO_PNADC)
data.table::setDT(pnadc)
pnadc[, setdiff(names(pnadc), COLUNAS) := NULL]
invisible(gc())

pnadc[, `:=`(ano    = as.integer(as.character(Ano)),
             idade  = as.integer(as.character(idade)),
             cond   = as.character(condno_domic),
             mulher = as.character(sexo) == "Feminino",
             dom    = paste(Ano, UPA, n_domic, V1014))]
pnadc[, conj := grepl("^Cônjuge", cond)]
pnadc[, tem_conj := any(conj), by = dom]  # precisa de todas as pessoas do domicílio
pnadc <- pnadc[mulher == TRUE & idade >= 13L & idade <= 30L & !is.na(pes_comcalib)]
pnadc[, `:=`(conjuge  = as.integer(conj),
             ampla    = as.integer(conj | cond == "Genro ou nora"),
             completa = as.integer(conj | cond == "Genro ou nora" |
                                     (cond == "Pessoa responsável pelo domicílio" & tem_conj)))]
message(sprintf("Mulheres de 13-30: %d | anos: %s", nrow(pnadc), paste(sort(unique(pnadc$ano)), collapse = ", ")))

# Células UF x idade x ano
celulas <- as.data.frame(pnadc[, list(
  conjuge  = sum(conjuge * pes_comcalib) / sum(pes_comcalib),
  ampla    = sum(ampla * pes_comcalib) / sum(pes_comcalib),
  completa = sum(completa * pes_comcalib) / sum(pes_comcalib),
  peso     = sum(pes_comcalib),
  n        = .N,
  n_ampla  = sum(ampla)
), by = .(uf = as.character(UF), idade, ano)])
rm(pnadc)
invisible(gc())

celulas <- celulas |>
  mutate(
    grupo = case_when(idade <= 15L ~ "13-15", idade <= 17L ~ "16-17", idade <= 19L ~ "18-19",
                      idade <= 23L ~ "20-23", TRUE ~ "24-30"),
    pos = as.integer(ano >= 2022L),
    t   = ano - ANO_REFERENCIA
  )
for (k in seq_along(GRUPOS)) celulas[[COLUNAS_GRUPO[k]]] <- as.integer(celulas$grupo == GRUPOS[k])

prevalencia <- celulas |>
  group_by(idade, ano) |>
  summarise(across(all_of(names(MEDIDAS)), ~ 100 * weighted.mean(.x, peso)),
            n = sum(n), n_ampla = sum(n_ampla), .groups = "drop")
write_csv(prevalencia, file.path(PASTA_SAIDA, "tab_pn01_prevalencia.csv"))


# Estimação ----

# Coeficientes por ano cujo nome casa com `padrao`.
coeficientes_por_ano <- function(modelo, padrao) {
  coefs <- as.data.frame(coeftable(modelo))
  coefs <- coefs[grepl(padrao, rownames(coefs)), , drop = FALSE]
  tibble(ano = as.integer(sub("^ano::([0-9]+):.*$", "\\1", rownames(coefs))),
         estimativa = coefs[[1]], erro_padrao = coefs[[2]], valor_p = coefs[[4]])
}

evento <- list()
por_idade <- list()
resumo <- list()

for (y in names(MEDIDAS)) {
  # Estudo de evento: todos os grupos no mesmo modelo
  termos <- paste(sprintf("i(ano, %s, ref = %d)", COLUNAS_GRUPO, ANO_REFERENCIA), collapse = " + ")
  modelo <- fepois(as.formula(sprintf("%s ~ %s | uf^idade + uf^ano", y, termos)),
                   data = celulas, weights = ~peso, cluster = ~uf)
  for (k in seq_along(GRUPOS)) {
    evento[[length(evento) + 1]] <- coeficientes_por_ano(modelo, sprintf(":%s$", COLUNAS_GRUPO[k])) |>
      mutate(medida = y, grupo = GRUPOS[k])
  }

  # Resumo de cada grupo contra 24-30, com e sem tendência do grupo
  for (grupo_escolhido in GRUPOS) {
    dados <- celulas |>
      filter(ano != 2019L, grupo %in% c(grupo_escolhido, "24-30")) |>
      mutate(g = as.integer(grupo == grupo_escolhido), g_pos = g * pos, g_t = g * t)
    especificacoes <- list(
      "Post"               = sprintf("%s ~ g_pos | uf^idade + uf^ano", y),
      "Post + group trend" = sprintf("%s ~ g_pos + g_t | uf^idade + uf^ano", y)
    )
    for (especificacao in names(especificacoes)) {
      ajuste <- fepois(as.formula(especificacoes[[especificacao]]), data = dados, weights = ~peso, cluster = ~uf)
      resumo[[length(resumo) + 1]] <- tibble(
        medida = y, grupo = grupo_escolhido, especificacao = especificacao,
        estimativa = coef(ajuste)[["g_pos"]], erro_padrao = se(ajuste)[["g_pos"]],
        valor_p = pvalue(ajuste)[["g_pos"]], pct = 100 * (exp(coef(ajuste)[["g_pos"]]) - 1))
    }
  }

  # Por idade: cada idade de 13 a 23 contra 24-30
  for (a in 13:23) {
    dados <- celulas |>
      filter(idade == a | grupo == "24-30") |>
      mutate(g = as.integer(idade == a))
    ajuste <- tryCatch(
      fepois(as.formula(sprintf("%s ~ i(ano, g, ref = %d) | uf^idade + uf^ano", y, ANO_REFERENCIA)),
             data = dados, weights = ~peso, cluster = ~uf),
      error = function(e) NULL)
    if (!is.null(ajuste)) {
      por_idade[[length(por_idade) + 1]] <- coeficientes_por_ano(ajuste, ":g$") |> mutate(medida = y, idade = a)
    }
  }
}

evento    <- bind_rows(evento)
por_idade <- bind_rows(por_idade)
resumo    <- bind_rows(resumo)
write_csv(evento,    file.path(PASTA_SAIDA, "tab_pn01_evento.csv"))
write_csv(por_idade, file.path(PASTA_SAIDA, "tab_pn01_idade.csv"))
write_csv(resumo,    file.path(PASTA_SAIDA, "tab_pn01_resumo.csv"))


# Figuras ----

tema <- tema_artigo(legenda_embaixo = TRUE) +
  theme(axis.text = element_text(colour = "grey20"),
        legend.key.width = unit(1.6, "lines"), legend.margin = margin(0, 0, 0, 0))
COR <- "#2a78d6"

pontos_evento <- evento |>
  bind_rows(crossing(medida = names(MEDIDAS), grupo = GRUPOS, ano = ANO_REFERENCIA, estimativa = 0)) |>
  mutate(medida = factor(unname(MEDIDAS[medida]), levels = unname(MEDIDAS)))
grafico_evento <- ggplot(pontos_evento, aes(ano, estimativa)) +
  annotate("rect", xmin = 2019, xmax = 2022, ymin = -Inf, ymax = Inf, fill = "grey93") +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_errorbar(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                width = 0, linewidth = 0.45, colour = COR, na.rm = TRUE) +
  geom_point(size = 1.2, colour = COR) +
  facet_grid(grupo ~ medida, scales = "free_y") +
  scale_x_continuous(breaks = seq(2012, 2025, 3)) +
  labs(x = "Year", y = "Coefficient relative to ages 24–30 (log points, ref. 2018)") +
  tema
salvar_figura(grafico_evento, "fig_pnadc_event_group", altura = 14, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

prevalencia_grupo <- celulas |>
  filter(grupo != "24-30") |>
  group_by(grupo, ano) |>
  summarise(prev = 100 * weighted.mean(ampla, peso), .groups = "drop")
grafico_prevalencia <- ggplot(prevalencia_grupo, aes(ano, prev)) +
  annotate("rect", xmin = 2019, xmax = 2022, ymin = 0, ymax = Inf, fill = "grey93") +
  geom_line(linewidth = 0.4, colour = COR) +
  geom_point(size = 1.3, colour = COR) +
  facet_wrap(~ grupo, scales = "free_y") +
  expand_limits(y = 0) +
  scale_x_continuous(breaks = seq(2012, 2025, 3)) +
  labs(x = "Year", y = "Women in union, spouse or child-in-law (%)") +
  tema
salvar_figura(grafico_prevalencia, "fig_pnadc_prevalence", altura = 9, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\npnadc_01_coorte_ano.R concluído.")
