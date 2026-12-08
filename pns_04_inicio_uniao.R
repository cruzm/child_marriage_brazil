# =============================================================================
# pns_04_inicio_uniao.R
# Idade ao começar a primeira união (PNS 2019): descritivas e modelo de fluxo
# =============================================================================
#
# Pergunta da PNS (2019, módulo C, moradores de 10 anos ou mais)
#   C18 "Que idade ___ tinha quando começou a viver com seu(sua) primeiro(a)
#   marido(mulher) ou companheiro(a)?". Responde quem tem cônjuge no domicílio,
#   em outro domicílio ou já viveu com cônjuge. A PNS 2013 não tem a variável.
#
# Descritivas
#   Denominador: todas as mulheres da coorte, não só as que já se uniram; só
#   coortes que já passaram da idade medida; "não sabe" fora.
#
# Modelo de fluxo
#   Painel pessoa-idade: cada mulher fica em risco dos 10 anos até a primeira
#   união ou até a idade anterior à atual. Ano = ano de nascimento + idade
#   (aproximação de até um ano). Grupos 13-15, 16-17 e 18-19, referência 20-23.
#   Poisson em células UF x idade x ano, erro agrupado por UF:
#     Evento:      h ~ i(ano, grupo, ref = 2010) | uf^idade + uf^ano
#     Intensidade: o mesmo com grupo x intensidade da UF, + idade^ano
#     Tendência:   grupo x t e grupo x intensidade x t; p-valor por permutação
#     Pós-lei:     grupo x pós (só se ANO_FIM >= 2020, com uma PNS nova)
#   Com a PNS 2019 só há anos antes da lei: o script testa tendência, não efeito.
#   Para a próxima PNS: acrescente a edição ao cache com as mesmas colunas e
#   rode com PNS04_ONDA e PNS04_ANO_FIM; o bloco pós-lei roda sozinho.
#
# A taxa anual de primeira união aos 13-15 (tab_pns04_taxa) entra no limite
# da dose (desc_01).
#
# Entradas  data/cache/pns_uniao_cache.rds (pns_03); outputs/tab_cu28_intensidade.csv (censo_28)
# Saídas    outputs/tab_pns04_prevalencia.csv, _coorte, _taxa, _evento,
#           _tendencia, _pos (se houver pós-lei); fig_pns_prevalence_type,
#           fig_pns_onset_age, fig_pns_onset_cohort, fig_pns_hazard_year,
#           fig_pns_flow_event
# Opções    PNS04_CACHE, PNS04_ONDA, PNS04_ANO_FIM, PNS04_INT, PNS04_OUT,
#           PNS04_B (permutações, padrão 499)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
library(fixest)


# Parâmetros ----

ARQUIVO        <- Sys.getenv("PNS04_CACHE", file.path(CACHE_DIR, "pns_uniao_cache.rds"))
ONDA           <- as.integer(Sys.getenv("PNS04_ONDA", "2019"))
ANO_FIM        <- as.integer(Sys.getenv("PNS04_ANO_FIM", "2018"))
PASTA_SAIDA    <- Sys.getenv("PNS04_OUT", OUT_DIR)
ARQUIVO_INT    <- Sys.getenv("PNS04_INT", file.path(OUT_DIR, "tab_cu28_intensidade.csv"))
PERMUTACOES    <- as.integer(Sys.getenv("PNS04_B", "499"))
ANO_INICIO     <- 2005L
ANO_REFERENCIA <- 2010L
GRUPOS         <- c("13-15", "16-17", "18-19")
NOMES_GRUPOS   <- paste0("g", sub("-", "_", GRUPOS))  # colunas indicadoras: g13_15 etc.
EF_NACIONAL    <- "uf^idade + uf^ano"
EF_INTENSIDADE <- "uf^idade + uf^ano + idade^ano"

tema <- tema_artigo(legenda_embaixo = TRUE) + theme(axis.text = element_text(colour = "grey20"))
salvar <- function(grafico, nome, altura = 9) {
  salvar_figura(grafico, nome, altura = altura, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)
}


# Dados ----

mulheres <- readRDS(ARQUIVO) |>
  filter(Ano == ONDA, idade >= 10L, !is.na(nasc_ano_n), nasc_ano_n < 9000L, !is.na(peso_domic)) |>
  mutate(
    uf        = uf_to_sigla(as.character(uf)),
    peso      = peso_domic,
    nao_sabe  = !is.na(inicio_sabe) & inicio_sabe != "Idade",
    inicio    = age_inicio_uniao,
    respondeu = !nao_sabe,
    uniu      = !is.na(inicio),
    coorte    = 5L * (nasc_ano_n %/% 5L)
  )
message(sprintf("Mulheres de 10 anos ou mais: %d | já se uniram, com idade: %d | não sabe: %d",
                nrow(mulheres), sum(mulheres$uniu), sum(mulheres$nao_sabe)))


# Descritivas ----

prevalencia <- mulheres |>
  filter(idade %in% 13:18) |>
  group_by(idade) |>
  summarise(
    n             = n(),
    n_uniao       = sum(!is.na(tipo_uniao)),
    qualquer      = 100 * weighted.mean(!is.na(tipo_uniao), peso),
    casamento     = 100 * weighted.mean(!is.na(tipo_uniao) & grepl("^Casamento", tipo_uniao), peso),
    uniao_estavel = 100 * weighted.mean(!is.na(tipo_uniao) & grepl("^Uni", tipo_uniao), peso),
    ja_uniu       = 100 * weighted.mean(uniu, peso),
    .groups = "drop"
  )
write_csv(prevalencia, file.path(PASTA_SAIDA, "tab_pns04_prevalencia.csv"))

grafico_tipo <- prevalencia |>
  select(idade, `Civil marriage` = casamento, `Consensual union` = uniao_estavel) |>
  pivot_longer(-idade) |>
  ggplot(aes(idade, value, colour = name, shape = name)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1.5) +
  scale_colour_manual(values = c("Civil marriage" = "#f0622d", "Consensual union" = "#2a78d6")) +
  scale_x_continuous(breaks = 13:18) +
  labs(x = "Age", y = "Share with a spouse or partner (%)") +
  tema
salvar(grafico_tipo, "fig_pns_prevalence_type", altura = 8)

idade_de_inicio <- mulheres |>
  filter(uniu, inicio %in% 10:40) |>
  group_by(inicio) |>
  summarise(peso = sum(peso), .groups = "drop")

grafico_idade <- ggplot(idade_de_inicio, aes(inicio, peso / 1e6)) +
  geom_col(fill = "#2a78d6", width = 0.85) +
  geom_vline(xintercept = c(15.5, 17.5), linewidth = 0.3, linetype = "dashed", colour = "grey30") +
  scale_x_continuous(breaks = seq(10, 40, 2)) +
  labs(x = "Age at start of first union", y = "Women (millions, weighted)") +
  tema
salvar(grafico_idade, "fig_pns_onset_age", altura = 8)

# Coortes: só quem já passou da idade limite; todas as mulheres no denominador.
LIMITES <- c(14L, 16L, 18L, 20L)
por_coorte <- map(LIMITES, function(limite_idade) {
  mulheres |>
    filter(respondeu, coorte >= 1950L, coorte + 4L + limite_idade <= ONDA) |>
    group_by(coorte) |>
    summarise(
      limite  = limite_idade,
      n       = n(),
      n_antes = sum(uniu & inicio < limite_idade),
      pct     = 100 * weighted.mean(uniu & inicio < limite_idade, peso),
      .groups = "drop"
    )
}) |>
  list_rbind()
write_csv(por_coorte, file.path(PASTA_SAIDA, "tab_pns04_coorte.csv"))

grafico_coorte <- por_coorte |>
  mutate(limite = factor(paste("Before", limite), levels = paste("Before", sort(unique(limite))))) |>
  ggplot(aes(coorte + 2, pct, colour = limite, shape = limite)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1.5) +
  scale_colour_manual(values = c("grey60", "#2a78d6", "#f0622d", "grey25")) +
  expand_limits(y = 0) +
  scale_x_continuous(breaks = seq(1952, 2002, 10), labels = function(x) paste0(x - 2, "–", x + 2)) +
  labs(x = "Birth cohort", y = "Women who started a first union (%)") +
  tema
salvar(grafico_coorte, "fig_pns_onset_cohort", altura = 9)


# Painel pessoa-idade e células UF x idade x ano ----
# A idade atual ainda não terminou: a última idade em risco é idade - 1, e uma
# união que começou na idade atual conta como censurada.

em_risco <- mulheres |>
  filter(respondeu, nasc_ano_n + 10L <= ANO_FIM) |>
  transmute(uf, peso, nascimento = nasc_ano_n, idade, inicio) |>
  mutate(
    ultima_idade = pmin(if_else(is.na(inicio), idade - 1L, inicio), idade - 1L),
    inicio       = if_else(!is.na(inicio) & inicio >= idade, NA_real_, as.numeric(inicio))
  ) |>
  filter(ultima_idade >= 10L)

celulas <- em_risco |>
  mutate(anos_em_risco = ultima_idade - 9L) |>
  uncount(anos_em_risco, .id = "k") |>
  mutate(
    idade  = 9L + k,
    ano    = nascimento + idade,
    evento = as.integer(!is.na(inicio) & inicio == idade)
  ) |>
  filter(idade <= 30L, ano >= 2000L, ano <= ANO_FIM) |>
  group_by(uf, idade, ano) |>
  summarise(h = sum(evento * peso) / sum(peso), peso = sum(peso), n = n(),
            eventos = sum(evento), .groups = "drop")

intensidade_uf <- read_csv(ARQUIVO_INT, show_col_types = FALSE) |> select(uf, int = int_B_z)

celulas <- celulas |>
  left_join(intensidade_uf, by = "uf") |>
  filter(idade >= 13L, idade <= 23L) |>
  mutate(
    grupo = case_when(idade <= 15L ~ "13-15", idade <= 17L ~ "16-17", idade <= 19L ~ "18-19", TRUE ~ "20-23"),
    t     = ano - 2018L,
    pos   = as.integer(ano >= 2020L)
  )
stopifnot(!anyNA(celulas$int))
for (k in seq_along(GRUPOS)) {
  celulas[[NOMES_GRUPOS[k]]] <- as.integer(celulas$grupo == GRUPOS[k])
}

taxa <- celulas |>
  group_by(grupo, ano) |>
  summarise(taxa = 100 * weighted.mean(h, peso), eventos = sum(eventos), n = sum(n), .groups = "drop")
write_csv(taxa, file.path(PASTA_SAIDA, "tab_pns04_taxa.csv"))

grafico_taxa <- ggplot(taxa, aes(ano, taxa)) +
  geom_line(linewidth = 0.4, colour = "#2a78d6") +
  geom_point(size = 1.1, colour = "#2a78d6") +
  facet_wrap(~ grupo, scales = "free_y") +
  expand_limits(y = 0) +
  scale_x_continuous(breaks = seq(2000, ANO_FIM, 4)) +
  labs(x = "Year (birth year + age)", y = "Women starting a first union, per year (% of those at risk)") +
  tema
salvar(grafico_taxa, "fig_pns_hazard_year")


# Funções de estimação ----

estimar <- function(formula, dados) {
  fepois(as.formula(formula), data = dados, weights = ~peso, cluster = ~uf, notes = FALSE)
}

# Coeficientes do estudo de evento, um bloco por grupo.
extrair_evento <- function(modelo, rotulo) {
  coefs <- as.data.frame(coeftable(modelo))
  map(seq_along(GRUPOS), function(k) {
    do_grupo <- coefs[grepl(sprintf(":%s$", NOMES_GRUPOS[k]), rownames(coefs)), ]
    tibble(modelo = rotulo, grupo = GRUPOS[k],
           ano = as.integer(sub("^ano::([0-9]+):.*$", "\\1", rownames(do_grupo))),
           estimativa = do_grupo[[1]], erro_padrao = do_grupo[[2]], valor_p = do_grupo[[4]])
  }) |>
    list_rbind()
}

# Coeficientes de i(grupo, termo): um por grupo.
extrair_por_grupo <- function(modelo, termo) {
  coefs <- as.data.frame(coeftable(modelo))
  coefs <- coefs[grepl(paste0("^grupo::.*:", termo, "$"), rownames(coefs)), , drop = FALSE]
  tibble(grupo = sub("^grupo::(.*):.*$", "\\1", rownames(coefs)),
         estimativa = coefs[[1]], erro_padrao = coefs[[2]], valor_p = coefs[[4]])
}

# p-valor por permutação: sorteia a intensidade entre as UFs, refaz o termo
# com `refazer_termo` e reestima.
p_permutacao <- function(dados, formula, refazer_termo, termo, observado) {
  simulados <- map(seq_len(PERMUTACOES), function(b) {
    sorteada <- setNames(sample(intensidade_uf$int), intensidade_uf$uf)
    dados_permutados <- refazer_termo(dados, unname(sorteada[dados$uf]))
    modelo <- tryCatch(estimar(formula, dados_permutados), error = function(e) NULL)
    if (is.null(modelo)) NULL else extrair_por_grupo(modelo, termo) |> select(grupo, s = estimativa)
  }) |>
    list_rbind()

  map_dbl(seq_len(nrow(observado)), function(i) {
    s <- simulados$s[simulados$grupo == observado$grupo[i]]
    (1 + sum(abs(s) >= abs(observado$estimativa[i]))) / (1 + length(s))
  })
}


# Estudo de evento ----

janela <- filter(celulas, ano >= ANO_INICIO, ano != 2019L)
termos_evento <- paste(sprintf("i(ano, %s, ref = %d)", NOMES_GRUPOS, ANO_REFERENCIA), collapse = " + ")

evento_nacional <- estimar(paste("h ~", termos_evento, "|", EF_NACIONAL), janela)

janela_intensidade <- janela
for (nome in NOMES_GRUPOS) janela_intensidade[[nome]] <- janela_intensidade[[nome]] * janela_intensidade$int
evento_intensidade <- estimar(paste("h ~", termos_evento, "|", EF_INTENSIDADE), janela_intensidade)

evento <- bind_rows(extrair_evento(evento_nacional, "National"),
                    extrair_evento(evento_intensidade, "Intensity"))
write_csv(evento, file.path(PASTA_SAIDA, "tab_pns04_evento.csv"))


# Tendência pré-lei ----

pre_lei <- janela |>
  filter(ano <= 2018L) |>
  mutate(g_t = t, int_t = int * t)

tendencia_nacional <- estimar(sprintf("h ~ i(grupo, g_t, ref = '20-23') | %s", EF_NACIONAL), pre_lei) |>
  extrair_por_grupo("g_t") |>
  mutate(modelo = "Trend per year", p_permutacao = NA_real_)

formula_tendencia_int <- sprintf("h ~ i(grupo, int_t, ref = '20-23') | %s", EF_INTENSIDADE)
tendencia_intensidade <- extrair_por_grupo(estimar(formula_tendencia_int, pre_lei), "int_t")
tendencia_intensidade$p_permutacao <- p_permutacao(
  pre_lei, formula_tendencia_int,
  function(dados, int) { dados$int_t <- int * dados$t; dados },
  "int_t", tendencia_intensidade
)
tendencia_intensidade$modelo <- "Trend per year x intensity"

tendencia <- bind_rows(tendencia_nacional, tendencia_intensidade)
write_csv(tendencia, file.path(PASTA_SAIDA, "tab_pns04_tendencia.csv"))


# Pós-lei (só com uma PNS posterior a 2019) ----

if (ANO_FIM >= 2020L) {
  com_pos <- mutate(janela, g_pos = pos, g_t = t, int_pos = int * pos, int_t = int * t)

  pos_simples <- estimar(sprintf("h ~ i(grupo, g_pos, ref = '20-23') | %s", EF_NACIONAL), com_pos) |>
    extrair_por_grupo("g_pos") |>
    mutate(modelo = "Post", p_permutacao = NA_real_)
  pos_tendencia <- estimar(sprintf("h ~ i(grupo, g_pos, ref = '20-23') + i(grupo, g_t, ref = '20-23') | %s",
                                   EF_NACIONAL), com_pos) |>
    extrair_por_grupo("g_pos") |>
    mutate(modelo = "Post + group trend", p_permutacao = NA_real_)

  formula_pos_int <- sprintf("h ~ i(grupo, int_pos, ref = '20-23') | %s", EF_INTENSIDADE)
  pos_intensidade <- extrair_por_grupo(estimar(formula_pos_int, com_pos), "int_pos")
  pos_intensidade$p_permutacao <- p_permutacao(
    com_pos, formula_pos_int,
    function(dados, int) { dados$int_pos <- int * dados$pos; dados },
    "int_pos", pos_intensidade
  )
  pos_intensidade$modelo <- "Post x intensity"

  write_csv(bind_rows(pos_simples, pos_tendencia, pos_intensidade),
            file.path(PASTA_SAIDA, "tab_pns04_pos.csv"))
}


# Figura do estudo de evento ----

pontos_evento <- evento |>
  bind_rows(crossing(modelo = c("National", "Intensity"), grupo = GRUPOS,
                     ano = ANO_REFERENCIA, estimativa = 0)) |>
  mutate(modelo = factor(modelo, levels = c("National", "Intensity"),
                         labels = c("National", "× state intensity")))

grafico_evento <- ggplot(pontos_evento, aes(ano, estimativa)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_errorbar(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                width = 0, linewidth = 0.4, colour = "#2a78d6", na.rm = TRUE) +
  geom_point(size = 1.1, colour = "#2a78d6") +
  facet_grid(grupo ~ modelo, scales = "free_y") +
  scale_x_continuous(breaks = seq(ANO_INICIO, ANO_FIM, 3)) +
  labs(x = "Year", y = sprintf("Coefficient relative to ages 20–23 (log points, ref. %d)", ANO_REFERENCIA)) +
  tema
salvar(grafico_evento, "fig_pns_flow_event", altura = 12)

message("\npns_04_inicio_uniao.R concluído.")
