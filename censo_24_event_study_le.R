# =============================================================================
# censo_24_event_study_le.R
# Modelo regional principal do Censo: tripla diferença por idade, 2010 e 2022
# =============================================================================
#
# Desenho (baseado em Le et al. 2024; idades 13-30, referência 20 anos)
#   em_uniao ~ idade x post x int + idade x post + idade x int + post x int
#              | idade + regiao + ano
#   post = 2022; int = intensidade pré-lei padronizada. theta_idade (idade x post
#   x int) diz se a união caiu mais, naquela idade, onde a intensidade era maior.
#   Linear e Poisson, com o peso amostral.
#
# Intensidades (efeito fixo e cluster no mesmo nível)
#   B    uniões aos 13-15 x (16 - idade), Censo 2000, microrregião (principal)
#   B12  a mesma medida com 12-15 anos
#   A    prevalência aos 13-18, Censo 2000, município
#   C    casamentos aos 14-15, Registro Civil 2012-2018, UF
#
# Também estima: resumo 13-18 vs 20-30 (sem os 19 anos), exposição contínua,
# controles regionais de 2000, efeitos fixos saturados, heterogeneidade e a
# versão só com 2022 (Le et al. "puro"), para comparação.
#
# Os regressores só variam por região x idade x ano: cada modelo é estimado
# em células (os coeficientes são os mesmos do modelo individual).
#
# Entradas  painel 13-30 (censo_07), intensidade (censo_23)
# Saídas    outputs/tab_es24_coefs.csv, tab_es24_resumo.csv; fig_le_event_study,
#           fig_le_event_study_versions, fig_le_pure_vs_ddd, fig_le_event_study_controls
# Opções    CENSO24_PAINEL, CENSO24_INT, CENSO24_OUT, CENSO24_COLAPSAR (0 = individual)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_censo.R"))
library(fixest)


# Parâmetros ----

RODAR_HETEROGENEIDADE <- TRUE
RODAR_SATURADO        <- TRUE
VERSOES               <- c("B", "B12", "A", "C")
IDADE_REFERENCIA      <- "20"
ref                   <- IDADE_REFERENCIA
FAMILIAS              <- c("LPM", "Poisson")
CONTROLES             <- c("urbanizacao_z", "log_renda_pc_z", "escol_mulheres_z")
COLAPSAR              <- Sys.getenv("CENSO24_COLAPSAR", "1") == "1"

ARQUIVO_PAINEL <- Sys.getenv("CENSO24_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO24_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
PASTA_SAIDA    <- Sys.getenv("CENSO24_OUT",    OUT_DIR)

for (arquivo in c(ARQUIVO_PAINEL, ARQUIVO_INT)) {
  if (!file.exists(arquivo)) stop("Arquivo não encontrado: ", arquivo, "\nRode censo_07 (13-30) e censo_23 antes.")
}

DEF_VERSOES <- list(
  B   = list(int = "int_B_z",                 regiao = "cod_micro", nome = "B: Census 2000, weighted (microregion)"),
  B12 = list(int = "int_B12_z",               regiao = "cod_micro", nome = "B12: ages 12-15 (microregion)"),
  A   = list(int = "intensidade_censo2000_z", regiao = "cod_mun",   nome = "A: Census 2000 prevalence (municipality)"),
  C   = list(int = "intensidade_rc_z",        regiao = "uf",        nome = "C: Civil Registry (state)")
)


# Dados ----

# Terço de renda dentro de cada ano (a renda nominal não se compara entre anos),
# com o peso amostral: 1, 2 ou 3; NA se a renda falta.
terco_ponderado <- function(renda, peso) {
  com_renda <- !is.na(renda)
  ordem <- order(renda[com_renda])
  acumulado <- cumsum(peso[com_renda][ordem]) / sum(peso[com_renda])
  terco <- rep(NA_integer_, length(renda))
  tercos_ordenados <- integer(sum(com_renda))
  tercos_ordenados[ordem] <- pmin(3L, as.integer(ceiling(acumulado * 3 - 1e-9)))
  terco[com_renda] <- tercos_ordenados
  terco
}

painel <- as_tibble(readRDS(ARQUIVO_PAINEL))
stopifnot(min(painel$idade) == 13L, max(painel$idade) == 30L,
          all(c("cod_micro", "urbano", "raca", "renda_pc", "exposto", "exposicao_lei") %in% names(painel)))

intensidade <- readRDS(ARQUIVO_INT) |>
  select(cod_micro, int_B_z, int_B12_z, all_of(CONTROLES))

mulheres <- painel |>
  filter(feminino == 1L) |>
  left_join(intensidade, by = "cod_micro") |>
  group_by(ano) |>
  mutate(terco_renda = terco_ponderado(renda_pc, peso)) |>
  ungroup() |>
  mutate(idade_f = relevel(factor(idade), ref = ref))
message(sprintf("Mulheres de 13-30: %d | %d microrregiões | %d municípios",
                nrow(mulheres), n_distinct(mulheres$cod_micro), n_distinct(mulheres$cod_mun)))
rm(painel)
invisible(gc())

# Dados de uma versão de intensidade, com os regressores derivados.
dados_da_versao <- function(versao) {
  def <- DEF_VERSOES[[versao]]
  mulheres |>
    mutate(int = .data[[def$int]], regiao = .data[[def$regiao]]) |>
    filter(!is.na(int), !is.na(regiao)) |>
    mutate(
      post_int      = post * int,
      exp_post_int  = exposto * post * int,         # 13-18 x 2022 x int
      expo_post_int = exposicao_lei * post * int,   # exposição contínua
      exp_int       = exposto * int,
      across(all_of(CONTROLES), ~ .x * post, .names = "{.col}_post")
    )
}


# Funções de estimação ----

# Colapsa em células pelas variáveis da fórmula e do cluster (mesmos
# coeficientes do modelo individual, muito menos memória).
colapsar_para <- function(dados, formula, cluster) {
  variaveis <- setdiff(union(intersect(all.vars(formula), names(dados)), cluster), c("em_uniao", "peso"))
  tabela <- data.table::as.data.table(dados)[, c(variaveis, "em_uniao", "peso"), with = FALSE]
  as.data.frame(tabela[, list(em_uniao = sum(em_uniao * peso) / sum(peso), peso = sum(peso)), by = variaveis])
}

ajustar <- function(formula, dados, familia, cluster = "regiao") {
  formula <- as.formula(formula)
  n_pessoas <- nrow(dados)
  if (COLAPSAR) dados <- colapsar_para(dados, formula, cluster)
  agrupamento <- as.formula(paste0("~", cluster))
  modelo <- tryCatch(
    if (familia == "LPM") {
      feols(formula, data = dados, weights = ~peso, cluster = agrupamento)
    } else {
      fepois(formula, data = dados, weights = ~peso, cluster = agrupamento)
    },
    error = function(e) {
      warning("Falhou: ", deparse(formula), " | ", conditionMessage(e))
      NULL
    }
  )
  if (!is.null(modelo)) modelo$n_individuos <- n_pessoas
  modelo
}

# Coeficientes cujo nome casa com `padrao`, com a idade quando houver.
extrair <- function(modelo, padrao, rotulo) {
  if (is.null(modelo)) return(NULL)
  coefs <- as.data.frame(coeftable(modelo))
  coefs$termo <- rownames(coefs)
  coefs <- coefs[grepl(padrao, coefs$termo), , drop = FALSE]
  if (nrow(coefs) == 0) return(NULL)
  tibble(rotulo, termo = coefs$termo,
         idade = suppressWarnings(as.integer(sub("^idade_f::([0-9]+):.*$", "\\1", coefs$termo))),
         estimativa = coefs[["Estimate"]], erro_padrao = coefs[["Std. Error"]], valor_p = coefs[[4]],
         n_obs = modelo$n_individuos)
}

resultados <- list()
guardar <- function(tabela, versao, familia, especificacao, grupo = "all") {
  if (is.null(tabela)) return(invisible(NULL))
  resultados[[length(resultados) + 1]] <<- mutate(tabela, versao = versao, familia = familia,
                                                  especificacao = especificacao, grupo = grupo)
}


# Fórmulas ----

PSI_PHI <- sprintf("i(idade_f, post, ref = '%1$s') + i(idade_f, int, ref = '%1$s') + post_int", ref)
EF_BASE <- "idade + regiao + ano"
EF_SATURADO <- "regiao^idade + regiao^ano + idade^ano"
THETA_POR_IDADE <- "^idade_f::[0-9]+:post_int$"

FORMULA_EVENTO   <- sprintf("em_uniao ~ i(idade_f, post_int, ref = '%s') + %s | %s", ref, PSI_PHI, EF_BASE)
FORMULA_RESUMO   <- sprintf("em_uniao ~ exp_post_int + %s | %s", PSI_PHI, EF_BASE)
FORMULA_CONTINUA <- sprintf("em_uniao ~ expo_post_int + %s | %s", PSI_PHI, EF_BASE)

# Controles regionais: no resumo e no estudo de evento por idade.
controles_resumo <- paste(vapply(CONTROLES, function(x) {
  sprintf("%1$s:exposto:post + %1$s:post + i(idade_f, %1$s, ref = '%2$s')", x, ref)
}, character(1)), collapse = " + ")
controles_por_idade <- paste(vapply(CONTROLES, function(x) {
  sprintf("%1$s_post + i(idade_f, %1$s_post, ref = '%2$s') + i(idade_f, %1$s, ref = '%2$s')", x, ref)
}, character(1)), collapse = " + ")
FORMULA_RESUMO_CONTROLES <- sprintf("em_uniao ~ exp_post_int + %s + %s | %s", PSI_PHI, controles_resumo, EF_BASE)

GRUPOS_HETEROGENEIDADE <- list(
  "Urban"            = quote(urbano == 1L),
  "Rural"            = quote(urbano == 0L),
  "White"            = quote(raca == "branca"),
  "Black or brown"   = quote(raca == "preta_parda"),
  "Income tercile 1" = quote(terco_renda == 1L),
  "Income tercile 2" = quote(terco_renda == 2L),
  "Income tercile 3" = quote(terco_renda == 3L)
)


# Estimação ----

for (versao in VERSOES) {
  dados <- dados_da_versao(versao)
  sem_19 <- filter(dados, idade != 19L)  # 19 anos: exposição parcial à lei
  com_controles_sem_19 <- filter(sem_19, if_all(all_of(CONTROLES), ~ !is.na(.x)))
  so_2022 <- filter(dados, ano == 2022L)
  message(sprintf("[%s] %d linhas | %d regiões", versao, nrow(dados), n_distinct(dados$regiao)))

  for (familia in FAMILIAS) {
    # Estudo de evento por idade: theta e psi
    modelo <- ajustar(FORMULA_EVENTO, dados, familia)
    guardar(extrair(modelo, THETA_POR_IDADE, "theta"), versao, familia, "Event study")
    guardar(extrair(modelo, "^idade_f::[0-9]+:post$", "psi"), versao, familia, "Event study")

    # Resumo, exposição contínua e controles regionais
    guardar(extrair(ajustar(FORMULA_RESUMO, sem_19, familia), "^exp_post_int$", "beta"),
            versao, familia, "Summary")
    guardar(extrair(ajustar(FORMULA_CONTINUA, dados, familia), "^expo_post_int$", "beta"),
            versao, familia, "Continuous exposure")
    guardar(extrair(ajustar(FORMULA_RESUMO_CONTROLES, com_controles_sem_19, familia), "^exp_post_int$", "beta"),
            versao, familia, "Summary + regional controls")

    if (versao == "B") {
      formula <- sprintf("em_uniao ~ i(idade_f, post_int, ref = '%s') + %s + %s | %s",
                         ref, PSI_PHI, controles_por_idade, EF_BASE)
      guardar(extrair(ajustar(formula, filter(dados, if_all(all_of(CONTROLES), ~ !is.na(.x))), familia),
                      THETA_POR_IDADE, "theta"),
              versao, familia, "Event study + regional controls")
    }

    # Só 2022 (Le et al. "puro"): compara intensidades no mesmo ano
    guardar(extrair(ajustar("em_uniao ~ exp_int | idade + regiao", filter(so_2022, idade != 19L), familia),
                    "^exp_int$", "beta"),
            versao, familia, "Pure Le et al. (2022 only): summary")
    guardar(extrair(ajustar(sprintf("em_uniao ~ i(idade_f, int, ref = '%s') | idade + regiao", ref), so_2022, familia),
                    "^idade_f::[0-9]+:int$", "theta"),
            versao, familia, "Pure Le et al. (2022 only): event study")

    if (versao == "B" && RODAR_SATURADO) {
      guardar(extrair(ajustar(sprintf("em_uniao ~ exp_post_int | %s", EF_SATURADO), sem_19, familia),
                      "^exp_post_int$", "beta"),
              versao, familia, "Summary, saturated FE")
      guardar(extrair(ajustar(sprintf("em_uniao ~ i(idade_f, post_int, ref = '%s') | %s", ref, EF_SATURADO),
                              dados, familia), THETA_POR_IDADE, "theta"),
              versao, familia, "Event study, saturated FE")
    }

    if (versao == "B" && RODAR_HETEROGENEIDADE) {
      for (grupo in names(GRUPOS_HETEROGENEIDADE)) {
        do_grupo <- filter(sem_19, !!GRUPOS_HETEROGENEIDADE[[grupo]])
        guardar(extrair(ajustar(FORMULA_RESUMO, do_grupo, familia), "^exp_post_int$", "beta"),
                versao, familia, "Heterogeneity", grupo = grupo)
      }
    }
  }
}


# Tabelas ----

coefs <- bind_rows(resultados) |>
  mutate(
    ic_inf = estimativa - 1.96 * erro_padrao,
    ic_sup = estimativa + 1.96 * erro_padrao,
    pct_por_dp = if_else(familia == "Poisson", 100 * (exp(estimativa) - 1), NA_real_)
  ) |>
  relocate(versao, familia, especificacao, grupo, rotulo, idade)
write_csv(coefs, file.path(PASTA_SAIDA, "tab_es24_coefs.csv"))

resumo <- coefs |>
  filter(rotulo == "beta") |>
  select(versao, familia, especificacao, grupo, estimativa, erro_padrao, valor_p, pct_por_dp, n_obs)
write_csv(resumo, file.path(PASTA_SAIDA, "tab_es24_resumo.csv"))

message("\nCoeficientes resumo:")
print(arrange(resumo, versao, especificacao, grupo, familia), n = 200)


# Figuras ----

tema <- tema_censo()
COR <- "#2a78d6"
afastar <- position_dodge(width = 0.55)

# theta por idade, com a idade de referência em zero e a escala de apresentação
# (p.p. no linear, log-pontos no Poisson).
theta_por_idade <- function(filtro) {
  estimados <- coefs |> filter(rotulo == "theta") |> filter(!!filtro)
  referencia <- estimados |>
    distinct(versao, familia, especificacao) |>
    mutate(idade = as.integer(ref), estimativa = 0, ic_inf = NA_real_, ic_sup = NA_real_)
  bind_rows(estimados, referencia) |>
    mutate(
      escala = if_else(familia == "LPM", 100, 1),
      across(c(estimativa, ic_inf, ic_sup), ~ .x * escala),
      painel = factor(if_else(familia == "LPM", "Linear model (p.p. per SD)", "Poisson model (log points per SD)"),
                      levels = c("Linear model (p.p. per SD)", "Poisson model (log points per SD)"))
    )
}

# Eixo de idade em 2022, com a idade na data da lei no eixo de cima.
eixo_idade <- scale_x_continuous(breaks = 13:30, labels = function(x) ifelse(x %% 2 == 1, x, ""),
                                 sec.axis = sec_axis(~ . - 3.4, name = "Age on 12 March 2019",
                                                     breaks = seq(10, 26, 2)))
marcas <- marcas_idade(as.integer(ref))

principal <- theta_por_idade(quote(versao == "B" & especificacao == "Event study"))
if (nrow(principal) > 0) {
  grafico <- ggplot(principal, aes(idade, estimativa)) +
    marcas +
    geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0, linewidth = 0.5, colour = COR, na.rm = TRUE) +
    geom_point(size = 1.6, colour = COR) +
    facet_wrap(~ painel, scales = "free_y") +
    eixo_idade +
    labs(x = "Age in 2022", y = "Age × post × intensity coefficient") +
    tema
  salvar_figura(grafico, "fig_le_event_study", altura = 8.5, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)
}

nome_da_versao <- function(x) vapply(x, function(k) DEF_VERSOES[[k]]$nome, "")
versoes <- theta_por_idade(quote(familia == "Poisson" & especificacao == "Event study" & versao %in% c("A", "B", "C")))
if (nrow(versoes) > 0) {
  grafico <- ggplot(versoes, aes(idade, estimativa, colour = versao, shape = versao)) +
    marcas +
    geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0, linewidth = 0.45, position = afastar, na.rm = TRUE) +
    geom_point(size = 1.5, position = afastar) +
    eixo_idade +
    scale_colour_manual(values = c("A" = "#7a7a7a", "B" = "#2a78d6", "C" = "#eb6834"), labels = nome_da_versao) +
    scale_shape_manual(values = c(A = 15, B = 16, C = 17), labels = nome_da_versao) +
    guides(colour = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) +
    labs(x = "Age in 2022", y = "Age × post × intensity (log points per SD)") +
    tema
  salvar_figura(grafico, "fig_le_event_study_versions", altura = 10, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)
}

puro_vs_tripla <- coefs |>
  filter(versao == "B", familia == "Poisson", rotulo == "theta",
         especificacao %in% c("Event study", "Pure Le et al. (2022 only): event study")) |>
  mutate(desenho = if_else(especificacao == "Event study", "Triple difference (2010 and 2022)",
                           "Pure Le et al. (2022 only)"))
if (nrow(puro_vs_tripla) > 0) {
  puro_vs_tripla <- bind_rows(puro_vs_tripla,
                              puro_vs_tripla |> distinct(desenho) |> mutate(idade = as.integer(ref), estimativa = 0))
  grafico <- ggplot(puro_vs_tripla, aes(idade, estimativa, colour = desenho, shape = desenho)) +
    marcas +
    geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0, linewidth = 0.45,
                  position = position_dodge(width = 0.5), na.rm = TRUE) +
    geom_point(size = 1.5, position = position_dodge(width = 0.5)) +
    eixo_idade +
    scale_colour_manual(values = c("#2a78d6", "#eb6834")) +
    scale_shape_manual(values = c(16, 17)) +
    labs(x = "Age in 2022", y = "Coefficient (log points per SD)") +
    tema
  salvar_figura(grafico, "fig_le_pure_vs_ddd", altura = 8.5, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)
}

com_controles <- theta_por_idade(quote(versao == "B" & especificacao %in% c("Event study", "Event study + regional controls")))
if (nrow(com_controles) > 0) {
  com_controles <- mutate(com_controles, desenho = if_else(especificacao == "Event study", "Baseline",
                                                           "With regional controls × age × post"))
  grafico <- ggplot(com_controles, aes(idade, estimativa, colour = desenho, shape = desenho)) +
    marcas +
    geom_errorbar(aes(ymin = ic_inf, ymax = ic_sup), width = 0, linewidth = 0.45, position = afastar, na.rm = TRUE) +
    geom_point(size = 1.4, position = afastar) +
    facet_wrap(~ painel, scales = "free_y") +
    eixo_idade +
    scale_colour_manual(values = c("#2a78d6", "#eb6834")) +
    scale_shape_manual(values = c(16, 17)) +
    labs(x = "Age in 2022", y = "Age × post × intensity coefficient") +
    tema
  salvar_figura(grafico, "fig_le_event_study_controls", altura = 9.5, pasta = PASTA_SAIDA,
                copiar_overleaf = PASTA_SAIDA == OUT_DIR)
}

message("\ncenso_24_event_study_le.R concluído.")
