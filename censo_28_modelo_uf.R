# =============================================================================
# censo_28_modelo_uf.R
# Modelo regional por UF, com a intensidade B agregada por estado
# =============================================================================
#
# Para que serve
#   Ponte com a PNADC, que só identifica a UF. Não substitui o modelo por
#   microrregião (censo_24).
#
# O que estima (células UF x idade x ano; erro agrupado por UF)
#   - Estudo de evento por idade (como o censo_24), 2010 e 2022.
#   - Resumo 13-18 vs 20-30, com e sem controles.
#   - Três Censos (como o censo_25): mudança pré, pós e excesso.
#   - Ponte com os grupos de idade da PNADC (referência 24-30), com efeitos
#     fixos saturados.
#   Com só 27 UFs, o resumo e a ponte têm também p-valor por permutação: a
#   intensidade é sorteada entre as UFs e o modelo é reestimado.
#
# Entradas  painel 13-30 (censo_07), cache de 2000 (censo_25), intensidade (censo_23)
# Saídas    outputs/tab_cu28_intensidade.csv, _evento, _resumo, _ponte; fig_census_uf_event
# Opções    CENSO28_PAINEL, CENSO28_2000, CENSO28_INT, CENSO28_OUT, CENSO28_B (padrão 499)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_intensidade_uf.R"))
library(fixest)


# Parâmetros ----

ARQUIVO_PAINEL <- Sys.getenv("CENSO28_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO28_2000",   file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO28_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
PASTA_SAIDA    <- Sys.getenv("CENSO28_OUT",    OUT_DIR)
PERMUTACOES    <- as.integer(Sys.getenv("CENSO28_B", "499"))
FAMILIAS       <- c("LPM", "Poisson")
CONTROLES      <- c("urbanizacao_z", "log_renda_pc_z", "escol_mulheres_z")


# Dados ----

intensidade_uf <- carregar_intensidade_uf(ARQUIVO_2000, ARQUIVO_INT)
write_csv(intensidade_uf, file.path(PASTA_SAIDA, "tab_cu28_intensidade.csv"))
message(sprintf("%d UFs | correlação da intensidade completa com a da metade 0: %.3f",
                nrow(intensidade_uf), cor(intensidade_uf$int_B, intensidade_uf$int_B_half0)))

# Médias ponderadas por UF x idade x ano.
colapsar_por_uf <- function(dados) {
  data.table::as.data.table(dados)[
    , list(em_uniao = sum(em_uniao * peso) / sum(peso), peso = sum(peso), n_ind = .N),
    by = c("uf", "idade", "ano")
  ] |>
    as.data.frame()
}

celulas_2010_2022 <- as_tibble(readRDS(ARQUIVO_PAINEL)) |>
  filter(feminino == 1L, ano %in% c(2010L, 2022L)) |>
  select(uf, idade, ano, em_uniao, peso) |>
  colapsar_por_uf()
invisible(gc())

# 2000: só a metade 1 dos domicílios (a metade 0 dá a intensidade).
celulas_2000 <- readRDS(ARQUIVO_2000) |>
  filter(half == 1L, !is.na(em_uniao)) |>
  mutate(uf = uf_to_sigla(substr(as.character(cod_mun), 1, 2))) |>
  select(uf, idade, ano, em_uniao, peso) |>
  colapsar_por_uf()
invisible(gc())

celulas <- bind_rows(celulas_2000, celulas_2010_2022) |>
  left_join(select(intensidade_uf, uf, int_B_z, int_B_z_half0, all_of(CONTROLES)), by = "uf") |>
  mutate(
    idade_f = relevel(factor(idade), ref = "20"),
    exposto = case_when(idade <= 18L ~ 1L, idade >= 20L ~ 0L, TRUE ~ NA_integer_),
    grupo   = case_when(idade <= 15L ~ "13-15", idade <= 17L ~ "16-17", idade <= 19L ~ "18-19",
                        idade <= 23L ~ "20-23", TRUE ~ "24-30"),
    post    = as.integer(ano == 2022L),
    d00     = as.integer(ano == 2000L),
    d22     = as.integer(ano == 2022L)
  )
stopifnot(!anyNA(celulas$int_B_z))


# Funções ----

ajustar <- function(formula, dados, familia) {
  formula <- as.formula(formula)
  if (familia == "LPM") {
    feols(formula, data = dados, weights = ~peso, cluster = ~uf, notes = FALSE)
  } else {
    fepois(formula, data = dados, weights = ~peso, cluster = ~uf, notes = FALSE)
  }
}

# Cria os regressores que dependem da intensidade `valor_int`.
com_intensidade <- function(dados, valor_int) {
  mutate(dados,
         int = valor_int,
         post_int = post * int, exp_post_int = exposto * post * int, int_post = post * int,
         int00 = d00 * int, int22 = d22 * int,
         exp00 = exposto * d00 * int, exp22 = exposto * d22 * int)
}

# Termos de controle interagidos com exposição e período (`sufixos`).
termos_controles <- function(sufixos) {
  interacoes <- unlist(lapply(CONTROLES, function(x) sprintf("%s:exposto:%s + %s:%s", x, sufixos, x, sufixos)))
  paste(c(interacoes, sprintf("i(idade_f, %s, ref = '20')", CONTROLES)), collapse = " + ")
}

# Coeficientes simulados: sorteia a intensidade entre as UFs e reestima.
simular_permutacoes <- function(dados, coluna_int, formula, termo, familia) {
  vapply(seq_len(PERMUTACOES), function(b) {
    sorteada <- setNames(sample(intensidade_uf[[coluna_int]]), intensidade_uf$uf)
    modelo <- tryCatch(ajustar(formula, com_intensidade(dados, unname(sorteada[dados$uf])), familia),
                       error = function(e) NULL)
    if (is.null(modelo) || !termo %in% names(coef(modelo))) NA_real_ else coef(modelo)[[termo]]
  }, numeric(1))
}

p_permutacao <- function(observado, simulados) {
  simulados <- simulados[!is.na(simulados)]
  (1 + sum(abs(simulados) >= abs(observado))) / (1 + length(simulados))
}


# Fórmulas ----

PSI_PHI <- "i(idade_f, post, ref = '20') + i(idade_f, int, ref = '20') + post_int"
FORMULA_EVENTO <- sprintf("em_uniao ~ i(idade_f, post_int, ref = '20') + %s | idade + uf + ano", PSI_PHI)
formula_resumo <- function(com_controles) {
  sprintf("em_uniao ~ exp_post_int + %s%s | idade + uf + ano", PSI_PHI,
          if (com_controles) paste0(" + ", termos_controles("post")) else "")
}
formula_tres_censos <- function(com_controles) {
  sprintf(paste("em_uniao ~ exp00 + exp22 + i(idade_f, d00, ref = '20') + i(idade_f, d22, ref = '20')",
                "+ i(idade_f, int, ref = '20') + int00 + int22%s | idade + uf + ano"),
          if (com_controles) paste0(" + ", termos_controles(c("d00", "d22"))) else "")
}
FORMULA_PONTE <- "em_uniao ~ i(grupo, int_post, ref = '24-30') | uf^idade + uf^ano + idade^ano"


# Estimação ----

so_2010_2022 <- filter(celulas, ano != 2000L)
resumo_2010_2022 <- filter(so_2010_2022, idade != 19L)
tres_censos <- filter(celulas, idade != 19L)

evento <- list()
resumo <- list()
ponte  <- list()

for (familia in FAMILIAS) {
  # Estudo de evento por idade
  modelo <- ajustar(FORMULA_EVENTO, com_intensidade(so_2010_2022, so_2010_2022$int_B_z), familia)
  coefs <- as.data.frame(coeftable(modelo))
  coefs <- coefs[grepl("^idade_f::[0-9]+:post_int$", rownames(coefs)), ]
  evento[[familia]] <- tibble(familia = familia,
                              idade = as.integer(sub("^idade_f::([0-9]+):.*$", "\\1", rownames(coefs))),
                              estimativa = coefs[[1]], erro_padrao = coefs[[2]], valor_p = coefs[[4]])

  for (com_controles in c(FALSE, TRUE)) {
    especificacao <- if (com_controles) "Regional controls" else "Baseline"

    # Resumo 2010-2022, com permutação
    modelo <- ajustar(formula_resumo(com_controles),
                      com_intensidade(resumo_2010_2022, resumo_2010_2022$int_B_z), familia)
    beta <- coef(modelo)[["exp_post_int"]]
    simulados <- simular_permutacoes(resumo_2010_2022, "int_B_z", formula_resumo(com_controles),
                                     "exp_post_int", familia)
    resumo[[length(resumo) + 1]] <- tibble(
      familia = familia, especificacao = especificacao, quantidade = "post_2010_2022",
      estimativa = beta, erro_padrao = se(modelo)[["exp_post_int"]], valor_p = pvalue(modelo)[["exp_post_int"]],
      p_permutacao = p_permutacao(beta, simulados))

    # Três Censos: pré, pós e excesso
    modelo <- ajustar(formula_tres_censos(com_controles),
                      com_intensidade(tres_censos, tres_censos$int_B_z_half0), familia)
    b00 <- coef(modelo)[["exp00"]]
    b22 <- coef(modelo)[["exp22"]]
    V <- vcov(modelo)[c("exp00", "exp22"), c("exp00", "exp22")]
    excesso <- b22 + 1.2 * b00
    se_excesso <- sqrt(1.44 * V[1, 1] + V[2, 2] + 2.4 * V[1, 2])
    resumo[[length(resumo) + 1]] <- tibble(
      familia = familia, especificacao = especificacao,
      quantidade  = c("mudanca_pre", "mudanca_pos", "excesso"),
      estimativa  = c(-b00, b22, excesso),
      erro_padrao = c(sqrt(V[1, 1]), sqrt(V[2, 2]), se_excesso),
      valor_p     = 2 * pnorm(-abs(c(b00 / sqrt(V[1, 1]), b22 / sqrt(V[2, 2]), excesso / se_excesso))),
      p_permutacao = NA_real_)
  }

  # Ponte com a PNADC, com permutação
  modelo <- ajustar(FORMULA_PONTE, com_intensidade(so_2010_2022, so_2010_2022$int_B_z), familia)
  coefs <- as.data.frame(coeftable(modelo))
  simulados <- do.call(rbind, lapply(seq_len(PERMUTACOES), function(b) {
    sorteada <- setNames(sample(intensidade_uf$int_B_z), intensidade_uf$uf)
    modelo_sorteado <- tryCatch(
      ajustar(FORMULA_PONTE, com_intensidade(so_2010_2022, unname(sorteada[so_2010_2022$uf])), familia),
      error = function(e) NULL)
    if (is.null(modelo_sorteado)) NULL else coef(modelo_sorteado)[rownames(coefs)]
  }))
  ponte[[familia]] <- tibble(
    fonte = "Census", familia = familia,
    grupo = sub("^grupo::(.*):int_post$", "\\1", rownames(coefs)),
    estimativa = coefs[[1]], erro_padrao = coefs[[2]], valor_p = coefs[[4]],
    p_permutacao = vapply(seq_len(nrow(coefs)), function(i) p_permutacao(coefs[[1]][i], simulados[, i]), numeric(1)))
}

evento <- bind_rows(evento)
resumo <- bind_rows(resumo)
ponte  <- bind_rows(ponte)
write_csv(evento, file.path(PASTA_SAIDA, "tab_cu28_evento.csv"))
write_csv(resumo, file.path(PASTA_SAIDA, "tab_cu28_resumo.csv"))
write_csv(ponte,  file.path(PASTA_SAIDA, "tab_cu28_ponte.csv"))
print(mutate(resumo, across(where(is.numeric), \(x) round(x, 4))), n = 30, width = Inf)


# Figura ----

pontos <- bind_rows(evento, crossing(familia = FAMILIAS, idade = 20L, estimativa = 0)) |>
  mutate(familia = if_else(familia == "LPM", "Linear", "Poisson"))

grafico <- ggplot(pontos, aes(idade, estimativa)) +
  annotate("rect", xmin = 12.5, xmax = 18.5, ymin = -Inf, ymax = Inf, fill = "grey93") +
  annotate("rect", xmin = 18.5, xmax = 19.5, ymin = -Inf, ymax = Inf, fill = "grey97") +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_errorbar(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                width = 0, linewidth = 0.45, colour = "#2a78d6", na.rm = TRUE) +
  geom_point(size = 1.2, colour = "#2a78d6") +
  facet_wrap(~ familia, scales = "free_y") +
  scale_x_continuous(breaks = seq(13, 29, 2)) +
  labs(x = "Age in 2022", y = "Age × post × intensity coefficient (per SD across states)") +
  tema_artigo()
salvar_figura(grafico, "fig_census_uf_event", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\ncenso_28_modelo_uf.R concluído.")
