# =============================================================================
# censo_30_controles_2010.R
# A data dos controles regionais muda o resultado de 2010-2022?
# =============================================================================
#
# Por quê
#   Os controles regionais do modelo principal são de 2000. Os de 2022 não
#   servem, porque são posteriores à lei. Este script compara com controles de
#   2010 e com a variação 2000-2010.
#
# Controles de 2010, por microrregião
#   Urbanização (V1006), log da renda per capita (V6531, em salários mínimos de
#   R$ 510) e % de mulheres de 25+ com fundamental completo (V6400 = 2 a 4). O
#   Censo 2010 não traz anos de estudo, então esta medida difere da de 2000.
#
# Especificações
#   Sem controles, controles 2000, controles 2010, e controles 2000 + variação
#   até 2010. No Censo, por microrregião e por UF (com permutação na UF). Na
#   PNADC, por UF, com permutação.
#   Conferência: em Poisson por microrregião, +0,054 e -0,001, como no censo_24.
#
# Memória
#   O cache completo da PNADC é lido sem cópia (setDT) e reduzido às colunas
#   necessárias logo na leitura.
#
# Entradas  Censo 2010 (parquet do censobr), painel 13-30 (censo_07), cache de
#           2000 (censo_25), intensidade (censo_23), pnadc_anual_cache.rds
# Saídas    data/cache/censo_controles_micro_2010.rds; outputs/tab_ct30_controles.csv,
#           _correlacoes, _censo, _idade, _pnadc; fig_census_controls_2010
# Opções    CENSO30_2010 (rds de teste no lugar do parquet), CENSO30_PAINEL,
#           CENSO30_2000, CENSO30_INT, CENSO30_ANUAL, CENSO30_MAPA, CENSO30_OUT,
#           CENSO30_B (permutações, padrão 499)
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_microrregiao.R"))
source(here::here("scripts", "util_intensidade_uf.R"))
library(data.table)
library(fixest)


# Parâmetros ----

ENTRADA_2010   <- Sys.getenv("CENSO30_2010", "")
ARQUIVO_PAINEL <- Sys.getenv("CENSO30_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO30_2000",   file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO30_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
ARQUIVO_PNADC  <- Sys.getenv("CENSO30_ANUAL",  file.path(CACHE_DIR, "pnadc_anual_cache.rds"))
PASTA_SAIDA    <- Sys.getenv("CENSO30_OUT",    OUT_DIR)
ARQUIVO_MAPA   <- Sys.getenv("CENSO30_MAPA",   file.path(CACHE_DIR, "mapa_municipio_microrregiao_ibge.csv"))
PERMUTACOES    <- as.integer(Sys.getenv("CENSO30_B", "499"))
SALARIO_MINIMO_2010 <- 510
FAMILIAS <- c("LPM", "Poisson")
padronizar <- function(x) as.numeric(scale(x))


# Controles de 2010 por microrregião ----

if (nzchar(ENTRADA_2010)) {
  pessoas_2010 <- readRDS(ENTRADA_2010)
} else {
  invisible(censobr::read_population(year = 2010, showProgress = FALSE))
  parquet_2010 <- list.files(censobr::get_censobr_cache_dir(), pattern = "^2010_population.*\\.parquet$",
                             recursive = TRUE, full.names = TRUE)
  if (length(parquet_2010) == 0) stop("Parquet do Censo 2010 não encontrado no cache do censobr.")
  pessoas_2010 <- arrow::read_parquet(parquet_2010[1],
                                      col_select = c("code_muni", "V0010", "V0601", "V6036", "V1006", "V6531", "V6400"))
}

pessoas_2010 <- as.data.table(pessoas_2010)[, list(
  cod_mun  = suppressWarnings(as.integer(code_muni)),
  peso     = as.numeric(V0010),
  mulher25 = as.integer(V0601) == 2L & as.integer(V6036) >= 25L,
  urbano   = as.integer(as.integer(V1006) == 1L),
  renda    = as.numeric(V6531) / SALARIO_MINIMO_2010,
  instrucao = as.integer(V6400)
)]
pessoas_2010 <- merge(pessoas_2010, as.data.table(carregar_mapa_microrregiao(ARQUIVO_MAPA))[, list(cod_mun, cod_micro)],
                      by = "cod_mun")

controles_2010 <- as.data.frame(pessoas_2010[, list(
  urbanizacao    = weighted.mean(urbano, peso, na.rm = TRUE),
  renda_pc_media = weighted.mean(renda, peso, na.rm = TRUE),
  # % das mulheres de 25+ (com instrução informada) com fundamental completo ou mais
  escol_mulheres = sum((peso * (instrucao %in% 2:4))[mulher25 & instrucao %in% 1:4]) /
    sum(peso[mulher25 & instrucao %in% 1:4]),
  pop_total      = sum(peso)
), by = cod_micro])
rm(pessoas_2010)
invisible(gc())
controles_2010$log_renda_pc <- log(controles_2010$renda_pc_media)

saveRDS(controles_2010, file.path(if (nzchar(ENTRADA_2010)) PASTA_SAIDA else CACHE_DIR,
                                  "censo_controles_micro_2010.rds"))
write_csv(controles_2010, file.path(PASTA_SAIDA, "tab_ct30_controles.csv"))


# Controles de 2000 e 2010, padronizados, por microrregião e por UF ----

controles_2000 <- as.data.frame(readRDS(ARQUIVO_INT)) |>
  transmute(cod_micro, int_B_z, urb00 = urbanizacao, rend00 = log(renda_pc_media),
            esc00 = escol_mulheres, pop00 = pop_total)

# Uma linha por região, com os níveis de 2000 e 2010: cria as versões
# padronizadas (x00_*, x10_*) e as variações 2000-2010 (dx_*).
padronizar_controles <- function(tabela) {
  mutate(tabela,
         x00_urb = padronizar(urb00), x00_ren = padronizar(rend00), x00_esc = padronizar(esc00),
         x10_urb = padronizar(urb10), x10_ren = padronizar(rend10), x10_esc = padronizar(esc10),
         dx_urb  = padronizar(urb10 - urb00), dx_ren = padronizar(rend10 - rend00))
}

controles_micro <- controles_2000 |>
  inner_join(transmute(controles_2010, cod_micro, urb10 = urbanizacao, rend10 = log_renda_pc,
                       esc10 = escol_mulheres, pop10 = pop_total), by = "cod_micro") |>
  filter(if_all(c(urb00, rend00, esc00, urb10, rend10, esc10, int_B_z), ~ is.finite(.x))) |>
  padronizar_controles()

controles_uf <- controles_micro |>
  mutate(uf = uf_to_sigla(substr(as.character(cod_micro), 1, 2))) |>
  group_by(uf) |>
  summarise(
    urb00 = weighted.mean(urb00, pop00), rend00 = log(weighted.mean(exp(rend00), pop00)),
    esc00 = weighted.mean(esc00, pop00),
    urb10 = weighted.mean(urb10, pop10), rend10 = log(weighted.mean(exp(rend10), pop10)),
    esc10 = weighted.mean(esc10, pop10),
    .groups = "drop"
  ) |>
  padronizar_controles() |>
  left_join(carregar_intensidade_uf(ARQUIVO_2000, ARQUIVO_INT) |> select(uf, int = int_B_z), by = "uf")

# Correlação da intensidade com os controles, e dos controles de 2000 com os de 2010
correlacoes <- function(tabela, nivel, coluna_int) {
  tibble(
    nivel = nivel, controle = c("urb", "ren", "esc"),
    int_x00 = c(cor(tabela[[coluna_int]], tabela$x00_urb), cor(tabela[[coluna_int]], tabela$x00_ren),
                cor(tabela[[coluna_int]], tabela$x00_esc)),
    int_x10 = c(cor(tabela[[coluna_int]], tabela$x10_urb), cor(tabela[[coluna_int]], tabela$x10_ren),
                cor(tabela[[coluna_int]], tabela$x10_esc)),
    x00_x10 = c(cor(tabela$x00_urb, tabela$x10_urb), cor(tabela$x00_ren, tabela$x10_ren),
                cor(tabela$x00_esc, tabela$x10_esc))
  )
}
write_csv(bind_rows(correlacoes(controles_micro, "Microregion", "int_B_z"),
                    correlacoes(controles_uf, "State", "int")),
          file.path(PASTA_SAIDA, "tab_ct30_correlacoes.csv"))


# Especificações ----

ESPECIFICACOES <- list(
  "Baseline"               = character(0),
  "Controls 2000"          = c("x00_urb", "x00_ren", "x00_esc"),
  "Controls 2010"          = c("x10_urb", "x10_ren", "x10_esc"),
  "Controls 2000 + change" = c("x00_urb", "x00_ren", "x00_esc", "dx_urb", "dx_ren")
)
TODOS_CONTROLES <- unique(unlist(ESPECIFICACOES))

# Termos de controle no resumo e no estudo de evento por idade.
termos_resumo <- function(controles) {
  if (!length(controles)) return("")
  paste0(" + ", paste(sprintf("%1$s:exposto:post + %1$s:post + i(idade_f, %1$s, ref = '20')", controles),
                      collapse = " + "))
}
termos_por_idade <- function(controles) {
  if (!length(controles)) return("")
  paste0(" + ", paste(sprintf("%1$s:post + i(idade_f, %1$s_post, ref = '20') + i(idade_f, %1$s, ref = '20')",
                              controles), collapse = " + "))
}


# Censo: células por microrregião e por UF ----

mulheres <- as.data.table(readRDS(ARQUIVO_PAINEL))[feminino == 1L & ano %in% c(2010L, 2022L),
                                                   .(cod_micro, idade, ano, em_uniao, peso)]
invisible(gc())

colapsar_por <- function(chaves) {
  as.data.frame(mulheres[, list(em_uniao = sum(em_uniao * peso) / sum(peso), peso = sum(peso)), by = chaves])
}
preparar <- function(celulas) {
  mutate(celulas,
         idade_f = relevel(factor(idade), ref = "20"),
         post    = as.integer(ano == 2022L),
         exposto = case_when(idade <= 18L ~ 1L, idade >= 20L ~ 0L, TRUE ~ NA_integer_))
}

por_micro <- colapsar_por(c("cod_micro", "idade", "ano")) |>
  inner_join(select(controles_micro, cod_micro, int = int_B_z, all_of(TODOS_CONTROLES)), by = "cod_micro") |>
  mutate(regiao = cod_micro) |>
  preparar()
mulheres[, uf := uf_to_sigla(substr(as.character(cod_micro), 1, 2))]
por_uf <- colapsar_por(c("uf", "idade", "ano")) |>
  inner_join(select(controles_uf, uf, int, all_of(TODOS_CONTROLES)), by = "uf") |>
  mutate(regiao = uf) |>
  preparar()
rm(mulheres)
invisible(gc())

# Regressores que dependem da intensidade (padrão: a da própria tabela).
com_intensidade <- function(dados, valor_int = dados$int) {
  dados$int <- valor_int
  dados$post_int <- dados$post * valor_int
  dados$exp_post_int <- dados$exposto * dados$post * valor_int
  dados
}
ajustar <- function(formula, dados, familia) {
  formula <- as.formula(formula)
  if (familia == "LPM") {
    feols(formula, data = dados, weights = ~peso, cluster = ~regiao, notes = FALSE)
  } else {
    fepois(formula, data = dados, weights = ~peso, cluster = ~regiao, notes = FALSE)
  }
}
PSI_PHI <- "i(idade_f, post, ref = '20') + i(idade_f, int, ref = '20') + post_int"


# Censo: estimação ----

resumo_censo <- list()
por_idade <- list()

for (familia in FAMILIAS) {
  for (especificacao in names(ESPECIFICACOES)) {
    controles <- ESPECIFICACOES[[especificacao]]
    formula <- sprintf("em_uniao ~ exp_post_int + %s%s | idade + regiao + ano", PSI_PHI, termos_resumo(controles))

    for (nivel in c("Microregion", "State")) {
      dados <- (if (nivel == "State") por_uf else por_micro) |>
        filter(idade != 19L) |>
        com_intensidade()
      modelo <- ajustar(formula, dados, familia)
      beta <- coef(modelo)[["exp_post_int"]]

      # Na UF, p-valor por permutação da intensidade entre os estados
      p_perm <- NA_real_
      if (nivel == "State") {
        simulados <- vapply(seq_len(PERMUTACOES), function(i) {
          sorteada <- setNames(sample(controles_uf$int), controles_uf$uf)
          modelo_sorteado <- tryCatch(ajustar(formula, com_intensidade(dados, unname(sorteada[dados$uf])), familia),
                                      error = function(e) NULL)
          if (is.null(modelo_sorteado) || !"exp_post_int" %in% names(coef(modelo_sorteado))) {
            NA_real_
          } else {
            coef(modelo_sorteado)[["exp_post_int"]]
          }
        }, numeric(1))
        simulados <- simulados[!is.na(simulados)]
        p_perm <- (1 + sum(abs(simulados) >= abs(beta))) / (1 + length(simulados))
      }

      resumo_censo[[length(resumo_censo) + 1]] <- tibble(
        nivel = nivel, familia = familia, especificacao = especificacao, estimativa = beta,
        erro_padrao = se(modelo)[["exp_post_int"]], valor_p = pvalue(modelo)[["exp_post_int"]],
        p_permutacao = p_perm)
    }

    # Estudo de evento por idade, microrregião
    dados <- com_intensidade(por_micro)
    for (controle in controles) dados[[paste0(controle, "_post")]] <- dados[[controle]] * dados$post
    modelo <- ajustar(sprintf("em_uniao ~ i(idade_f, post_int, ref = '20') + %s%s | idade + regiao + ano",
                              PSI_PHI, termos_por_idade(controles)), dados, familia)
    coefs <- as.data.frame(coeftable(modelo))
    coefs <- coefs[grepl("^idade_f::[0-9]+:post_int$", rownames(coefs)), ]
    por_idade[[length(por_idade) + 1]] <- tibble(
      familia = familia, especificacao = especificacao,
      idade = as.integer(sub("^idade_f::([0-9]+):.*$", "\\1", rownames(coefs))),
      estimativa = coefs[[1]], erro_padrao = coefs[[2]], valor_p = coefs[[4]])
  }
}

resumo_censo <- bind_rows(resumo_censo)
por_idade <- bind_rows(por_idade)
write_csv(resumo_censo, file.path(PASTA_SAIDA, "tab_ct30_censo.csv"))
write_csv(por_idade,    file.path(PASTA_SAIDA, "tab_ct30_idade.csv"))
rm(por_micro, por_uf, dados)
invisible(gc())


# PNADC por UF ----
# Lida sem cópia e reduzida às colunas usadas, para não estourar a memória.

COLUNAS_PNADC <- c("Ano", "UF", "UPA", "n_domic", "V1014", "pes_comcalib", "condno_domic", "sexo", "idade")
pnadc <- readRDS(ARQUIVO_PNADC)
setDT(pnadc)
pnadc[, setdiff(names(pnadc), COLUNAS_PNADC) := NULL]
invisible(gc())

pnadc[, `:=`(
  ano    = as.integer(as.character(Ano)),
  idade  = as.integer(as.character(idade)),
  cond   = as.character(condno_domic),
  mulher = as.character(sexo) == "Feminino",
  dom    = paste(Ano, UPA, n_domic, V1014)
)]
pnadc[, conj := grepl("^Cônjuge", cond)]
pnadc[, tem_conj := any(conj), by = dom]  # precisa de todas as pessoas do domicílio
pnadc <- pnadc[mulher == TRUE & idade >= 13L & idade <= 30L & !is.na(pes_comcalib) & ano != 2019L]
pnadc[, `:=`(
  ampla    = as.integer(conj | cond == "Genro ou nora"),
  completa = as.integer(conj | cond == "Genro ou nora" | (cond == "Pessoa responsável pelo domicílio" & tem_conj))
)]
celulas_pnadc <- as.data.frame(pnadc[, list(
  ampla    = sum(ampla * pes_comcalib) / sum(pes_comcalib),
  completa = sum(completa * pes_comcalib) / sum(pes_comcalib),
  peso     = sum(pes_comcalib)
), by = .(uf = uf_to_sigla(as.character(UF)), idade, ano)])
rm(pnadc)
invisible(gc())

celulas_pnadc <- celulas_pnadc |>
  inner_join(select(controles_uf, uf, int, all_of(TODOS_CONTROLES)), by = "uf") |>
  mutate(
    grupo = case_when(idade <= 15L ~ "13-15", idade <= 17L ~ "16-17", idade <= 19L ~ "18-19",
                      idade <= 23L ~ "20-23", TRUE ~ "24-30"),
    pos = as.integer(ano >= 2022L),
    int_pos = int * pos
  )
for (controle in TODOS_CONTROLES) {
  celulas_pnadc[[paste0(controle, "_pos")]] <- celulas_pnadc[[controle]] * celulas_pnadc$pos
}

coeficientes_por_grupo <- function(modelo) {
  coefs <- as.data.frame(coeftable(modelo))
  coefs <- coefs[grepl("^grupo::.*:int_pos$", rownames(coefs)), , drop = FALSE]
  tibble(grupo = sub("^grupo::(.*):int_pos$", "\\1", rownames(coefs)),
         estimativa = coefs[[1]], erro_padrao = coefs[[2]], valor_p = coefs[[4]])
}
ajustar_pnadc <- function(formula, dados) {
  fepois(as.formula(formula), data = dados, weights = ~peso, cluster = ~uf, notes = FALSE)
}

resultado_pnadc <- list()
for (medida in c("ampla", "completa")) {
  for (especificacao in names(ESPECIFICACOES)) {
    controles <- ESPECIFICACOES[[especificacao]]
    termos <- if (length(controles)) {
      paste0(" + ", paste(sprintf("i(grupo, %s_pos, ref = '24-30')", controles), collapse = " + "))
    } else {
      ""
    }
    formula <- sprintf("%s ~ i(grupo, int_pos, ref = '24-30')%s | uf^idade + uf^ano + idade^ano", medida, termos)
    observado <- coeficientes_por_grupo(ajustar_pnadc(formula, celulas_pnadc))

    simulados <- map(seq_len(PERMUTACOES), function(i) {
      sorteada <- setNames(sample(controles_uf$int), controles_uf$uf)
      dados <- celulas_pnadc
      dados$int_pos <- unname(sorteada[dados$uf]) * dados$pos
      modelo <- tryCatch(ajustar_pnadc(formula, dados), error = function(e) NULL)
      if (is.null(modelo)) NULL else coeficientes_por_grupo(modelo) |> select(grupo, sim = estimativa)
    }) |>
      list_rbind()

    observado$p_permutacao <- map_dbl(seq_len(nrow(observado)), function(k) {
      s <- simulados$sim[simulados$grupo == observado$grupo[k]]
      (1 + sum(abs(s) >= abs(observado$estimativa[k]))) / (1 + length(s))
    })
    resultado_pnadc[[length(resultado_pnadc) + 1]] <- mutate(observado, medida = medida, especificacao = especificacao)
  }
}
resultado_pnadc <- bind_rows(resultado_pnadc)
write_csv(resultado_pnadc, file.path(PASTA_SAIDA, "tab_ct30_pnadc.csv"))


# Figura ----

NA_FIGURA <- c("Baseline", "Controls 2000", "Controls 2010")
pontos <- por_idade |>
  filter(especificacao %in% NA_FIGURA) |>
  bind_rows(crossing(familia = FAMILIAS, especificacao = NA_FIGURA, idade = 20L, estimativa = 0)) |>
  mutate(especificacao = factor(especificacao, levels = NA_FIGURA),
         familia = if_else(familia == "LPM", "Linear", "Poisson"))

grafico <- ggplot(pontos, aes(idade, estimativa, colour = especificacao, shape = especificacao)) +
  annotate("rect", xmin = 12.5, xmax = 18.5, ymin = -Inf, ymax = Inf, fill = "grey93") +
  annotate("rect", xmin = 18.5, xmax = 19.5, ymin = -Inf, ymax = Inf, fill = "grey97") +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_errorbar(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                width = 0, linewidth = 0.4, position = position_dodge(0.6), na.rm = TRUE) +
  geom_point(size = 1.2, position = position_dodge(0.6)) +
  facet_wrap(~ familia, scales = "free_y") +
  scale_x_continuous(breaks = seq(13, 29, 2)) +
  scale_colour_manual(values = c("Baseline" = "#2a78d6", "Controls 2000" = "#f0622d", "Controls 2010" = "grey30")) +
  labs(x = "Age in 2022", y = "Age × post × intensity coefficient (per SD)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico, "fig_census_controls_2010", altura = 9, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\ncenso_30_controles_2010.R concluído.")
