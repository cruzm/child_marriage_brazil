# =============================================================================
# censo_29_mudanca_nacional_uf.R
# Mudança da união das jovens contra as mulheres de 20-30, no Brasil e por UF
# =============================================================================
#
# Modelo (células microrregião x idade x ano, sem intensidade)
#   y ~ exp_00 + exp_22 | idade + regiao + ano
#   exp_00 e exp_22: grupo jovem x 2000 e x 2022 (referência 2010). Grupos
#   jovens: 13-18 e 13-15, cada um contra 20-30. Descreve a mudança; não separa
#   a lei de outras mudanças do período.
#
# Erro agrupado por microrregião no Brasil e por idade nas UFs (há UFs com
# poucas microrregiões). Com tão poucos clusters, compare o padrão, não um
# p-valor isolado.
#
# Entradas  painel 13-30 (censo_07), cache de 2000 (censo_25),
#           outputs/tab_cu28_intensidade.csv (censo_28)
# Saídas    outputs/tab_cu29_mudanca.csv; fig_census_uf_relative
# Opções    CENSO29_PAINEL, CENSO29_2000, CENSO29_MAPA, CENSO29_INT, CENSO29_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_microrregiao.R"))
source(here::here("scripts", "util_censo.R"))
library(fixest)


# Parâmetros ----

ARQUIVO_PAINEL <- Sys.getenv("CENSO29_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO29_2000",   file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30.rds"))
ARQUIVO_MAPA   <- Sys.getenv("CENSO29_MAPA",   file.path(CACHE_DIR, "mapa_municipio_microrregiao_ibge.csv"))
PASTA_SAIDA    <- Sys.getenv("CENSO29_OUT",    OUT_DIR)
ARQUIVO_INT_UF <- Sys.getenv("CENSO29_INT",    file.path(PASTA_SAIDA, "tab_cu28_intensidade.csv"))
GRUPOS_JOVENS  <- list(`13-18` = 13:18, `13-15` = 13:15)
FAMILIAS       <- c("LPM", "Poisson")


# Células microrregião x idade x ano ----

celulas_2010_2022 <- as_tibble(readRDS(ARQUIVO_PAINEL)) |>
  filter(feminino == 1L, ano %in% c(2010L, 2022L)) |>
  select(cod_micro, idade, ano, em_uniao, peso) |>
  colapsar_celulas()
invisible(gc())

celulas_2000 <- readRDS(ARQUIVO_2000) |>
  filter(!is.na(em_uniao)) |>
  left_join(select(carregar_mapa_microrregiao(ARQUIVO_MAPA), cod_mun, cod_micro), by = "cod_mun") |>
  filter(!is.na(cod_micro)) |>
  select(cod_micro, idade, ano, em_uniao, peso) |>
  colapsar_celulas()
invisible(gc())

celulas <- bind_rows(celulas_2000, celulas_2010_2022) |>
  mutate(
    regiao = cod_micro,
    uf     = uf_to_sigla(substr(as.character(cod_micro), 1, 2)),
    d00    = as.integer(ano == 2000L),
    d22    = as.integer(ano == 2022L)
  )
stopifnot(!anyNA(celulas$uf))


# Estimação ----

# Mudança pré, pós e excesso de um grupo jovem contra 20-30, numa base
# (Brasil ou uma UF), com o agrupamento `cluster`.
estimar_mudanca <- function(dados, grupo, familia, cluster, nivel) {
  dados <- dados |>
    filter(idade %in% c(GRUPOS_JOVENS[[grupo]], 20:30)) |>
    mutate(jovem = as.integer(idade %in% GRUPOS_JOVENS[[grupo]]), exp_00 = jovem * d00, exp_22 = jovem * d22)
  formula <- em_uniao ~ exp_00 + exp_22 | idade + regiao + ano
  modelo <- tryCatch(
    if (familia == "LPM") {
      feols(formula, data = dados, weights = ~peso, cluster = cluster, notes = FALSE)
    } else {
      fepois(formula, data = dados, weights = ~peso, cluster = cluster, notes = FALSE)
    },
    error = function(e) {
      warning(nivel, " ", grupo, " ", familia, ": ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(modelo)) return(NULL)

  contrastes_periodos(modelo, "exp_00", "exp_22") |>
    filter(quantidade %in% c("mudanca_pre", "mudanca_pos", "excesso")) |>
    transmute(nivel = nivel, grupo = grupo, familia = familia, quantidade, estimativa, erro_padrao)
}

mudancas <- list()
for (grupo in names(GRUPOS_JOVENS)) {
  for (familia in FAMILIAS) {
    mudancas[[length(mudancas) + 1]] <- estimar_mudanca(celulas, grupo, familia, ~regiao, "Brasil")
    for (uf_escolhida in sort(unique(celulas$uf))) {
      mudancas[[length(mudancas) + 1]] <- estimar_mudanca(filter(celulas, uf == uf_escolhida),
                                                          grupo, familia, ~idade, uf_escolhida)
    }
  }
}
mudancas <- bind_rows(mudancas) |>
  mutate(pct = if_else(familia == "Poisson", 100 * (exp(estimativa) - 1), NA_real_))
write_csv(mudancas, file.path(PASTA_SAIDA, "tab_cu29_mudanca.csv"))

pos_lei_por_uf <- filter(mudancas, nivel != "Brasil", familia == "Poisson", quantidade == "mudanca_pos")
message("UFs com queda relativa em 2010-2022 (Poisson):")
pos_lei_por_uf |>
  group_by(grupo) |>
  summarise(ufs = n(), com_queda = sum(estimativa < 0), mediana = median(estimativa), .groups = "drop") |>
  print()


# Figura ----

intensidade_uf <- read_csv(ARQUIVO_INT_UF, show_col_types = FALSE) |> select(uf, int = int_B_z)
pontos <- pos_lei_por_uf |>
  left_join(intensidade_uf, by = c("nivel" = "uf")) |>
  mutate(grupo = paste("Ages", grupo, "vs 20–30"))

grafico <- ggplot(pontos, aes(int, estimativa)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_text(aes(label = nivel), size = 2.1, family = "serif", colour = "#2a78d6") +
  facet_wrap(~ grupo, scales = "free_y") +
  labs(x = "Intensity, 2000 Census (SD across states)", y = "Relative change, 2010–2022 (log points)") +
  tema_artigo() +
  theme(panel.grid.major = element_line(linewidth = 0.25, colour = "grey90"))
salvar_figura(grafico, "fig_census_uf_relative", altura = 8, pasta = PASTA_SAIDA,
              copiar_overleaf = PASTA_SAIDA == OUT_DIR)

message("\ncenso_29_mudanca_nacional_uf.R concluído.")
