# =============================================================================
# censo_26_did_idade_micro.R
# Mudança média da união por idade, sem intensidade, Censos 2000, 2010 e 2022
# =============================================================================
#
# Modelo (células microrregião x idade x ano; referência 20 anos e 2010)
#   em_uniao ~ i(idade, d00) + i(idade, d22) [+ controles] | idade + regiao + ano
#   d00 e d22: indicadores de 2000 e 2022. Mostra, em cada idade, quanto a
#   união mudou em relação aos 20 anos, antes (2000-2010) e depois (2010-2022).
#   Não separa a lei de outras mudanças que atinjam mais as idades jovens.
#
# Peso: por pessoas (média nacional) ou igual por microrregião.
# Sem intensidade não há relação mecânica com o desfecho de 2000, então usa a
# amostra de 2000 inteira.
#
# Entradas  painel 13-30 (censo_07), cache de 2000 (censo_25), controles (censo_23)
# Saídas    outputs/tab_did26_medias.csv, _idade, _resumo, _desenv;
#           fig_did_age_micro, fig_did_age_micro_equal
# Opções    CENSO26_PAINEL, CENSO26_2000, CENSO26_INT, CENSO26_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_microrregiao.R"))
source(here::here("scripts", "util_censo.R"))
library(fixest)


# Parâmetros ----

IDADE_REFERENCIA <- "20"
ref <- IDADE_REFERENCIA
FAMILIAS  <- c("LPM", "Poisson")
CONTROLES <- c("urbanizacao_z", "log_renda_pc_z", "escol_mulheres_z")
PONDERACOES <- c(Pessoas = "peso", Microrregiao = "peso_igual")

ARQUIVO_PAINEL <- Sys.getenv("CENSO26_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO26_2000",   file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO26_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
PASTA_SAIDA    <- Sys.getenv("CENSO26_OUT",    OUT_DIR)

for (arquivo in c(ARQUIVO_PAINEL, ARQUIVO_2000, ARQUIVO_INT)) {
  if (!file.exists(arquivo)) stop("Arquivo não encontrado: ", arquivo, "\nRode censo_07, censo_23 e censo_25 antes.")
}


# Células microrregião x idade x ano ----

painel <- as_tibble(readRDS(ARQUIVO_PAINEL))
stopifnot(min(painel$idade) == 13L, max(painel$idade) == 30L)
celulas_2010_2022 <- painel |>
  filter(feminino == 1L, ano %in% c(2010L, 2022L)) |>
  select(cod_micro, idade, ano, em_uniao, peso) |>
  colapsar_celulas()
rm(painel)
invisible(gc())

censo2000 <- readRDS(ARQUIVO_2000) |>
  filter(!is.na(em_uniao)) |>
  left_join(select(carregar_mapa_microrregiao(), cod_mun, cod_micro), by = "cod_mun")
sem_micro <- sum(is.na(censo2000$cod_micro))
if (sem_micro > 0) warning(sem_micro, " pessoas de 2000 fora da tabela do IBGE (descartadas).")
celulas_2000 <- censo2000 |>
  filter(!is.na(cod_micro)) |>
  select(cod_micro, idade, ano, em_uniao, peso) |>
  colapsar_celulas()
rm(censo2000)
invisible(gc())

controles <- readRDS(ARQUIVO_INT) |> select(cod_micro, all_of(CONTROLES))

celulas <- bind_rows(celulas_2000, celulas_2010_2022) |>
  rename(regiao = cod_micro) |>
  inner_join(controles, by = c("regiao" = "cod_micro")) |>
  filter(if_all(all_of(CONTROLES), ~ !is.na(.x))) |>
  mutate(
    idade_f    = relevel(factor(idade), ref = ref),
    exposto    = case_when(idade <= 18L ~ 1L, idade >= 20L ~ 0L, TRUE ~ NA_integer_),
    d00        = as.integer(ano == 2000L),
    d22        = as.integer(ano == 2022L),
    exp_00     = exposto * d00,
    exp_22     = exposto * d22,
    peso_igual = 1
  )
for (controle in CONTROLES) {
  celulas[[paste0(controle, "_00")]] <- celulas[[controle]] * celulas$d00
  celulas[[paste0(controle, "_22")]] <- celulas[[controle]] * celulas$d22
  celulas[[paste0("exp_", controle, "_00")]] <- celulas[[controle]] * celulas$exp_00
  celulas[[paste0("exp_", controle, "_22")]] <- celulas[[controle]] * celulas$exp_22
}

# Prevalência por idade e ano, com as duas ponderações
medias <- bind_rows(
  celulas |>
    group_by(idade, ano) |>
    summarise(prevalencia = weighted.mean(em_uniao, peso), .groups = "drop") |>
    mutate(ponderacao = "Pessoas"),
  celulas |>
    group_by(idade, ano) |>
    summarise(prevalencia = mean(em_uniao), .groups = "drop") |>
    mutate(ponderacao = "Microrregiao")
)
write_csv(medias, file.path(PASTA_SAIDA, "tab_did26_medias.csv"))


# Fórmulas ----

EFEITOS_FIXOS <- "idade + regiao + ano"
FORMULA_POR_IDADE <- sprintf("em_uniao ~ i(idade_f, d00, ref = '%1$s') + i(idade_f, d22, ref = '%1$s')", ref)
FORMULA_RESUMO <- "em_uniao ~ exp_00 + exp_22"

controles_por_idade <- paste(vapply(CONTROLES, function(x) sprintf(
  "%1$s_00 + %1$s_22 + i(idade_f, %1$s_00, ref = '%2$s') + i(idade_f, %1$s_22, ref = '%2$s') + i(idade_f, %1$s, ref = '%2$s')",
  x, ref), ""), collapse = " + ")
controles_resumo <- paste(vapply(CONTROLES, function(x) sprintf(
  "exp_%1$s_00 + exp_%1$s_22 + %1$s_00 + %1$s_22 + i(idade_f, %1$s, ref = '%2$s')", x, ref), ""),
  collapse = " + ")
ESPECIFICACOES <- list(
  "Baseline"          = list(por_idade = "", resumo = ""),
  "Regional controls" = list(por_idade = paste("+", controles_por_idade), resumo = paste("+", controles_resumo))
)


# Estimação ----

sem_19 <- filter(celulas, idade != 19L)
por_idade <- list()
resumo <- list()
desenvolvimento <- list()  # coeficientes dos controles x exposição

for (familia in FAMILIAS) {
  for (ponderacao in names(PONDERACOES)) {
    for (especificacao in names(ESPECIFICACOES)) {
      termos <- ESPECIFICACOES[[especificacao]]
      rotular <- function(tabela, ajuste) {
        n <- ajuste$n_individuos
        mutate(tabela, familia = familia, ponderacao = ponderacao, especificacao = especificacao, n_obs = n)
      }

      ajuste <- ajustar_modelo(paste(FORMULA_POR_IDADE, termos$por_idade, "|", EFEITOS_FIXOS),
                               celulas, familia, PONDERACOES[[ponderacao]])
      if (!is.null(ajuste)) {
        for (a in setdiff(13:30, as.integer(ref))) {
          resultado <- contrastes_periodos(ajuste, sprintf("idade_f::%d:d00", a), sprintf("idade_f::%d:d22", a))
          if (!is.null(resultado)) por_idade[[length(por_idade) + 1]] <- rotular(resultado, ajuste) |> mutate(idade = a)
        }
      }

      ajuste <- ajustar_modelo(paste(FORMULA_RESUMO, termos$resumo, "|", EFEITOS_FIXOS),
                               sem_19, familia, PONDERACOES[[ponderacao]])
      if (!is.null(ajuste)) {
        resumo[[length(resumo) + 1]] <- rotular(contrastes_periodos(ajuste, "exp_00", "exp_22"), ajuste)
        if (especificacao == "Regional controls") {
          for (controle in CONTROLES) {
            desenvolvimento[[length(desenvolvimento) + 1]] <- contrastes_periodos(
              ajuste, sprintf("exp_%s_00", controle), sprintf("exp_%s_22", controle)) |>
              rotular(ajuste) |>
              mutate(controle = controle)
          }
        }
      }
    }
  }
}

com_percentual <- function(tabela) {
  mutate(tabela, pct = if_else(familia == "Poisson", 100 * (exp(estimativa) - 1), NA_real_))
}
por_idade <- com_percentual(bind_rows(por_idade)) |> relocate(familia, ponderacao, especificacao, idade, quantidade)
resumo    <- com_percentual(bind_rows(resumo)) |> relocate(familia, ponderacao, especificacao, quantidade)
desenvolvimento <- bind_rows(desenvolvimento) |> relocate(familia, ponderacao, controle, quantidade)
write_csv(por_idade,       file.path(PASTA_SAIDA, "tab_did26_idade.csv"))
write_csv(resumo,          file.path(PASTA_SAIDA, "tab_did26_resumo.csv"))
write_csv(desenvolvimento, file.path(PASTA_SAIDA, "tab_did26_desenv.csv"))


# Figuras ----

tema <- tema_censo()

figura_por_idade <- function(ponderacao_escolhida, arquivo) {
  estimados <- filter(por_idade, ponderacao == ponderacao_escolhida, quantidade %in% c("mudanca_pre", "mudanca_pos"))
  referencia <- estimados |>
    distinct(familia, especificacao, quantidade) |>
    mutate(idade = as.integer(ref), estimativa = 0, erro_padrao = NA_real_)
  pontos <- bind_rows(estimados, referencia) |>
    mutate(
      escala  = if_else(familia == "LPM", 100, 1),
      est     = estimativa * escala,
      lo      = (estimativa - 1.96 * erro_padrao) * escala,
      hi      = (estimativa + 1.96 * erro_padrao) * escala,
      periodo = factor(if_else(quantidade == "mudanca_pre", "2000–2010 (no law)", "2010–2022"),
                       levels = c("2000–2010 (no law)", "2010–2022")),
      familia = factor(if_else(familia == "LPM", "Linear (p.p.)", "Poisson (log points)"),
                       levels = c("Linear (p.p.)", "Poisson (log points)"))
    )
  afastar <- position_dodge(width = 0.55)
  grafico <- ggplot(pontos, aes(idade, est, colour = periodo, shape = periodo)) +
    marcas_idade(as.integer(ref)) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.45, position = afastar, na.rm = TRUE) +
    geom_point(size = 1.4, position = afastar) +
    facet_wrap(especificacao ~ familia, scales = "free_y") +
    EIXO_IDADE +
    scale_colour_manual(values = c("#7a7a7a", "#2a78d6")) +
    scale_shape_manual(values = c(1, 16)) +
    labs(x = "Age in census year", y = "Change relative to age 20") +
    tema
  salvar_figura(grafico, arquivo, altura = 12, pasta = PASTA_SAIDA, copiar_overleaf = PASTA_SAIDA == OUT_DIR)
}
figura_por_idade("Pessoas", "fig_did_age_micro")
figura_por_idade("Microrregiao", "fig_did_age_micro_equal")

message("\ncenso_26_did_idade_micro.R concluído.")
