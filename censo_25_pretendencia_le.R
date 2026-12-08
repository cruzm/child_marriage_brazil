# =============================================================================
# censo_25_pretendencia_le.R
# Pré-tendência do modelo regional: Censos 2000, 2010 e 2022, idades 13-30
# =============================================================================
#
# Pergunta
#   A relação entre intensidade pré-lei e queda da união já existia entre 2000
#   e 2010, antes da lei?
#
# Modelo (células microrregião x idade x ano; referência: 2010 e 20 anos)
#   em_uniao ~ i(idade, int00) + i(idade, int22) + i(idade, d00) + i(idade, d22)
#              + i(idade, int) + int00 + int22 | idade + regiao + ano
#   int00 = intensidade x 2000; int22 = intensidade x 2022.
#   Mudança pré (2000-2010) = -theta_2000; mudança pós (2010-2022) = theta_2022.
#   Excesso = theta_2022 + 1,2 x theta_2000: a mudança pós além da tendência
#   anterior projetada por 12 anos (supõe tendência linear).
#
# Intensidade
#   B (principal): metade 0 dos domicílios de 2000, com o desfecho de 2000
#   medido na metade 1 (evita viés mecânico). C: Registro Civil, sem divisão.
#   Os controles regionais vêm da amostra completa de 2000.
#
# Entradas  painel 13-30 (censo_07), intensidade (censo_23); cache individual
#           de 2000, gravado aqui a partir do parquet do censobr se não existir
# Saídas    outputs/tab_pt25_int_2000_2010.csv, tab_pt25_idade.csv,
#           tab_pt25_resumo.csv; fig_le_pretrend, fig_le_pretrend_excess
# Opções    CENSO25_PAINEL, CENSO25_2000, CENSO25_INT, CENSO25_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_microrregiao.R"))
source(here::here("scripts", "util_censo.R"))
library(fixest)


# Parâmetros ----

IDADE_REFERENCIA <- "20"
FAMILIAS  <- c("LPM", "Poisson")
CONTROLES <- c("urbanizacao_z", "log_renda_pc_z", "escol_mulheres_z")

ARQUIVO_PAINEL <- Sys.getenv("CENSO25_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO25_2000",   file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO25_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
PASTA_SAIDA    <- Sys.getenv("CENSO25_OUT",    OUT_DIR)

for (arquivo in c(ARQUIVO_PAINEL, ARQUIVO_INT)) {
  if (!file.exists(arquivo)) stop("Arquivo não encontrado: ", arquivo, "\nRode censo_07 (13-30) e censo_23 antes.")
}


# Censo 2000: mulheres de 13-30, com a metade do domicílio ----

if (file.exists(ARQUIVO_2000)) {
  censo2000 <- readRDS(ARQUIVO_2000)
} else {
  censo2000 <- ler_parquet_2000(c("code_muni", "V0300", "P001", "V0401", "V4752", "V0436")) |>
    transmute(
      cod_mun = suppressWarnings(as.integer(code_muni)),
      dom     = suppressWarnings(as.numeric(V0300)),
      peso    = suppressWarnings(as.numeric(P001)),
      sexo    = suppressWarnings(as.integer(V0401)),
      idade   = suppressWarnings(as.integer(V4752)),
      conviv  = suppressWarnings(as.integer(V0436))
    ) |>
    filter(sexo == 2L, !is.na(peso), !is.na(idade), between(idade, 13L, 30L), !is.na(cod_mun), !is.na(dom)) |>
    mutate(em_uniao = as.integer(conviv == 1L), half = as.integer(dom %% 2), ano = 2000L) |>
    select(cod_mun, peso, idade, em_uniao, half, ano)
  invisible(gc())
  saveRDS(censo2000, ARQUIVO_2000, compress = "xz")
  message(sprintf("Cache de 2000 gravado: %d linhas.", nrow(censo2000)))
}
stopifnot(all(c("cod_mun", "peso", "idade", "em_uniao", "half", "ano") %in% names(censo2000)))


# Células microrregião x idade x ano ----
# Os regressores só variam nessas dimensões (colapsar_celulas, util_censo.R),
# e os três Censos cabem na memória.

painel <- as_tibble(readRDS(ARQUIVO_PAINEL))
stopifnot(min(painel$idade) == 13L, max(painel$idade) == 30L)

uf_e_intensidade_rc <- distinct(painel, cod_micro, uf, intensidade_rc_z)
stopifnot(anyDuplicated(uf_e_intensidade_rc$cod_micro) == 0L)

celulas_2010_2022 <- painel |>
  filter(feminino == 1L, ano %in% c(2010L, 2022L)) |>
  select(cod_micro, idade, ano, em_uniao, peso) |>
  colapsar_celulas()
rm(painel)
invisible(gc())

# 2000: só a metade 1 dos domicílios (a metade 0 dá a intensidade B).
metade_1_2000 <- censo2000 |>
  filter(half == 1L, !is.na(em_uniao)) |>
  left_join(select(carregar_mapa_microrregiao(), cod_mun, cod_micro), by = "cod_mun")
sem_micro <- sum(is.na(metade_1_2000$cod_micro))
if (sem_micro > 0) warning(sem_micro, " pessoas de 2000 fora da tabela do IBGE (descartadas).")
celulas_2000 <- metade_1_2000 |>
  filter(!is.na(cod_micro)) |>
  select(cod_micro, idade, ano, em_uniao, peso) |>
  colapsar_celulas()
rm(metade_1_2000, censo2000)
invisible(gc())

intensidade <- readRDS(ARQUIVO_INT)
stopifnot(all(c("int_B", "int_B_z_half0", CONTROLES) %in% names(intensidade)))

celulas <- bind_rows(celulas_2000, celulas_2010_2022) |>
  inner_join(uf_e_intensidade_rc, by = "cod_micro") |>
  left_join(select(intensidade, cod_micro, int_B_z_half0, all_of(CONTROLES)), by = "cod_micro") |>
  mutate(
    idade_f = relevel(factor(idade), ref = IDADE_REFERENCIA),
    exposto = case_when(idade <= 18L ~ 1L, idade >= 20L ~ 0L, TRUE ~ NA_integer_),
    d00     = as.integer(ano == 2000L),
    d22     = as.integer(ano == 2022L)
  )
for (controle in CONTROLES) {
  celulas[[paste0(controle, "_00")]] <- celulas[[controle]] * celulas$d00
  celulas[[paste0(controle, "_22")]] <- celulas[[controle]] * celulas$d22
}


# Intensidade B em 2000 e em 2010 ----
# A mesma fórmula do censo_23: soma de w U (16 - idade) / soma de w, meninas de 13-15.

intensidade_2010 <- celulas_2010_2022 |>
  filter(ano == 2010L, idade <= 15L) |>
  group_by(cod_micro) |>
  summarise(int_B_2010 = sum(peso * em_uniao * (16 - idade)) / sum(peso), .groups = "drop")
intensidades <- intensidade |>
  select(cod_micro, int_B_2000 = int_B) |>
  inner_join(intensidade_2010, by = "cod_micro")
write_csv(intensidades, file.path(PASTA_SAIDA, "tab_pt25_int_2000_2010.csv"))
message(sprintf("Intensidade B, 2000 vs 2010: Pearson %.3f | Spearman %.3f",
                cor(intensidades$int_B_2000, intensidades$int_B_2010),
                cor(intensidades$int_B_2000, intensidades$int_B_2010, method = "spearman")))


# Fórmulas ----

ref <- IDADE_REFERENCIA
TERMOS_COMUNS <- sprintf(paste(
  "i(idade_f, d00, ref = '%1$s') + i(idade_f, d22, ref = '%1$s')",
  "+ i(idade_f, int, ref = '%1$s') + int00 + int22"), ref)
EFEITOS_FIXOS <- "idade + regiao + ano"
FORMULA_POR_IDADE <- sprintf("em_uniao ~ i(idade_f, int00, ref = '%1$s') + i(idade_f, int22, ref = '%1$s') + %2$s",
                             ref, TERMOS_COMUNS)
FORMULA_RESUMO <- sprintf("em_uniao ~ exp_int00 + exp_int22 + %s", TERMOS_COMUNS)

# Controles regionais, nas duas versões do modelo.
controles_resumo <- paste(vapply(CONTROLES, function(x) sprintf(
  "%1$s_00:exposto + %1$s_22:exposto + %1$s_00 + %1$s_22 + i(idade_f, %1$s, ref = '%2$s')", x, ref), ""),
  collapse = " + ")
controles_por_idade <- paste(vapply(CONTROLES, function(x) sprintf(
  "%1$s_00 + %1$s_22 + i(idade_f, %1$s_00, ref = '%2$s') + i(idade_f, %1$s_22, ref = '%2$s') + i(idade_f, %1$s, ref = '%2$s')",
  x, ref), ""), collapse = " + ")

VERSOES <- list(
  B = list(int = "int_B_z_half0",    regiao = "cod_micro"),
  C = list(int = "intensidade_rc_z", regiao = "uf")
)
ESPECIFICACOES <- list(
  "Baseline"          = list(por_idade = "", resumo = ""),
  "Regional controls" = list(por_idade = paste("+", controles_por_idade), resumo = paste("+", controles_resumo))
)


# Estimação ----

por_idade <- list()
resumo <- list()

for (versao in names(VERSOES)) {
  dados <- celulas |>
    mutate(int = .data[[VERSOES[[versao]]$int]], regiao = .data[[VERSOES[[versao]]$regiao]]) |>
    filter(!is.na(int), !is.na(regiao), if_all(all_of(CONTROLES), ~ !is.na(.x))) |>
    mutate(int00 = d00 * int, int22 = d22 * int, exp_int00 = exposto * int00, exp_int22 = exposto * int22)
  sem_19 <- filter(dados, idade != 19L)  # 19 anos: exposição parcial à lei
  message(sprintf("[%s] %d células | %d regiões", versao, nrow(dados), n_distinct(dados$regiao)))

  for (familia in FAMILIAS) {
    for (especificacao in names(ESPECIFICACOES)) {
      termos <- ESPECIFICACOES[[especificacao]]

      # Por idade: theta (idade x período x intensidade) e psi (idade x período)
      modelo <- ajustar_modelo(paste(FORMULA_POR_IDADE, termos$por_idade, "|", EFEITOS_FIXOS), dados, familia)
      if (!is.null(modelo)) {
        for (a in setdiff(13:30, as.integer(ref))) {
          for (coeficiente in c("theta", "psi")) {
            sufixos <- if (coeficiente == "theta") c("int00", "int22") else c("d00", "d22")
            resultado <- contrastes_periodos(modelo, sprintf("idade_f::%d:%s", a, sufixos[1]),
                                    sprintf("idade_f::%d:%s", a, sufixos[2]))
            if (!is.null(resultado)) {
              por_idade[[length(por_idade) + 1]] <- mutate(
                resultado, versao = versao, familia = familia, especificacao = especificacao,
                coeficiente = coeficiente, idade = a, n_obs = modelo$n_individuos)
            }
          }
        }
      }

      # Resumo: 13-18 contra 20-30
      modelo <- ajustar_modelo(paste(FORMULA_RESUMO, termos$resumo, "|", EFEITOS_FIXOS), sem_19, familia)
      if (!is.null(modelo)) {
        resumo[[length(resumo) + 1]] <- contrastes_periodos(modelo, "exp_int00", "exp_int22") |>
          mutate(versao = versao, familia = familia, especificacao = especificacao, n_obs = modelo$n_individuos)
      }
    }
  }
}

por_idade <- bind_rows(por_idade) |> relocate(versao, familia, especificacao, coeficiente, idade, quantidade)
resumo    <- bind_rows(resumo) |> relocate(versao, familia, especificacao, quantidade)
write_csv(por_idade, file.path(PASTA_SAIDA, "tab_pt25_idade.csv"))
write_csv(resumo,    file.path(PASTA_SAIDA, "tab_pt25_resumo.csv"))

message("\nResumo (13-18 vs 20-30): mudança pré, pós e excesso")
resumo |>
  filter(quantidade %in% c("mudanca_pre", "mudanca_pos", "excesso")) |>
  select(versao, familia, especificacao, quantidade, estimativa, erro_padrao, valor_p) |>
  print(n = 50)


# Figuras ----

tema <- tema_censo()

# theta por idade (versão B), com o ponto de referência e o IC em escala de
# apresentação: p.p. no linear, log-pontos no Poisson.
pontos_figura <- function(quantidades) {
  estimados <- filter(por_idade, versao == "B", coeficiente == "theta", quantidade %in% quantidades)
  referencia <- estimados |>
    distinct(familia, especificacao, quantidade) |>
    mutate(idade = as.integer(ref), estimativa = 0, erro_padrao = NA_real_)
  bind_rows(estimados, referencia) |>
    mutate(
      escala = if_else(familia == "LPM", 100, 1),
      est = estimativa * escala,
      lo  = (estimativa - 1.96 * erro_padrao) * escala,
      hi  = (estimativa + 1.96 * erro_padrao) * escala,
      familia = factor(if_else(familia == "LPM", "Linear (p.p. per SD)", "Poisson (log points per SD)"),
                       levels = c("Linear (p.p. per SD)", "Poisson (log points per SD)"))
    )
}

marcas <- marcas_idade(as.integer(ref))
eixo_idade <- EIXO_IDADE

por_periodo <- pontos_figura(c("mudanca_pre", "mudanca_pos")) |>
  mutate(periodo = factor(if_else(quantidade == "mudanca_pre", "2000–2010 (no law)", "2010–2022"),
                          levels = c("2000–2010 (no law)", "2010–2022")))
afastar <- position_dodge(width = 0.55)
grafico_periodos <- ggplot(por_periodo, aes(idade, est, colour = periodo, shape = periodo)) +
  marcas +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.45, position = afastar, na.rm = TRUE) +
  geom_point(size = 1.4, position = afastar) +
  facet_wrap(especificacao ~ familia, scales = "free_y") +
  eixo_idade +
  scale_colour_manual(values = c("#7a7a7a", "#2a78d6")) +
  scale_shape_manual(values = c(1, 16)) +
  labs(x = "Age in census year", y = "Age × period × intensity coefficient") +
  tema
salvar_figura(grafico_periodos, "fig_le_pretrend", altura = 12, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

grafico_excesso <- ggplot(pontos_figura("excesso"), aes(idade, est)) +
  marcas +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5, colour = "#2a78d6", na.rm = TRUE) +
  geom_point(size = 1.6, colour = "#2a78d6") +
  facet_wrap(especificacao ~ familia, scales = "free_y") +
  eixo_idade +
  labs(x = "Age in census year", y = "Excess change, 2010–2022 (net of scaled prior trend)") +
  tema
salvar_figura(grafico_excesso, "fig_le_pretrend_excess", altura = 12, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\ncenso_25_pretendencia_le.R concluído.")
