# =============================================================================
# censo_21b_formal_informal_13a30.R
# Modelos por tipo de união (casamento formal e união consensual), idades 13-30
# =============================================================================
#
# Por quê
#   A lei proíbe o casamento, não a coabitação. Se ela teve efeito, ele deveria
#   aparecer no casamento formal.
#
# Natureza da união: V0437 (2000), V0639 (2010), P0290 (2022). Formal: 1-3
# (civil e/ou religioso). Informal: 4 (união consensual).
#
# Modelos (células microrregião x idade x ano, como no censo_25)
#   Sem intensidade (como o censo_26), intensidade B e intensidade C (como o
#   censo_25), com e sem controles regionais; mudança pré, pós e excesso.
#   O Censo mede estoque: descreve padrões, mas não prova substituição.
#   No Poisson do casamento formal, as idades jovens são imprecisas.
#
# Entradas  painel 13-30 (censo_07), intensidade (censo_23); cache de 2000 com a
#           natureza da união, gravado aqui a partir do parquet se não existir
# Saídas    outputs/tab_ft21_prevalencia.csv, _idade, _resumo, _aditividade;
#           fig_census_type_prevalence, fig_census_type_mean, fig_census_type_intensity
# Opções    CENSO21B_PAINEL, CENSO21B_2000, CENSO21B_INT, CENSO21B_OUT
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
DESFECHOS <- c(em_uniao = "Any union", em_uniao_formal = "Formal marriage",
               em_uniao_informal = "Consensual union")

ARQUIVO_PAINEL <- Sys.getenv("CENSO21B_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO21B_2000",   file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30_natureza.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO21B_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
PASTA_SAIDA    <- Sys.getenv("CENSO21B_OUT",    OUT_DIR)

for (arquivo in c(ARQUIVO_PAINEL, ARQUIVO_INT)) {
  if (!file.exists(arquivo)) stop("Arquivo não encontrado: ", arquivo, "\nRode censo_07 (13-30) e censo_23 antes.")
}


# Censo 2000 com a natureza da união ----

if (file.exists(ARQUIVO_2000)) {
  censo2000 <- readRDS(ARQUIVO_2000)
} else {
  censo2000 <- ler_parquet_2000(c("code_muni", "V0300", "P001", "V0401", "V4752", "V0436", "V0437")) |>
    transmute(
      cod_mun  = suppressWarnings(as.integer(code_muni)),
      dom      = suppressWarnings(as.numeric(V0300)),
      peso     = suppressWarnings(as.numeric(P001)),
      sexo     = suppressWarnings(as.integer(V0401)),
      idade    = suppressWarnings(as.integer(V4752)),
      conviv   = suppressWarnings(as.integer(V0436)),
      natureza = suppressWarnings(as.integer(V0437))
    ) |>
    filter(sexo == 2L, !is.na(peso), !is.na(idade), between(idade, 13L, 30L), !is.na(cod_mun), !is.na(dom)) |>
    mutate(
      em_uniao          = as.integer(conviv == 1L),
      em_uniao_formal   = as.integer(conviv == 1L & natureza %in% 1:3),
      em_uniao_informal = as.integer(conviv == 1L & natureza == 4L),
      half              = as.integer(dom %% 2),
      ano               = 2000L
    ) |>
    select(cod_mun, peso, idade, em_uniao, em_uniao_formal, em_uniao_informal, half, ano)
  invisible(gc())
  saveRDS(censo2000, ARQUIVO_2000, compress = "xz")
  message(sprintf("Cache de 2000 gravado: %d linhas.", nrow(censo2000)))
}
stopifnot(all(c("cod_mun", "peso", "idade", "half", "ano", names(DESFECHOS)) %in% names(censo2000)))


# Células microrregião x idade x ano ----

COLUNAS <- c("cod_micro", "idade", "ano", "peso", names(DESFECHOS))

painel <- as_tibble(readRDS(ARQUIVO_PAINEL))
stopifnot(min(painel$idade) == 13L, max(painel$idade) == 30L, all(names(DESFECHOS) %in% names(painel)))
uf_e_intensidade_rc <- distinct(painel, cod_micro, uf, intensidade_rc_z)
stopifnot(anyDuplicated(uf_e_intensidade_rc$cod_micro) == 0L)
celulas_2010_2022 <- painel |>
  filter(feminino == 1L, ano %in% c(2010L, 2022L)) |>
  select(all_of(COLUNAS)) |>
  colapsar_celulas(names(DESFECHOS))
rm(painel)
invisible(gc())

censo2000 <- censo2000 |>
  filter(!is.na(em_uniao)) |>
  left_join(select(carregar_mapa_microrregiao(), cod_mun, cod_micro), by = "cod_mun")
sem_micro <- sum(is.na(censo2000$cod_micro))
if (sem_micro > 0) warning(sem_micro, " pessoas de 2000 fora da tabela do IBGE (descartadas).")
censo2000 <- filter(censo2000, !is.na(cod_micro))

# Uniões de 2000 sem natureza classificável (nem formal nem informal)
sem_natureza <- with(censo2000, sum(peso[em_uniao == 1L & em_uniao_formal == 0L & em_uniao_informal == 0L]) /
                       sum(peso[em_uniao == 1L]))
message(sprintf("Censo 2000: uniões sem natureza classificável: %.3f%%", 100 * sem_natureza))

# 2000 completo (modelo sem intensidade) e só a metade 1 (modelos com intensidade B)
celulas_2000_todos   <- censo2000 |> select(all_of(COLUNAS)) |> colapsar_celulas(names(DESFECHOS))
celulas_2000_metade1 <- censo2000 |> filter(half == 1L) |> select(all_of(COLUNAS)) |> colapsar_celulas(names(DESFECHOS))
rm(censo2000)
invisible(gc())

intensidade <- readRDS(ARQUIVO_INT)
stopifnot(all(c("int_B_z_half0", CONTROLES) %in% names(intensidade)))

# Junta 2000 com 2010-2022 e cria os indicadores de ano, exposição e controles.
preparar_celulas <- function(celulas_2000) {
  dados <- bind_rows(celulas_2000, celulas_2010_2022) |>
    inner_join(uf_e_intensidade_rc, by = "cod_micro") |>
    left_join(select(intensidade, cod_micro, int_B_z_half0, all_of(CONTROLES)), by = "cod_micro") |>
    filter(if_all(all_of(CONTROLES), ~ !is.na(.x))) |>
    mutate(
      idade_f = relevel(factor(idade), ref = ref),
      exposto = case_when(idade <= 18L ~ 1L, idade >= 20L ~ 0L, TRUE ~ NA_integer_),
      d00     = as.integer(ano == 2000L),
      d22     = as.integer(ano == 2022L),
      exp_00  = exposto * d00,
      exp_22  = exposto * d22
    )
  for (controle in CONTROLES) {
    dados[[paste0(controle, "_00")]] <- dados[[controle]] * dados$d00
    dados[[paste0(controle, "_22")]] <- dados[[controle]] * dados$d22
    dados[[paste0("exp_", controle, "_00")]] <- dados[[controle]] * dados$exp_00
    dados[[paste0("exp_", controle, "_22")]] <- dados[[controle]] * dados$exp_22
  }
  dados
}
celulas_todos   <- preparar_celulas(celulas_2000_todos)
celulas_metade1 <- preparar_celulas(celulas_2000_metade1)


# Prevalência por idade, ano e tipo ----
# E a parcela da variação 2010-2022 que vem do casamento formal.

prevalencia <- celulas_todos |>
  group_by(idade, ano) |>
  summarise(total    = 100 * weighted.mean(em_uniao, peso),
            formal   = 100 * weighted.mean(em_uniao_formal, peso),
            informal = 100 * weighted.mean(em_uniao_informal, peso),
            .groups = "drop") |>
  mutate(pct_formal = 100 * formal / total)

parcela_formal <- prevalencia |>
  filter(ano %in% c(2010L, 2022L)) |>
  select(idade, ano, total, formal) |>
  pivot_wider(names_from = ano, values_from = c(total, formal)) |>
  mutate(var_total_10_22    = total_2022 - total_2010,
         var_formal_10_22   = formal_2022 - formal_2010,
         parcela_formal_var = 100 * var_formal_10_22 / var_total_10_22) |>
  select(idade, var_total_10_22, var_formal_10_22, parcela_formal_var)

prevalencia <- left_join(prevalencia, parcela_formal, by = "idade")
write_csv(prevalencia, file.path(PASTA_SAIDA, "tab_ft21_prevalencia.csv"))


# Fórmulas e modelos ----

EFEITOS_FIXOS <- "idade + regiao + ano"
PSI    <- sprintf("i(idade_f, d00, ref = '%1$s') + i(idade_f, d22, ref = '%1$s')", ref)
THETA  <- sprintf("i(idade_f, int00, ref = '%1$s') + i(idade_f, int22, ref = '%1$s')", ref)
TERMOS_COMUNS <- sprintf("%s + i(idade_f, int, ref = '%s') + int00 + int22", PSI, ref)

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

# Cada modelo: dados, intensidade (NULL = sem intensidade), nível de cluster,
# nomes dos coeficientes de 2000 e 2022 por idade, e as fórmulas.
MODELOS <- list(
  "No intensity" = list(
    dados = celulas_todos, int = NULL, regiao = "cod_micro", v00 = "d00", v22 = "d22",
    por_idade = PSI, resumo = "exp_00 + exp_22", res00 = "exp_00", res22 = "exp_22"),
  "Intensity B" = list(
    dados = celulas_metade1, int = "int_B_z_half0", regiao = "cod_micro", v00 = "int00", v22 = "int22",
    por_idade = paste(THETA, "+", TERMOS_COMUNS), resumo = paste("exp_int00 + exp_int22 +", TERMOS_COMUNS),
    res00 = "exp_int00", res22 = "exp_int22"),
  "Intensity C" = list(
    dados = celulas_metade1, int = "intensidade_rc_z", regiao = "uf", v00 = "int00", v22 = "int22",
    por_idade = paste(THETA, "+", TERMOS_COMUNS), resumo = paste("exp_int00 + exp_int22 +", TERMOS_COMUNS),
    res00 = "exp_int00", res22 = "exp_int22")
)


# Estimação ----

por_idade <- list()
resumo <- list()

for (nome_modelo in names(MODELOS)) {
  modelo_def <- MODELOS[[nome_modelo]]
  dados <- mutate(modelo_def$dados, regiao = .data[[modelo_def$regiao]])
  if (!is.null(modelo_def$int)) {
    dados <- dados |>
      mutate(int = .data[[modelo_def$int]]) |>
      filter(!is.na(int)) |>
      mutate(int00 = d00 * int, int22 = d22 * int, exp_int00 = exposto * int00, exp_int22 = exposto * int22)
  }
  sem_19 <- filter(dados, idade != 19L)
  message(sprintf("[%s] %d células | %d regiões", nome_modelo, nrow(dados), n_distinct(dados$regiao)))

  for (y in names(DESFECHOS)) {
    for (familia in FAMILIAS) {
      for (especificacao in names(ESPECIFICACOES)) {
        termos <- ESPECIFICACOES[[especificacao]]
        # Rótulos de cada linha. Cuidado: dentro do mutate, "modelo" já é a
        # coluna criada, por isso o ajuste se chama "ajuste".
        rotular <- function(tabela, ajuste) {
          n <- ajuste$n_individuos
          mutate(tabela, modelo = nome_modelo, desfecho = y, familia = familia,
                 especificacao = especificacao, n_obs = n)
        }

        ajuste <- ajustar_modelo(sprintf("%s ~ %s %s | %s", y, modelo_def$por_idade, termos$por_idade, EFEITOS_FIXOS),
                                 dados, familia)
        if (!is.null(ajuste)) {
          for (a in setdiff(13:30, as.integer(ref))) {
            resultado <- contrastes_periodos(ajuste, sprintf("idade_f::%d:%s", a, modelo_def$v00),
                                             sprintf("idade_f::%d:%s", a, modelo_def$v22))
            if (!is.null(resultado)) por_idade[[length(por_idade) + 1]] <- rotular(resultado, ajuste) |> mutate(idade = a)
          }
        }

        ajuste <- ajustar_modelo(sprintf("%s ~ %s %s | %s", y, modelo_def$resumo, termos$resumo, EFEITOS_FIXOS),
                                 sem_19, familia)
        if (!is.null(ajuste)) {
          resultado <- contrastes_periodos(ajuste, modelo_def$res00, modelo_def$res22)
          if (!is.null(resultado)) resumo[[length(resumo) + 1]] <- rotular(resultado, ajuste)
        }
      }
    }
  }
}

por_idade <- bind_rows(por_idade) |> relocate(modelo, desfecho, familia, especificacao, idade, quantidade)
resumo    <- bind_rows(resumo) |> relocate(modelo, desfecho, familia, especificacao, quantidade)
write_csv(por_idade, file.path(PASTA_SAIDA, "tab_ft21_idade.csv"))
write_csv(resumo,    file.path(PASTA_SAIDA, "tab_ft21_resumo.csv"))

# No linear, formal + informal deveria somar o total; a diferença vem das
# uniões sem natureza classificável.
aditividade <- por_idade |>
  filter(familia == "LPM") |>
  select(modelo, desfecho, especificacao, idade, quantidade, estimativa) |>
  pivot_wider(names_from = desfecho, values_from = estimativa) |>
  mutate(diferenca = em_uniao_formal + em_uniao_informal - em_uniao)
write_csv(aditividade, file.path(PASTA_SAIDA, "tab_ft21_aditividade.csv"))
message(sprintf("Aditividade LPM: maior |formal + informal - total| = %.2e",
                max(abs(aditividade$diferenca), na.rm = TRUE)))


# Figuras ----

tema <- tema_censo()

prevalencia_figura <- prevalencia |>
  select(idade, ano, formal, informal) |>
  pivot_longer(c(formal, informal), names_to = "tipo", values_to = "p") |>
  mutate(ano = factor(ano), tipo = if_else(tipo == "formal", "Formal marriage", "Consensual union"))

grafico_prevalencia <- ggplot(prevalencia_figura, aes(idade, p, colour = ano, shape = ano)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1.2) +
  facet_wrap(~ tipo) +
  EIXO_IDADE +
  scale_colour_manual(values = c("2000" = "#7a7a7a", "2010" = "#eb6834", "2022" = "#2a78d6")) +
  labs(x = "Age in census year", y = "Prevalence (%)") +
  tema
salvar_figura(grafico_prevalencia, "fig_census_type_prevalence", altura = 8, pasta = PASTA_SAIDA,
              copiar_overleaf = PASTA_SAIDA == OUT_DIR)

# Mudança pré e pós por idade, casamento formal e união consensual.
figura_por_tipo <- function(nome_modelo, rotulo_y, arquivo) {
  estimados <- filter(por_idade, modelo == nome_modelo, especificacao == "Baseline", desfecho != "em_uniao",
                      quantidade %in% c("mudanca_pre", "mudanca_pos"))
  referencia <- estimados |>
    distinct(desfecho, familia, quantidade) |>
    mutate(idade = as.integer(ref), estimativa = 0, erro_padrao = NA_real_)
  pontos <- bind_rows(estimados, referencia) |>
    mutate(
      escala = if_else(familia == "LPM", 100, 1),
      est = estimativa * escala,
      lo  = (estimativa - 1.96 * erro_padrao) * escala,
      hi  = (estimativa + 1.96 * erro_padrao) * escala,
      periodo  = factor(if_else(quantidade == "mudanca_pre", "2000–2010 (no law)", "2010–2022"),
                        levels = c("2000–2010 (no law)", "2010–2022")),
      desfecho = factor(unname(DESFECHOS[desfecho]), levels = unname(DESFECHOS[-1])),
      familia  = factor(if_else(familia == "LPM", "Linear (p.p.)", "Poisson (log points)"),
                        levels = c("Linear (p.p.)", "Poisson (log points)"))
    )
  afastar <- position_dodge(width = 0.55)
  grafico <- ggplot(pontos, aes(idade, est, colour = periodo, shape = periodo)) +
    marcas_idade(as.integer(ref)) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.45, position = afastar, na.rm = TRUE) +
    geom_point(size = 1.4, position = afastar) +
    facet_wrap(desfecho ~ familia, scales = "free_y") +
    EIXO_IDADE +
    scale_colour_manual(values = c("#7a7a7a", "#2a78d6")) +
    scale_shape_manual(values = c(1, 16)) +
    labs(x = "Age in census year", y = rotulo_y) +
    tema
  salvar_figura(grafico, arquivo, altura = 12, pasta = PASTA_SAIDA, copiar_overleaf = PASTA_SAIDA == OUT_DIR)
}
figura_por_tipo("No intensity", "Change relative to age 20", "fig_census_type_mean")
figura_por_tipo("Intensity B", "Age × period × intensity coefficient (per SD)", "fig_census_type_intensity")

message("\ncenso_21b_formal_informal_13a30.R concluído.")
