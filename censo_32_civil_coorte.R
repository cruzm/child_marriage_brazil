# =============================================================================
# censo_32_civil_coorte.R
# Casamento civil pela exposição da coorte à lei
# =============================================================================
#
# Por quê
#   O contraste 13-15 vs 16-17 do censo_31 compara duas coortes expostas à lei
#   em 2022. Aqui a exposição varia por idade: a fração dos 13 aos 16 anos
#   vivida depois da lei. Em 2022: 13-15 = 1,00; 16 = 0,94; 17 = 0,63;
#   18 = 0,30; 19 = 0,02; 20 ou mais = 0.
#
# Modelos (células UF x idade x ano; erro agrupado por UF)
#   Por idade   y ~ idade x d00 + idade x d22 | uf^idade + uf^ano   (ref. 20-23)
#   Grupos      13-15 e 16-19 contra 20-23
#   Dose        y ~ E x d00 + E x d22 | uf^idade + uf^ano
#   Tendência   a dose com idade x d00 e idade x d22
#   Idade, ano e coorte são colineares: a lei não se separa de um choque
#   próprio dessas coortes. Com tendência, a dose usa só o desvio da exposição
#   em relação a uma reta na idade.
#
# Entradas  data/cache/censo_cu31_celulas.rds (censo_31)
# Saídas    outputs/tab_cu32_idade.csv, tab_cu32_modelo.csv; fig_census_civil_cohort
# Opções    CENSO32_CELULAS, CENSO32_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
library(fixest)


# Parâmetros ----

ARQUIVO_CELULAS <- Sys.getenv("CENSO32_CELULAS", file.path(CACHE_DIR, "censo_cu31_celulas.rds"))
PASTA_SAIDA     <- Sys.getenv("CENSO32_OUT", OUT_DIR)
TIPOS    <- c("civil", "religioso", "consensual", "qualquer")
ROTULOS  <- c(civil = "Civil marriage", religioso = "Religious only", consensual = "Consensual union")
FAMILIAS <- c("LPM", "Poisson")
DATA_DA_LEI   <- as.Date("2019-03-12")
DATA_CENSO_2022 <- as.Date("2022-07-31")

if (!file.exists(ARQUIVO_CELULAS)) stop("Arquivo não encontrado: ", ARQUIVO_CELULAS, "\nRode censo_31 antes.")


# Exposição à lei por idade (mesma definição do censo_07) ----
# Fração da janela dos 13 aos 16 anos vivida depois da lei, média sobre as
# datas de nascimento possíveis dentro de cada idade em 2022.

exposicao <- function(idade, janela = c(13, 16)) {
  anos_desde_a_lei <- as.numeric(DATA_CENSO_2022 - DATA_DA_LEI) / 365.25
  posicoes_no_ano <- (seq_len(1000) - 0.5) / 1000
  vapply(idade, function(a) {
    fracao <- (janela[2] - pmax(a + posicoes_no_ano - anos_desde_a_lei, janela[1])) / diff(janela)
    mean(pmin(pmax(fracao, 0), 1))
  }, numeric(1))
}
exposicao_por_idade <- tibble(idade = 13:23, E = exposicao(13:23))
print(mutate(exposicao_por_idade, coorte_2022 = 2022L - idade))
stopifnot(abs(exposicao_por_idade$E[1:3] - 1) < 1e-9,
          abs(exposicao_por_idade$E[exposicao_por_idade$idade == 17] - 0.629) < 0.005,
          all(exposicao_por_idade$E[exposicao_por_idade$idade >= 20] == 0))


# Dados ----

celulas <- as.data.frame(readRDS(ARQUIVO_CELULAS)) |>
  filter(idade %in% 13:23) |>
  left_join(exposicao_por_idade, by = "idade") |>
  mutate(
    taxa    = w / pop,
    d00     = as.integer(ano == 2000L),
    d22     = as.integer(ano == 2022L),
    idade_f = factor(if_else(idade >= 20L, "20+", as.character(idade)), levels = c("20+", 13:19))
  )


# Funções ----

ajustar <- function(formula, dados, familia) {
  dados$y <- if (familia == "LPM") 100 * dados$taxa else dados$taxa
  tryCatch(
    if (familia == "LPM") {
      feols(formula, data = dados, weights = ~pop, cluster = ~uf, notes = FALSE)
    } else {
      fepois(formula, data = dados, weights = ~pop, cluster = ~uf, notes = FALSE)
    },
    error = function(e) {
      warning(familia, ": ", conditionMessage(e))
      NULL
    }
  )
}

# Mudança em 2000-2010 (sinal trocado do coeficiente de 2000) e em 2010-2022.
duas_mudancas <- function(modelo, nome_00, nome_22, rotulos) {
  coefs <- summary(modelo)$coeftable
  bind_rows(
    c(rotulos, list(periodo = "2000-2010", estimativa = -coefs[nome_00, 1], erro_padrao = coefs[nome_00, 2])),
    c(rotulos, list(periodo = "2010-2022", estimativa = coefs[nome_22, 1], erro_padrao = coefs[nome_22, 2]))
  )
}


# Estimação ----

por_idade <- list()
modelos <- list()
GRUPOS_JOVENS <- list("13-15 vs 20-23" = 13:15, "16-19 vs 20-23" = 16:19)

for (familia in FAMILIAS) {
  for (tipo_escolhido in TIPOS) {
    dados <- filter(celulas, tipo == tipo_escolhido)

    # Por idade, contra 20-23
    modelo <- ajustar(y ~ i(idade_f, d00, ref = "20+") + i(idade_f, d22, ref = "20+") | uf^idade + uf^ano,
                      dados, familia)
    if (!is.null(modelo)) {
      for (a in 13:19) {
        rotulos <- list(familia = familia, tipo = tipo_escolhido, idade = a,
                        E = exposicao_por_idade$E[exposicao_por_idade$idade == a])
        por_idade[[length(por_idade) + 1]] <- duas_mudancas(modelo, sprintf("idade_f::%d:d00", a),
                                                            sprintf("idade_f::%d:d22", a), rotulos)
      }
    }

    # Grupos contra 20-23
    for (grupo in names(GRUPOS_JOVENS)) {
      dados_grupo <- dados |>
        filter(idade %in% c(GRUPOS_JOVENS[[grupo]], 20:23)) |>
        mutate(t_00 = as.integer(idade <= 19L) * d00, t_22 = as.integer(idade <= 19L) * d22)
      modelo <- ajustar(y ~ t_00 + t_22 | uf^idade + uf^ano, dados_grupo, familia)
      if (!is.null(modelo)) {
        modelos[[length(modelos) + 1]] <- duas_mudancas(modelo, "t_00", "t_22",
                                                        list(familia = familia, tipo = tipo_escolhido, especificacao = grupo))
      }
    }

    # Dose, sem e com tendência linear na idade
    dados <- mutate(dados, e_00 = E * d00, e_22 = E * d22, a_00 = idade * d00, a_22 = idade * d22)
    modelo <- ajustar(y ~ e_00 + e_22 | uf^idade + uf^ano, dados, familia)
    if (!is.null(modelo)) {
      modelos[[length(modelos) + 1]] <- duas_mudancas(modelo, "e_00", "e_22",
                                                      list(familia = familia, tipo = tipo_escolhido, especificacao = "Dose"))
    }
    modelo <- ajustar(y ~ e_00 + e_22 + a_00 + a_22 | uf^idade + uf^ano, dados, familia)
    if (!is.null(modelo)) {
      modelos[[length(modelos) + 1]] <- duas_mudancas(
        modelo, "e_00", "e_22", list(familia = familia, tipo = tipo_escolhido, especificacao = "Dose + tendência de idade"))
    }
  }
}

por_idade <- bind_rows(por_idade)
modelos   <- bind_rows(modelos)
write_csv(por_idade, file.path(PASTA_SAIDA, "tab_cu32_idade.csv"))
write_csv(modelos,   file.path(PASTA_SAIDA, "tab_cu32_modelo.csv"))


# Figura ----

pontos <- por_idade |>
  filter(familia == "Poisson", tipo %in% names(ROTULOS)) |>
  mutate(tipo = factor(ROTULOS[tipo], levels = ROTULOS))

grafico <- ggplot(pontos, aes(idade, estimativa, colour = periodo)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_pointrange(aes(ymin = estimativa - 1.96 * erro_padrao, ymax = estimativa + 1.96 * erro_padrao),
                  position = position_dodge(width = 0.45), size = 0.2, linewidth = 0.4) +
  facet_wrap(~ tipo, scales = "free_y") +
  scale_x_continuous(breaks = 13:19) +
  scale_colour_manual(values = c(`2000-2010` = "grey55", `2010-2022` = "#2a78d6"),
                      labels = c("2000–2010", "2010–2022")) +
  labs(x = "Age at the census", y = "Change relative to ages 20–23 (log points)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico, "fig_census_civil_cohort", altura = 8, pasta = PASTA_SAIDA,
              copiar_overleaf = PASTA_SAIDA == OUT_DIR)

message("\ncenso_32_civil_coorte.R concluído.")
