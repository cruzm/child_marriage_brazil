# =============================================================================
# censo_31_civil_religioso.R
# Casamento civil, só religioso e união consensual, por idade, ano e UF
# =============================================================================
#
# Por quê
#   O "formal" dos scripts anteriores (natureza 1-3) inclui o casamento só
#   religioso, que a lei não regula. Aqui o casamento civil fica separado.
#
# Natureza da união: V0437 (2000), V0639 (2010), P0290 (2022).
#   civil = 1-2; religioso = 3; consensual = 4. Denominador: todas as mulheres
#   da célula (com ou sem união).
#
# Modelo (células UF x idade x ano; referência 2010; erro agrupado por UF)
#   y ~ t_00 + t_22 | uf^idade + uf^ano
#   t_00 e t_22: grupo mais jovem do contraste x 2000 e x 2022. LPM em p.p. e
#   Poisson. Também a diferença civil menos consensual, empilhando os dois tipos.
#   É estoque, e o tipo de união é resposta ao questionário, não registro.
#
# Sigilo
#   Nas tabelas por UF, células com 1 a 9 casos na amostra saem vazias.
#   Confira as regras do acesso controlado do IBGE antes de levar tabelas para
#   fora da máquina.
#
# Usa data.table para agregar os microdados (exceção do guia de estilo).
#
# Entradas  painel 13-30 (censo_07); Censo 2000 (parquet do censobr)
# Saídas    data/cache/censo_cu31_celulas.rds; outputs/tab_cu31_idade.csv, _salto,
#           _uf_idade, _uf_grupo, _uf_did, _modelo; fig_census_civil_age,
#           fig_census_civil_contrast
# Opções    CENSO31_PAINEL, CENSO31_2000 (rds de teste), CENSO31_OUT, CENSO31_CACHE
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_censo.R"))
library(fixest)
library(data.table)


# Parâmetros ----

ARQUIVO_PAINEL <- Sys.getenv("CENSO31_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO31_2000", "")
PASTA_SAIDA    <- Sys.getenv("CENSO31_OUT", OUT_DIR)
PASTA_CACHE    <- Sys.getenv("CENSO31_CACHE", CACHE_DIR)
IDADES    <- 13:23
TIPOS     <- c("civil", "religioso", "consensual", "qualquer")
ROTULOS   <- c(civil = "Civil marriage", religioso = "Religious only", consensual = "Consensual union")
MIN_CASOS <- 10L  # mínimo de casos na amostra para publicar uma célula por UF
FAMILIAS  <- c("LPM", "Poisson")

# Grupo mais jovem (t) contra grupo mais velho (c).
CONTRASTES <- list(
  "13-15 vs 16-17" = list(t = 13:15, c = 16:17, papel = "principal"),
  "15 vs 16"       = list(t = 15L,   c = 16L,   papel = "limite"),
  "16-17 vs 18-19" = list(t = 16:17, c = 18:19, papel = "acima do limite"),
  "20-21 vs 22-23" = list(t = 20:21, c = 22:23, papel = "placebo")
)

if (!file.exists(ARQUIVO_PAINEL)) stop("Arquivo não encontrado: ", ARQUIVO_PAINEL, "\nRode censo_07 (13-30) antes.")


# Células UF x ano x idade x tipo ----

# Para cada célula, por tipo de união: soma dos pesos (w), dos pesos ao
# quadrado (w2) e casos na amostra (n); e o total de mulheres da célula
# (pop, s2, n_pop). "qualquer" soma todos os tipos. Células sem casos
# recebem zero.
agregar_por_tipo <- function(pessoas) {
  pessoas <- pessoas[idade %in% IDADES]
  pessoas[, tipo := fcase(em_uniao == 1L & natureza %in% 1:2, "civil",
                          em_uniao == 1L & natureza == 3L,    "religioso",
                          em_uniao == 1L & natureza == 4L,    "consensual",
                          em_uniao == 1L,                     "sem_natureza",
                          default = "sem_uniao")]

  totais <- pessoas[, list(pop = sum(peso), s2 = sum(peso^2), n_pop = .N), by = c("uf", "ano", "idade")]
  por_tipo <- pessoas[tipo != "sem_uniao", list(w = sum(peso), w2 = sum(peso^2), n = .N),
                      by = c("uf", "ano", "idade", "tipo")]
  qualquer <- por_tipo[, list(w = sum(w), w2 = sum(w2), n = sum(n), tipo = "qualquer"), by = c("uf", "ano", "idade")]

  sem_natureza <- por_tipo[tipo == "sem_natureza", sum(w)] / por_tipo[, sum(w)]
  message(sprintf("  %s: uniões sem natureza classificável: %.4f%%",
                  paste(unique(pessoas$ano), collapse = "/"), 100 * sem_natureza))

  todas_celulas <- CJ(uf = unique(totais$uf), ano = unique(totais$ano), idade = IDADES, tipo = TIPOS)
  celulas <- merge(todas_celulas, rbind(por_tipo[tipo != "sem_natureza"], qualquer, use.names = TRUE),
                   by = c("uf", "ano", "idade", "tipo"), all.x = TRUE)
  celulas[is.na(w), `:=`(w = 0, w2 = 0, n = 0L)]
  merge(celulas, totais, by = c("uf", "ano", "idade"), all.x = TRUE)
}

painel <- as.data.table(readRDS(ARQUIVO_PAINEL))
painel <- painel[feminino == 1L & ano %in% c(2010L, 2022L), list(uf, ano, idade, peso, em_uniao, natureza)]
celulas_2010_2022 <- agregar_por_tipo(painel)
rm(painel)
invisible(gc())

pessoas_2000 <- if (nzchar(ARQUIVO_2000)) {
  as.data.table(readRDS(ARQUIVO_2000))
} else {
  as.data.table(ler_parquet_2000(c("code_muni", "P001", "V0401", "V4752", "V0436", "V0437")))
}
pessoas_2000 <- pessoas_2000[as.integer(V0401) == 2L & as.integer(V4752) %in% IDADES]
pessoas_2000 <- pessoas_2000[, list(
  uf       = uf_to_sigla(substr(as.character(code_muni), 1, 2)),
  ano      = 2000L,
  idade    = as.integer(V4752),
  peso     = as.numeric(P001),
  em_uniao = as.integer(as.integer(V0436) == 1L),
  natureza = as.integer(V0437)
)]
pessoas_2000 <- pessoas_2000[!is.na(peso) & !is.na(uf)]
pessoas_2000[is.na(em_uniao), em_uniao := 0L]
celulas_2000 <- agregar_por_tipo(pessoas_2000)
rm(pessoas_2000)
invisible(gc())

celulas <- rbind(celulas_2000, celulas_2010_2022, use.names = TRUE)

# Conferência: a soma dos tipos nunca passa de "qualquer".
soma_tipos <- celulas[tipo != "qualquer", sum(w), by = c("uf", "ano", "idade")]
stopifnot(soma_tipos[celulas[tipo == "qualquer", list(uf, ano, idade, q = w)],
                     on = c("uf", "ano", "idade")][, all(V1 <= q + 1e-6)])
saveRDS(celulas, file.path(PASTA_CACHE, "censo_cu31_celulas.rds"))


# Funções das tabelas ----

# Prevalência (%) somando as células de cada grupo `por`. Erro-padrão
# aproximado com os pesos, ignorando o conglomerado do desenho amostral.
prevalencia <- function(dados, por) {
  dados[, list(w = sum(w), w2 = sum(w2), n = sum(n), pop = sum(pop), s2 = sum(s2), n_pop = sum(n_pop)), by = por][
    , `:=`(
      pct = 100 * w / pop,
      ep  = 100 * sqrt(pmax(w2 * (1 - 2 * w / pop) + (w / pop)^2 * s2, 0)) / pop
    )][]
}

# Tabelas por UF: apaga as células com 1 a MIN_CASOS - 1 casos na amostra.
suprimir_celulas_pequenas <- function(dados) {
  dados[n > 0L & n < MIN_CASOS, `:=`(w = NA_real_, pct = NA_real_, ep = NA_real_, n = NA_integer_)]
  dados[, list(uf, ano, tipo, pct, ep, casos_amostra = n, expandido = w, pop_amostra = n_pop), by = NULL]
}


# Tabelas descritivas ----

por_idade <- prevalencia(celulas, c("ano", "idade", "tipo"))
por_idade <- por_idade[, list(ano, idade, tipo, pct, ep, casos_amostra = n, expandido = w, pop_expandida = pop)][
  order(tipo, ano, idade)]
fwrite(por_idade, file.path(PASTA_SAIDA, "tab_cu31_idade.csv"))

# Salto entre idades vizinhas: prevalência na idade a / na idade a - 1.
saltos <- rbindlist(lapply(14:18, function(a) {
  abaixo <- por_idade[idade == a - 1L]
  acima  <- por_idade[idade == a]
  pares  <- merge(abaixo, acima, by = c("ano", "tipo"), suffixes = c("_lo", "_hi"))
  pares[, list(ano, tipo, de = a - 1L, para = a, razao = pct_hi / pct_lo,
               ep_log = sqrt((ep_lo / pct_lo)^2 + (ep_hi / pct_hi)^2), casos_lo = casos_amostra_lo)]
}))
fwrite(saltos[order(tipo, de, ano)], file.path(PASTA_SAIDA, "tab_cu31_salto.csv"))

uf_idade <- prevalencia(celulas[idade <= 18L], c("uf", "ano", "idade", "tipo"))
uf_idade <- cbind(idade = uf_idade$idade, suprimir_celulas_pequenas(copy(uf_idade)))
fwrite(uf_idade[order(tipo, uf, ano, idade)], file.path(PASTA_SAIDA, "tab_cu31_uf_idade.csv"))

celulas_grupo <- celulas[idade %in% 13:17][, grupo := fifelse(idade <= 15L, "13-15", "16-17")]
uf_grupo_bruto <- prevalencia(celulas_grupo, c("uf", "ano", "grupo", "tipo"))
uf_grupo <- cbind(grupo = uf_grupo_bruto$grupo, suprimir_celulas_pequenas(copy(uf_grupo_bruto)))
fwrite(uf_grupo[order(tipo, uf, ano, grupo)], file.path(PASTA_SAIDA, "tab_cu31_uf_grupo.csv"))

# Diferença em log entre grupos e entre Censos, por UF. Sem estimativa se
# alguma das quatro células tem menos casos que o mínimo.
larga <- dcast(uf_grupo_bruto[ano %in% c(2010L, 2022L)], uf + tipo ~ grupo + ano, value.var = c("pct", "ep", "n"))
uf_did <- larga[, {
  suficiente <- pmin(`n_13-15_2010`, `n_13-15_2022`, `n_16-17_2010`, `n_16-17_2022`) >= MIN_CASOS
  mudanca_1315 <- log(`pct_13-15_2022` / `pct_13-15_2010`)
  mudanca_1617 <- log(`pct_16-17_2022` / `pct_16-17_2010`)
  erro <- sqrt((`ep_13-15_2022` / `pct_13-15_2022`)^2 + (`ep_13-15_2010` / `pct_13-15_2010`)^2 +
                 (`ep_16-17_2022` / `pct_16-17_2022`)^2 + (`ep_16-17_2010` / `pct_16-17_2010`)^2)
  list(mudanca_1315 = fifelse(suficiente, mudanca_1315, NA_real_),
       mudanca_1617 = fifelse(suficiente, mudanca_1617, NA_real_),
       diferenca    = fifelse(suficiente, mudanca_1315 - mudanca_1617, NA_real_),
       ep           = fifelse(suficiente, erro, NA_real_))
}, by = c("uf", "tipo")]
fwrite(uf_did[order(tipo, uf)], file.path(PASTA_SAIDA, "tab_cu31_uf_did.csv"))


# Modelo ----

QUANTIDADES <- list(mudanca_pre = c(-1, 0), mudanca_pos = c(0, 1), excesso = c(1.2, 1))

# Mudança pré, pós e excesso a partir dos coeficientes de 2000 e 2022.
resumir <- function(modelo, nomes, rotulos) {
  b <- coef(modelo)[nomes]
  V <- vcov(modelo)[nomes, nomes]
  bind_rows(lapply(names(QUANTIDADES), function(quantidade) {
    pesos <- QUANTIDADES[[quantidade]]
    c(rotulos, list(quantidade = quantidade, estimativa = sum(pesos * b),
                    erro_padrao = sqrt(drop(t(pesos) %*% V %*% pesos)), n_celulas = modelo$nobs))
  }))
}

ajustar <- function(formula, dados, familia) {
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

base_modelo <- as.data.frame(celulas)
base_modelo$taxa <- base_modelo$w / base_modelo$pop

resultados <- list()
for (nome in names(CONTRASTES)) {
  for (familia in FAMILIAS) {
    contraste <- CONTRASTES[[nome]]
    dados <- base_modelo |>
      filter(idade %in% c(contraste$t, contraste$c)) |>
      mutate(trat = as.integer(idade %in% contraste$t),
             t_00 = trat * (ano == 2000L),
             t_22 = trat * (ano == 2022L),
             y    = if (familia == "LPM") 100 * taxa else taxa)
    rotulos <- list(contraste = nome, papel = contraste$papel, familia = familia)

    for (tipo_escolhido in TIPOS) {
      modelo <- ajustar(y ~ t_00 + t_22 | uf^idade + uf^ano, filter(dados, tipo == tipo_escolhido), familia)
      if (!is.null(modelo)) {
        resultados[[length(resultados) + 1]] <- resumir(modelo, c("t_00", "t_22"), c(rotulos, tipo = tipo_escolhido))
      }
    }

    # Civil menos consensual: empilha os dois tipos.
    empilhado <- dados |>
      filter(tipo %in% c("civil", "consensual")) |>
      mutate(civil = as.integer(tipo == "civil"), c_00 = civil * t_00, c_22 = civil * t_22)
    modelo <- ajustar(y ~ t_00 + t_22 + c_00 + c_22 | tipo^uf^idade + tipo^uf^ano, empilhado, familia)
    if (!is.null(modelo)) {
      resultados[[length(resultados) + 1]] <- resumir(modelo, c("c_00", "c_22"),
                                                      c(rotulos, tipo = "civil menos consensual"))
    }
  }
}
resultados <- bind_rows(resultados) |>
  mutate(pct = if_else(familia == "Poisson", 100 * (exp(estimativa) - 1), NA_real_))
fwrite(resultados, file.path(PASTA_SAIDA, "tab_cu31_modelo.csv"))


# Figuras ----

tema <- tema_artigo(legenda_embaixo = TRUE)

prevalencia_figura <- as.data.frame(por_idade) |>
  filter(tipo %in% names(ROTULOS), idade <= 20L, pct > 0) |>
  mutate(tipo = factor(ROTULOS[tipo], levels = ROTULOS), ano = factor(ano))
grafico_idade <- ggplot(prevalencia_figura, aes(idade, pct, colour = ano, group = ano)) +
  geom_vline(xintercept = 15.5, linetype = "dashed", linewidth = 0.3, colour = "grey40") +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1) +
  facet_wrap(~ tipo) +
  scale_y_log10() +
  scale_x_continuous(breaks = 13:20) +
  scale_colour_manual(values = c(`2000` = "grey65", `2010` = "#2a78d6", `2022` = "#c8452f")) +
  labs(x = "Age", y = "Share of girls and women (%, log scale)") +
  tema
salvar_figura(grafico_idade, "fig_census_civil_age", altura = 8, pasta = PASTA_SAIDA,
              copiar_overleaf = PASTA_SAIDA == OUT_DIR)

CONTRASTES_FIGURA <- c("13-15 vs 16-17", "15 vs 16", "20-21 vs 22-23")
contrastes_figura <- resultados |>
  filter(familia == "Poisson", tipo %in% names(ROTULOS), quantidade %in% c("mudanca_pre", "mudanca_pos"),
         contraste %in% CONTRASTES_FIGURA) |>
  mutate(tipo      = factor(ROTULOS[tipo], levels = rev(ROTULOS)),
         contraste = factor(contraste, levels = CONTRASTES_FIGURA),
         periodo   = if_else(quantidade == "mudanca_pre", "2000–2010", "2010–2022"))
grafico_contrastes <- ggplot(contrastes_figura, aes(estimativa, tipo, colour = periodo)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_pointrange(aes(xmin = estimativa - 1.96 * erro_padrao, xmax = estimativa + 1.96 * erro_padrao),
                  position = position_dodge(width = 0.5), size = 0.2, linewidth = 0.4) +
  facet_wrap(~ contraste, scales = "free_x") +
  scale_colour_manual(values = c(`2000–2010` = "grey55", `2010–2022` = "#2a78d6")) +
  labs(x = "Change in the younger group relative to the older group (log points)", y = NULL) +
  tema
salvar_figura(grafico_contrastes, "fig_census_civil_contrast", altura = 7, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\ncenso_31_civil_religioso.R concluído.")
