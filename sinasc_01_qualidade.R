# =============================================================================
# sinasc_01_qualidade.R
# Conferência do SINASC 2012-2024 e cache das mães de 10 a 24 anos
# =============================================================================
#
# Perguntas
#   1. Os códigos do estado civil da mãe (ESTCIVMAE) mudam entre anos?
#   2. Quanto falta de estado civil, data de nascimento da mãe e semanas de
#      gestação, por ano, UF e idade?
#   3. A idade exata, pela data de nascimento da mãe, bate com IDADEMAE?
#   4. Série mensal de mães casadas e em união consensual, por idade na concepção.
#   5. Perto dos 16 anos: proporção casada por idade exata na concepção, antes
#      e depois da lei (descritiva, base do diff-in-disc).
#
# Códigos
#   Estado civil: 1 solteira, 2 casada, 3 viúva, 4 separada, 5 união consensual,
#   9 ignorado. Concepção = parto - semanas de gestação. Uma concepção só tem
#   todos os nascimentos observados se cair entre set/2011 e jan do último ano
#   (gestação de 19 a 45 semanas dentro dos anos baixados).
#
# Usa data.table (exceção do guia de estilo): lê 351 arquivos e milhões de partos.
#
# Entradas  data/raw/sinasc/definitivo/DNxxAAAA.dbc (sinasc_00)
# Saídas    data/cache/sinasc_maes_10a24.rds; outputs/tab_sn01_codigos.csv,
#           _faltas_uf, _faltas_ano, _mensal, _perto16; fig_sinasc_marital_monthly,
#           fig_sinasc_missing_uf, fig_sinasc_age16
# Opções    SINASC01_PASTA, SINASC01_PADRAO, SINASC01_OUT, SINASC01_CACHE
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_sinasc.R"))
library(data.table)


# Parâmetros ----

PASTA_DBC    <- Sys.getenv("SINASC01_PASTA", here("data", "raw", "sinasc", "definitivo"))
PADRAO       <- Sys.getenv("SINASC01_PADRAO", "^DN[A-Z]{2}20[0-9]{2}\\.dbc$")
PASTA_SAIDA  <- Sys.getenv("SINASC01_OUT", OUT_DIR)
ARQUIVO_MAES <- Sys.getenv("SINASC01_CACHE", file.path(CACHE_DIR, "sinasc_maes_10a24.rds"))
COLUNAS <- c("CODMUNRES", "DTNASC", "IDADEMAE", "ESTCIVMAE", "DTNASCMAE", "SEMAGESTAC", "DTULTMENST")


# Leitura dos arquivos ----

arquivos <- list.files(PASTA_DBC, pattern = PADRAO, full.names = TRUE, ignore.case = TRUE)
if (!length(arquivos)) stop("Nenhum arquivo em ", PASTA_DBC, ". Rode sinasc_00 antes.")
ULTIMO_ANO <- max(as.integer(substr(basename(arquivos), 5, 8)))
JANELA_CONCEPCAO <- as.Date(c("2011-09-01", sprintf("%d-01-31", ULTIMO_ANO)))
message(length(arquivos), " arquivos, até ", ULTIMO_ANO, ".")

# Lê um arquivo DNxxAAAA.dbc e devolve as colunas usadas, já convertidas.
ler_arquivo <- function(arquivo) {
  partos <- as.data.table(datasusr::read_datasus_dbc(arquivo, guess_types = FALSE, verbose = FALSE))
  setnames(partos, toupper(names(partos)))
  for (coluna in setdiff(COLUNAS, names(partos))) partos[, (coluna) := NA_character_]
  partos <- partos[, ..COLUNAS]
  partos[, `:=`(
    uf        = substr(basename(arquivo), 3, 4),
    ano       = as.integer(substr(basename(arquivo), 5, 8)),
    idade     = suppressWarnings(as.integer(IDADEMAE)),
    estciv    = suppressWarnings(as.integer(ESTCIVMAE)),
    dtnasc    = as.Date(DTNASC, "%d%m%Y"),
    dtnascmae = as.Date(DTNASCMAE, "%d%m%Y"),
    semanas   = suppressWarnings(as.integer(SEMAGESTAC))
  )]
  partos[!is.na(semanas) & (semanas < 19L | semanas > 45L), semanas := NA_integer_]  # implausíveis
  partos[, grupo := cut(idade, c(9, 15, 17, 19, 24, 29, 99),
                        labels = c("10-15", "16-17", "18-19", "20-24", "25-29", "30+"))]
  partos
}

codigos <- list()
faltas  <- list()
maes    <- list()
for (k in seq_along(arquivos)) {
  partos <- ler_arquivo(arquivos[k])

  codigos[[k]] <- partos[, .N, by = .(uf, ano, estciv)]
  faltas[[k]] <- partos[, .(
    n                 = .N,
    estciv_ausente    = mean(is.na(estciv) | estciv == 9L),
    dtnascmae_ausente = mean(is.na(dtnascmae)),
    semanas_ausente   = mean(is.na(semanas)),
    dum_ausente       = mean(is.na(DTULTMENST) | DTULTMENST == ""),
    idade_discorda    = mean(floor(as.numeric(dtnasc - dtnascmae) / 365.25) != idade, na.rm = TRUE)
  ), by = .(uf, ano, grupo)]
  maes[[k]] <- partos[idade >= 10L & idade <= 24L,
                      .(uf, ano, codmunres = CODMUNRES, dtnasc, dtnascmae, idade, estciv, semanas)]

  message(sprintf("[%d/%d] %s: %d nascimentos", k, length(arquivos), basename(arquivos[k]), nrow(partos)))
  rm(partos)
  invisible(gc())
}
codigos <- rbindlist(codigos)
faltas  <- rbindlist(faltas)
maes    <- rbindlist(maes)


# Cache das mães de 10-24 anos ----

maes[, dtconc := dtnasc - 7L * semanas]
maes[, idade_conc := as.numeric(dtconc - dtnascmae) / 365.25]
maes[!is.na(idade_conc) & (idade_conc < 8 | idade_conc > 26), idade_conc := NA_real_]
saveRDS(maes, ARQUIVO_MAES, compress = FALSE)
message(sprintf("Cache: %d mães de 10-24 anos.", nrow(maes)))


# Tabelas de qualidade ----

fwrite(dcast(codigos, ano + estciv ~ ., value.var = "N", fun.aggregate = sum),
       file.path(PASTA_SAIDA, "tab_sn01_codigos.csv"))
fwrite(faltas, file.path(PASTA_SAIDA, "tab_sn01_faltas_uf.csv"))

COLUNAS_FALTA <- c("estciv_ausente", "dtnascmae_ausente", "semanas_ausente", "dum_ausente", "idade_discorda")
faltas_por_ano <- faltas[, lapply(.SD, weighted.mean, w = n, na.rm = TRUE), by = .(ano, grupo),
                         .SDcols = COLUNAS_FALTA]
faltas_por_ano <- merge(faltas_por_ano, faltas[, .(n = sum(n)), by = .(ano, grupo)], by = c("ano", "grupo"))
fwrite(faltas_por_ano, file.path(PASTA_SAIDA, "tab_sn01_faltas_ano.csv"))

message("\nAusentes por ano, mães de 10-15 anos (%):")
print(faltas_por_ano[grupo == "10-15", .(ano, n, estciv = round(100 * estciv_ausente, 1),
                                          dtnascmae = round(100 * dtnascmae_ausente, 1))])


# Série mensal por idade na concepção ----

maes[, grupo_conc := cut(idade_conc, c(10, 16, 18, 20, 25), right = FALSE,
                         labels = c("10-15", "16-17", "18-19", "20-24"))]
mensal <- maes[!is.na(grupo_conc) & dtconc >= JANELA_CONCEPCAO[1] & dtconc <= JANELA_CONCEPCAO[2] &
                 !is.na(estciv) & estciv != 9L,
               .(n = .N, casada = mean(estciv == 2L), consensual = mean(estciv == 5L),
                 solteira = mean(estciv == 1L)),
               by = .(mes = as.Date(format(dtconc, "%Y-%m-01")), grupo = grupo_conc)][order(grupo, mes)]
fwrite(mensal, file.path(PASTA_SAIDA, "tab_sn01_mensal.csv"))


# Perto dos 16 anos ----

perto_de_16 <- maes[!is.na(idade_conc) & idade_conc >= 14 & idade_conc < 18 &
                      dtconc >= JANELA_CONCEPCAO[1] & dtconc <= JANELA_CONCEPCAO[2] &
                      !is.na(estciv) & estciv != 9L]
perto_de_16[, `:=`(faixa   = floor(idade_conc * 4) / 4,
                   periodo = fifelse(dtconc < DATA_DA_LEI, "Before the law", "After the law"))]
por_faixa <- perto_de_16[, .(n = .N, casada = mean(estciv == 2L), consensual = mean(estciv == 5L)),
                         by = .(periodo, faixa)][order(periodo, faixa)]
fwrite(por_faixa, file.path(PASTA_SAIDA, "tab_sn01_perto16.csv"))


# Figuras ----

tema <- tema_artigo(legenda_embaixo = TRUE)
copiar <- PASTA_SAIDA == OUT_DIR
ROTULOS <- c(casada = "Married", consensual = "Consensual union")
CORES_IDADE <- c("10-15" = "#c0392b", "16-17" = "#eb6834", "18-19" = "#2a78d6", "20-24" = "grey40")

serie_mensal <- melt(mensal, id.vars = c("mes", "grupo", "n"), measure.vars = c("casada", "consensual"))
serie_mensal[, variable := factor(variable, names(ROTULOS), ROTULOS)]
grafico_mensal <- ggplot(serie_mensal, aes(mes, 100 * value, colour = grupo)) +
  geom_vline(xintercept = DATA_DA_LEI, linetype = "dashed", linewidth = 0.3) +
  geom_vline(xintercept = as.Date("2020-03-01"), linetype = "dotted", linewidth = 0.3) +
  geom_line(linewidth = 0.35) +
  facet_wrap(~ variable, scales = "free_y") +
  scale_colour_manual(values = CORES_IDADE) +
  labs(x = "Month of conception", y = "Share of mothers (%)") +
  tema
salvar_figura(grafico_mensal, "fig_sinasc_marital_monthly", altura = 8, pasta = PASTA_SAIDA,
              copiar_overleaf = copiar)

ausentes_uf <- faltas[grupo %in% c("10-15", "16-17", "18-19"),
                      .(ausente = weighted.mean(estciv_ausente, n)), by = .(uf, ano)]
grafico_ausentes <- ggplot(ausentes_uf, aes(factor(ano), uf, fill = 100 * ausente)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "#c0392b", name = "Missing marital status, ages 10-19 (%)") +
  labs(x = NULL, y = NULL) +
  tema +
  theme(legend.title = element_text(size = 8))
salvar_figura(grafico_ausentes, "fig_sinasc_missing_uf", altura = 12, pasta = PASTA_SAIDA,
              copiar_overleaf = copiar)

faixas_longas <- melt(por_faixa, id.vars = c("periodo", "faixa", "n"), measure.vars = c("casada", "consensual"))
faixas_longas[, `:=`(variable = factor(variable, names(ROTULOS), ROTULOS),
                     periodo  = factor(periodo, c("Before the law", "After the law")))]
grafico_16 <- ggplot(faixas_longas, aes(faixa + 0.125, 100 * value, colour = periodo)) +
  geom_vline(xintercept = IDADE_DE_CORTE, linetype = "dashed", linewidth = 0.3) +
  geom_point(size = 1.1) +
  geom_line(linewidth = 0.3) +
  facet_wrap(~ variable, scales = "free_y") +
  scale_colour_manual(values = c("grey45", "#2a78d6")) +
  labs(x = "Exact age at conception", y = "Share of mothers (%)") +
  tema
salvar_figura(grafico_16, "fig_sinasc_age16", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\nsinasc_01_qualidade.R concluído.")
