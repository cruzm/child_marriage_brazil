# =============================================================================
# pnadc_04_descritivas.R
# Descritivas da PNADC para o relatório (sem modelo)
# =============================================================================
#
# O que faz
#   1. Prevalência de união por grupo de idade e ano, com IC de 95%.
#   2. Prevalência por período (2012-2014, 2016-2018, 2022-2025) e mudança.
#   3. Distribuição por idade das meninas de 13-17 em união.
#   4. Condição no domicílio das mulheres em união.
#   5. Perfil das meninas de 15-17, em união e fora dela.
#
# Medidas de união (mulheres; a PNADC só identifica união pela condição no
# domicílio)
#   conjuge   cônjuge ou companheira do responsável
#   ampla     conjuge + genro ou nora
#   completa  ampla + responsável com cônjuge no domicílio (a principal; a mais
#             próxima do Censo 2022)
#
# Erro-padrão
#   A amostra tem poucas uniões aos 13-15 anos. Toda estimativa sai com o
#   erro-padrão do desenho (estrato e UPA, conglomerado último, com reposição),
#   tratando idade, período e união como domínios, e as tabelas trazem o
#   número de uniões na amostra.
#
# Memória
#   Usa data.table (exceção do guia de estilo): o cache completo ocupa cerca de
#   7,8 GB na memória. Na primeira execução ele é lido uma vez, reduzido às
#   colunas e mulheres necessárias e gravado como pnadc_uniao_slim.rds; as
#   execuções seguintes leem só a versão reduzida.
#
# Entradas  data/cache/pnadc_anual_cache.rds (01_importacao) ou pnadc_uniao_slim.rds
# Saídas    outputs/tab_pn04_prev_ano.csv, _prev_periodo, _mudanca, _idades,
#           _arranjo, _perfil; fig_pnadc_prev_ci (copiada para o Overleaf)
# Opções    PNADC04_ANUAL (cache completo para teste), PNADC04_SLIM, PNADC04_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
library(data.table)


# Parâmetros ----

ARQUIVO_COMPLETO <- Sys.getenv("PNADC04_ANUAL", file.path(CACHE_DIR, "pnadc_anual_cache.rds"))
ARQUIVO_REDUZIDO <- Sys.getenv("PNADC04_SLIM", file.path(CACHE_DIR, "pnadc_uniao_slim.rds"))
PASTA_SAIDA      <- Sys.getenv("PNADC04_OUT", OUT_DIR)
USAR_REDUZIDO    <- file.exists(ARQUIVO_REDUZIDO) && Sys.getenv("PNADC04_ANUAL") == ""

GRUPOS   <- c("13-15", "16-17", "18-19", "20-23", "24-30")
PERIODOS <- c("2012-2014", "2016-2018", "2022-2025")
ANTES_DEPOIS <- c("2012-2018", "2022-2025")
COLUNAS <- c("Ano", "UF", "Estrato", "UPA", "n_domic", "V1014", "pes_comcalib", "condno_domic",
             "sexo", "idade", "cor_raca", "freq_esc", "sit_domic")
UFS_NORTE_NORDESTE <- c(
  "Rondônia", "Acre", "Amazonas", "Roraima", "Pará", "Amapá", "Tocantins", "Maranhão",
  "Piauí", "Ceará", "Rio Grande do Norte", "Paraíba", "Pernambuco", "Alagoas", "Sergipe", "Bahia"
)


# Dados ----

if (USAR_REDUZIDO) {
  pnadc <- readRDS(ARQUIVO_REDUZIDO)
  setDT(pnadc)
  message("Cache reduzido: ", nrow(pnadc), " mulheres de 13-30 anos.")
} else {
  pnadc <- readRDS(ARQUIVO_COMPLETO)
  setDT(pnadc)  # converte sem copiar
  faltando <- setdiff(COLUNAS, names(pnadc))
  if (length(faltando)) stop("Colunas ausentes no cache: ", paste(faltando, collapse = ", "))
  pnadc[, setdiff(names(pnadc), COLUNAS) := NULL]  # apaga colunas sem copiar a tabela
  invisible(gc())

  # "Tem cônjuge no domicílio" precisa de todas as pessoas do domicílio, por
  # isso vem antes do filtro de mulheres.
  pnadc[, conj := grepl("^Cônjuge", as.character(condno_domic))]
  pnadc[, tem_conj := any(conj), by = .(Ano, UPA, n_domic, V1014)]

  total_pessoas <- nrow(pnadc)
  pnadc <- pnadc[as.character(sexo) == "Feminino" &
                   as.integer(as.character(idade)) %between% c(13L, 30L) &
                   !is.na(pes_comcalib)]
  invisible(gc())
  message(sprintf("Mulheres de 13-30 anos: %d de %d pessoas.", nrow(pnadc), total_pessoas))

  if (Sys.getenv("PNADC04_ANUAL") == "") {
    saveRDS(pnadc, ARQUIVO_REDUZIDO)
    message("Cache reduzido gravado: ", ARQUIVO_REDUZIDO)
  }
}

# Variáveis de análise
pnadc[, `:=`(
  ano   = as.integer(as.character(Ano)),
  idade = as.integer(as.character(idade)),
  cond  = as.character(condno_domic)
)]
pnadc[, `:=`(
  conjuge = as.integer(conj),
  genro   = as.integer(cond == "Genro ou nora"),
  chefe   = as.integer(cond == "Pessoa responsável pelo domicílio" & tem_conj)
)]
pnadc[, `:=`(
  ampla    = as.integer(conjuge | genro),
  completa = as.integer(conjuge | genro | chefe)
)]
pnadc[, `:=`(
  grupo = fcase(idade <= 15L, "13-15", idade <= 17L, "16-17", idade <= 19L, "18-19",
                idade <= 23L, "20-23", default = "24-30"),
  periodo = fcase(ano %between% c(2012L, 2014L), "2012-2014",
                  ano %between% c(2016L, 2018L), "2016-2018",
                  ano >= 2022L, "2022-2025",
                  default = NA_character_),
  antes_depois = fcase(ano <= 2018L, "2012-2018", ano >= 2022L, "2022-2025", default = NA_character_),
  estr     = paste(ano, Estrato),
  upa      = paste(ano, UPA),
  escola   = as.integer(grepl("^Sim", as.character(freq_esc))),
  rural    = as.integer(grepl("^Rural", as.character(sit_domic))),
  negra    = as.integer(as.character(cor_raca) %in% c("Preta", "Parda")),
  norte_ne = as.integer(substr(as.character(UF), 1, 1) %in% c("1", "2") |
                          as.character(UF) %in% UFS_NORTE_NORDESTE)
)]
setnames(pnadc, "pes_comcalib", "w")


# Estimador: média num domínio com erro-padrão do desenho ----
# Linearização: z_i = 1[domínio] w_i (y_i - média) / (soma dos pesos do domínio),
# somado por UPA; variância = soma por estrato de n_h/(n_h - 1) soma (z_hc - média_h)^2.
# Estratos com uma só UPA não contribuem. A base são todas as mulheres de 13-30
# do mesmo conjunto de anos, e fora do domínio z = 0, para não subestimar a
# variância.

media_no_dominio <- function(base, variavel, dominio) {
  dados <- base[, .(estr, upa, w, y = get(variavel), no_dominio = dominio)]
  dados <- dados[!(no_dominio & is.na(y))]

  soma_pesos <- dados[no_dominio == TRUE, sum(w)]
  media <- dados[no_dominio == TRUE, sum(w * y) / soma_pesos]

  dados[, z := fifelse(no_dominio, w * (y - media) / soma_pesos, 0)]
  por_upa <- dados[, .(z = sum(z)), by = .(estr, upa)]
  por_upa[, `:=`(n_upas = .N, z_medio = mean(z)), by = estr]
  variancia <- por_upa[n_upas > 1, sum(n_upas / (n_upas - 1) * (z - z_medio)^2)]

  data.table(est = media, se = sqrt(variancia),
             n = dados[no_dominio == TRUE, .N], n_sim = dados[no_dominio == TRUE, sum(y)])
}

# Aplica media_no_dominio a cada linha de `combinacoes`. `estimar_linha`
# recebe uma linha (lista) e devolve o resultado com as colunas de identificação.
estimar_combinacoes <- function(combinacoes, estimar_linha) {
  resultado <- rbindlist(lapply(seq_len(nrow(combinacoes)), function(i) estimar_linha(combinacoes[i])))
  resultado[, `:=`(est = 100 * est, se = 100 * se)]
  resultado
}


# 1. Prevalência por grupo e ano ----

prev_ano <- estimar_combinacoes(
  CJ(ano = sort(unique(pnadc$ano)), grupo = GRUPOS, medida = c("completa", "ampla", "conjuge"),
     sorted = FALSE),
  function(linha) {
    do_ano <- pnadc[ano == linha$ano]
    media_no_dominio(do_ano, linha$medida, do_ano$grupo == linha$grupo)[
      , `:=`(ano = linha$ano, grupo = linha$grupo, medida = linha$medida)]
  }
)
fwrite(prev_ano, file.path(PASTA_SAIDA, "tab_pn04_prev_ano.csv"))


# 2. Prevalência por período e mudança ----
# Os períodos têm domicílios diferentes (visita 1), então as variâncias somam.

com_periodo <- pnadc[!is.na(periodo)]
prev_periodo <- estimar_combinacoes(
  CJ(grupo = GRUPOS, medida = c("completa", "ampla"), periodo = PERIODOS, sorted = FALSE),
  function(linha) {
    dominio <- com_periodo$grupo == linha$grupo & com_periodo$periodo == linha$periodo
    media_no_dominio(com_periodo, linha$medida, dominio)[
      , `:=`(periodo = linha$periodo, grupo = linha$grupo, medida = linha$medida)]
  }
)

mudanca <- dcast(prev_periodo, grupo + medida ~ periodo, value.var = c("est", "se"))
mudanca[, `:=`(
  dif_pp  = `est_2022-2025` - `est_2016-2018`,
  se_dif  = sqrt(`se_2022-2025`^2 + `se_2016-2018`^2),
  pct     = 100 * (`est_2022-2025` / `est_2016-2018` - 1),
  pct_pre = 100 * (`est_2016-2018` / `est_2012-2014` - 1)
)]
fwrite(prev_periodo, file.path(PASTA_SAIDA, "tab_pn04_prev_periodo.csv"))
fwrite(mudanca, file.path(PASTA_SAIDA, "tab_pn04_mudanca.csv"))


# 3. Idade das meninas de 13-17 em união ----

antes_e_depois <- pnadc[!is.na(antes_depois)]
idades <- estimar_combinacoes(
  CJ(periodo = ANTES_DEPOIS, idade = 13:17, sorted = FALSE),
  function(linha) {
    antes_e_depois[, tem_a_idade := as.integer(idade == linha$idade)]
    dominio <- antes_e_depois$idade <= 17L & antes_e_depois$completa == 1L &
      antes_e_depois$antes_depois == linha$periodo
    media_no_dominio(antes_e_depois, "tem_a_idade", dominio)[
      , `:=`(periodo = linha$periodo, idade = linha$idade)]
  }
)
fwrite(idades, file.path(PASTA_SAIDA, "tab_pn04_idades.csv"))


# 4. Condição no domicílio das mulheres em união ----

arranjo <- estimar_combinacoes(
  CJ(periodo = ANTES_DEPOIS, grupo = GRUPOS, condicao = c("conjuge", "genro", "chefe"), sorted = FALSE),
  function(linha) {
    dominio <- antes_e_depois$grupo == linha$grupo & antes_e_depois$completa == 1L &
      antes_e_depois$antes_depois == linha$periodo
    media_no_dominio(antes_e_depois, linha$condicao, dominio)[
      , `:=`(periodo = linha$periodo, grupo = linha$grupo, condicao = linha$condicao)]
  }
)
fwrite(arranjo, file.path(PASTA_SAIDA, "tab_pn04_arranjo.csv"))


# 5. Perfil das meninas de 15-17, em união e fora ----

perfil <- estimar_combinacoes(
  CJ(periodo = ANTES_DEPOIS, uniao = 0:1, variavel = c("escola", "rural", "negra", "norte_ne"),
     sorted = FALSE),
  function(linha) {
    dominio <- antes_e_depois$idade %between% c(15L, 17L) & antes_e_depois$completa == linha$uniao &
      antes_e_depois$antes_depois == linha$periodo
    media_no_dominio(antes_e_depois, linha$variavel, dominio)[
      , `:=`(periodo = linha$periodo, uniao = linha$uniao, variavel = linha$variavel)]
  }
)
fwrite(perfil, file.path(PASTA_SAIDA, "tab_pn04_perfil.csv"))

message("\nPrevalência por período (medida completa, %):")
print(mudanca[medida == "completa",
              .(grupo, `est_2012-2014`, `est_2016-2018`, `est_2022-2025`, dif_pp, se_dif, pct, pct_pre)])


# Figura: prevalência por ano com IC de 95%, medida completa ----

pontos <- prev_ano[medida == "completa"][, grupo := factor(grupo, GRUPOS)]

grafico <- ggplot(pontos, aes(ano, est)) +
  annotate("rect", xmin = 2019, xmax = 2022, ymin = -Inf, ymax = Inf, fill = "grey93") +
  geom_vline(xintercept = 2019 + 70 / 365, linetype = "dashed", linewidth = 0.3) +
  geom_errorbar(aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se),
                width = 0, linewidth = 0.4, colour = "#2a78d6") +
  geom_point(size = 1.2, colour = "#2a78d6") +
  facet_wrap(~ grupo, scales = "free_y", nrow = 2) +
  expand_limits(y = 0) +
  scale_x_continuous(breaks = seq(2012, 2025, 3)) +
  labs(x = "Year", y = "Women in union (%)") +
  tema_artigo()
salvar_figura(grafico, "fig_pnadc_prev_ci", altura = 10, pasta = PASTA_SAIDA,
              copiar_overleaf = PASTA_SAIDA == OUT_DIR)

message("\npnadc_04_descritivas.R concluído.")
