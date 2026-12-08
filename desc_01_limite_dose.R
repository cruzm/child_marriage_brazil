# =============================================================================
# desc_01_limite_dose.R
# Quanto da união precoce a lei poderia ter alcançado diretamente?
# =============================================================================
#
# Ideia
#   A lei proíbe o casamento civil abaixo de 16 anos. Pelo canal direto, o
#   máximo que ela pode reduzir a união é eliminar os casamentos civis que
#   existiriam sem ela. Se parte desses casais passasse a viver em união
#   consensual, o efeito sobre a união seria ainda menor. Então:
#
#       efeito direto sobre a união  está em  [-(C* - C_obs), 0]
#
#   C*    casamento civil abaixo de 16 que existiria sem a lei (contrafactual)
#   C_obs casamento civil observado depois da lei
#   O limite não cobre efeitos indiretos (a lei mudar normas e reduzir também
#   uniões informais).
#
# Blocos
#   A. Estoque (Censo, 13-15 anos): queda da união 2010-2022 contra o máximo
#      do canal direto. C* em duas versões: nível de 2010 (limite superior) e
#      a queda proporcional de 2000-2010 continuando por mais 12 anos.
#   B. Fluxo: casamentos registrados abaixo de 16 por ano (2016-2018) contra as
#      primeiras uniões que começam abaixo de 16 por ano (taxa da PNS x meninas
#      de 13-15 ainda não unidas).
#   C. Poder: o efeito máximo do canal direto contra o efeito mínimo detectável.
#
# Entradas  outputs/tab_cu31_idade.csv (censo_31), tab_rc00_contagens.csv (rc_00),
#           tab_pns04_taxa.csv (pns_04), tab_pn04_mudanca.csv (pnadc_04);
#           projeções IBGE 2024 (util_rc.R)
# Saídas    outputs/tab_desc01_limite.csv, tab_desc01_fluxo.csv, tab_desc01_poder.csv
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_rc.R"))

ler_tabela <- function(arquivo) read_csv(file.path(OUT_DIR, arquivo), show_col_types = FALSE)


# A. Estoque, Censo ----

censo_13_15 <- ler_tabela("tab_cu31_idade.csv") |>
  filter(between(idade, 13, 15))

# Média das idades 13-15 ponderada pela população, para um tipo de união e um
# ano; erro-padrão supondo idades independentes.
media_13_15 <- function(tipo_uniao, ano_censo) {
  dados <- filter(censo_13_15, tipo == tipo_uniao, ano == ano_censo)
  peso <- dados$pop_expandida / sum(dados$pop_expandida)
  c(est = sum(peso * dados$pct), se = sqrt(sum(peso^2 * dados$ep^2)))
}

uniao_2010  <- media_13_15("qualquer", 2010)
uniao_2022  <- media_13_15("qualquer", 2022)
civil_2000  <- media_13_15("civil", 2000)
civil_2010  <- media_13_15("civil", 2010)
civil_2022  <- media_13_15("civil", 2022)

queda_uniao    <- uniao_2022[["est"]] - uniao_2010[["est"]]
se_queda_uniao <- sqrt(uniao_2022[["se"]]^2 + uniao_2010[["se"]]^2)

# Dois contrafactuais para o casamento civil em 2022.
CONTRAFACTUAIS <- c(
  nivel_2010          = civil_2010[["est"]],
  tendencia_2000_2010 = civil_2010[["est"]] * (civil_2010[["est"]] / civil_2000[["est"]])^1.2
)

# a / |b| e seu erro-padrão pelo método delta.
razao_delta <- function(a, var_a, b, var_b) {
  r <- a / abs(b)
  c(r = r, se = r * sqrt(var_a / a^2 + var_b / b^2))
}

estoque <- imap(CONTRAFACTUAIS, function(civil_contrafactual, nome) {
  efeito_maximo <- civil_contrafactual - civil_2022[["est"]]
  parcela <- razao_delta(efeito_maximo, civil_2022[["se"]]^2 + civil_2010[["se"]]^2,
                         queda_uniao, se_queda_uniao)
  tibble(
    bloco                      = "A. Stock, Census, ages 13-15",
    contrafactual              = nome,
    uniao_2010                 = uniao_2010[["est"]],
    uniao_2022                 = uniao_2022[["est"]],
    queda_uniao_pp             = queda_uniao,
    se_queda                   = se_queda_uniao,
    civil_2010                 = civil_2010[["est"]],
    civil_2022                 = civil_2022[["est"]],
    civil_contrafactual        = civil_contrafactual,
    max_canal_direto_pp        = efeito_maximo,
    parcela_da_queda           = 100 * parcela[["r"]],
    se_parcela                 = 100 * parcela[["se"]],
    parcela_se_eliminasse_tudo = 100 * civil_contrafactual / abs(queda_uniao)
  )
}) |>
  list_rbind()


# B. Fluxo: Registro Civil, PNS e projeções ----

casamentos_abaixo_16 <- ler_tabela("tab_rc00_contagens.csv") |>
  filter(between(ano, 2016, 2018)) |>
  pull(under16) |>
  mean()

# Taxa anual de primeira união aos 13-15. 2018 só foi parcialmente observado
# na PNS 2019, por isso 2014-2017.
taxa_primeira_uniao <- ler_tabela("tab_pns04_taxa.csv") |>
  filter(grupo == "13-15", between(ano, 2014, 2017)) |>
  summarise(taxa = weighted.mean(taxa, n)) |>
  pull(taxa) / 100

meninas_13_15 <- pop_feminina() |>
  filter(between(idade, 13, 15), between(ano, 2016, 2018)) |>
  group_by(ano) |>
  summarise(pop = sum(pop)) |>
  pull(pop) |>
  mean()

ainda_nao_unidas <- 1 - uniao_2010[["est"]] / 100  # aproximação pelo Censo 2010
primeiras_unioes <- taxa_primeira_uniao * meninas_13_15 * ainda_nao_unidas

fluxo <- tibble(
  bloco                    = "B. Flow, Civil Registry and PNS",
  casamentos_u16_ano       = casamentos_abaixo_16,
  taxa_primeira_uniao_1315 = 100 * taxa_primeira_uniao,
  meninas_1315             = meninas_13_15,
  novas_unioes_u16_ano     = primeiras_unioes,
  parcela_registrada       = 100 * casamentos_abaixo_16 / primeiras_unioes
)


# C. Poder ----

pnadc <- ler_tabela("tab_pn04_mudanca.csv") |>
  filter(grupo == "13-15", medida == "completa")

maximo_nivel_2010 <- estoque$max_canal_direto_pp[estoque$contrafactual == "nivel_2010"]

poder <- tibble(
  desenho = c("PNADC, change 2016-2018 to 2022-2025, ages 13-15 (p.p.)",
              "Census, change 2010-2022, ages 13-15 (p.p.)"),
  mudanca_observada = c(pnadc$dif_pp, queda_uniao),
  se                = c(pnadc$se_dif, se_queda_uniao),
  mde_80            = 2.8 * c(pnadc$se_dif, se_queda_uniao),
  max_canal_direto  = maximo_nivel_2010
)


# Gravação ----

write_csv(estoque, file.path(OUT_DIR, "tab_desc01_limite.csv"))
write_csv(fluxo,   file.path(OUT_DIR, "tab_desc01_fluxo.csv"))
write_csv(poder,   file.path(OUT_DIR, "tab_desc01_poder.csv"))

arredondar <- \(tabela) mutate(tabela, across(where(is.numeric), \(x) round(x, 3)))
message("\nA. Estoque (Censo, 13-15, %):")
print(arredondar(estoque), width = Inf)
message("\nB. Fluxo:")
print(arredondar(fluxo), width = Inf)
message("\nC. Poder:")
print(arredondar(poder), width = Inf)

message("\ndesc_01_limite_dose.R concluído.")
