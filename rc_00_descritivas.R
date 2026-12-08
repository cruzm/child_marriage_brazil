# =============================================================================
# rc_00_descritivas.R
# Descritivas do Registro Civil: casamentos por idade da noiva, 2003-2024
# =============================================================================
#
# O que faz (cada item é uma seção abaixo)
#   1. Contagens por idade da noiva e ano, participação no total e razões
#      entre idades vizinhas (15/16 e menos de 16 / 16-17).
#   2. Índice por idade (média 2010-2012 = 100) e variação por período.
#   3. Idade do noivo, região e UF.
#   4. Taxas por 100 mil mulheres da mesma idade (projeções IBGE 2024).
#   5. Municípios que registram casamentos abaixo de 16.
#   6. Mapas por UF.
#   7. Registro Civil contra Censo 2022 (mesmas coortes).
#   8. Sexo do cônjuge menor e idade das noivas menores de 18.
#   2019 mistura meses antes e depois da lei (12/03/2019) e fica marcado nas figuras.
#
# Entradas  data/cache/rc_raw_cache.rds; data/raw/ibge_populacao/
#           (projecoes_2024_tab1_idade_simples.xlsx, tabela9514.xlsx, pop_ibge.xlsx);
#           data/raw/geo/ufs_geobr_2020.rds
# Saídas    outputs/tab_rc00_*.csv; fig_rc_share, fig_rc_ratio, fig_rc_rates,
#           fig_rc_municipalities, fig_rc_map_uf, fig_rc_map_change
# Opções    RC00_OUT (pasta de saída)
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Parâmetros ----

PASTA_SAIDA <- Sys.getenv("RC00_OUT", OUT_DIR)

# Rótulo de idade da noiva no arquivo bruto e o rótulo usado nas tabelas.
# As idades de 30 anos ou mais viram "30+"; "Idade ignorada" vira "Ignored".
GRUPO_IDADE <- c(
  "Menos de 15 anos" = "Under 15", "15 anos" = "15", "16 anos" = "16", "17 anos" = "17",
  "18 anos" = "18", "19 anos" = "19", "20 a 24 anos" = "20-24", "25 a 29 anos" = "25-29"
)
ORDEM_IDADES <- c("Under 15", "15", "16", "17", "18", "19", "20-24", "25-29", "30+", "Ignored")
ABAIXO_DE_16 <- c("Under 15", "15")
MENORES_DE_18 <- c("Under 15", "15", "16", "17")

# Classifica anos nos três períodos usados nas comparações.
periodo_de <- function(ano) {
  case_when(
    ano %in% 2010:2012 ~ "p2010_2012",
    ano %in% 2016:2018 ~ "p2016_2018",
    ano %in% 2020:2024 ~ "p2020_2024"
  )
}

# Elementos comuns das figuras de série temporal
faixa_da_lei <- annotate("rect", xmin = 2019, xmax = 2020, ymin = -Inf, ymax = Inf, fill = "grey93")
COR <- "#2a78d6"


# Dados ----

registro <- readRDS(file.path(CACHE_DIR, "rc_raw_cache.rds")) |>
  mutate(
    ano = as.integer(ano),
    idade = case_when(
      idade_m %in% names(GRUPO_IDADE) ~ unname(GRUPO_IDADE[idade_m]),
      idade_m == "Idade ignorada" ~ "Ignored",
      TRUE ~ "30+"
    )
  )


# 1. Contagens por idade da noiva ----

contagens_longas <- registro |>
  group_by(ano, idade) |>
  summarise(n = sum(n_total_row, na.rm = TRUE), .groups = "drop")

contagens <- contagens_longas |>
  mutate(idade = factor(idade, ORDEM_IDADES)) |>
  arrange(idade) |>
  pivot_wider(names_from = idade, values_from = n) |>
  mutate(
    total          = rowSums(across(-ano)),
    under16        = `Under 15` + `15`,
    `16-17`        = `16` + `17`,
    `18-19`        = `18` + `19`,
    share_under16  = 100 * under16 / total,
    share_1617     = 100 * `16-17` / total,
    share_1819     = 100 * `18-19` / total,
    ratio_15_16    = `15` / `16`,
    ratio_u16_1617 = under16 / `16-17`
  )
write_csv(contagens, file.path(PASTA_SAIDA, "tab_rc00_contagens.csv"))

message("Contagens por idade da noiva:")
contagens |>
  select(ano, `Under 15`, `15`, under16, `16`, `17`, `18-19`, total,
         share_under16, ratio_15_16, ratio_u16_1617) |>
  mutate(across(starts_with(c("share", "ratio")), \(x) round(x, 3))) |>
  print(n = 30, width = Inf)


# 2. Índice por idade e variação por período ----

GRUPOS_INDICE <- c("Under 16", "16-17", "18-19", "20-24", "25-29", "All ages")

indice <- contagens |>
  transmute(ano, `Under 16` = under16, `16-17`, `18-19`, `20-24`, `25-29`, `All ages` = total) |>
  pivot_longer(-ano, names_to = "grupo", values_to = "n") |>
  group_by(grupo) |>
  mutate(indice = 100 * n / mean(n[ano %in% 2010:2012])) |>
  ungroup() |>
  mutate(grupo = factor(grupo, GRUPOS_INDICE))
write_csv(indice, file.path(PASTA_SAIDA, "tab_rc00_indice.csv"))

periodos <- indice |>
  mutate(periodo = periodo_de(ano)) |>
  filter(!is.na(periodo)) |>
  group_by(grupo, periodo) |>
  summarise(n = mean(n), .groups = "drop") |>
  pivot_wider(names_from = periodo, values_from = n) |>
  mutate(
    var_pre = 100 * (p2016_2018 / p2010_2012 - 1),
    var_pos = 100 * (p2020_2024 / p2016_2018 - 1)
  )
write_csv(periodos, file.path(PASTA_SAIDA, "tab_rc00_periodos.csv"))

message("\nMédia anual por período e variação (%):")
print(mutate(periodos, across(where(is.numeric), \(x) round(x, 1))), width = Inf)


# 3. Idade do noivo, região e UF ----

# Colunas de idade do noivo no arquivo bruto e a faixa usada na tabela.
FAIXA_NOIVO <- c(
  h_men15 = "Under 18", h_15 = "Under 18", h_16 = "Under 18", h_17 = "Under 18",
  h_18 = "18-19", h_19 = "18-19", h_20_24 = "20-24", h_25_29 = "25-29",
  h_30_34 = "30+", h_35_39 = "30+", h_40_44 = "30+", h_45_49 = "30+",
  h_50_54 = "30+", h_55_59 = "30+", h_60_64 = "30+", `h_65+` = "30+"
)

noivo <- registro |>
  filter(idade %in% MENORES_DE_18) |>
  mutate(
    noiva   = if_else(idade %in% ABAIXO_DE_16, "Under 16", "16-17"),
    periodo = case_when(ano %in% 2016:2018 ~ "2016-2018", ano %in% 2020:2024 ~ "2020-2024")
  ) |>
  filter(!is.na(periodo)) |>
  select(noiva, periodo, all_of(names(FAIXA_NOIVO))) |>
  pivot_longer(all_of(names(FAIXA_NOIVO)), names_to = "col", values_to = "n") |>
  mutate(noivo = unname(FAIXA_NOIVO[col])) |>
  group_by(noiva, periodo, noivo) |>
  summarise(n = sum(n, na.rm = TRUE), .groups = "drop") |>
  group_by(noiva, periodo) |>
  mutate(pct = 100 * n / sum(n)) |>
  ungroup()
write_csv(noivo, file.path(PASTA_SAIDA, "tab_rc00_noivo.csv"))

# Média anual de casamentos abaixo de 16 e totais, por região, antes e depois.
regiao <- registro |>
  filter(!is.na(regiao)) |>
  mutate(
    abaixo_16 = idade %in% ABAIXO_DE_16,
    periodo   = case_when(ano %in% 2016:2018 ~ "pre", ano %in% 2020:2024 ~ "pos")
  ) |>
  filter(!is.na(periodo)) |>
  group_by(regiao, periodo) |>
  summarise(
    under16 = sum(n_total_row[abaixo_16], na.rm = TRUE) / n_distinct(ano),
    total   = sum(n_total_row, na.rm = TRUE) / n_distinct(ano),
    .groups = "drop"
  ) |>
  pivot_wider(names_from = periodo, values_from = c(under16, total)) |>
  mutate(
    per1000_pre = 1000 * under16_pre / total_pre,
    per1000_pos = 1000 * under16_pos / total_pos,
    var_under16 = 100 * (under16_pos / under16_pre - 1),
    var_total   = 100 * (total_pos / total_pre - 1)
  )
write_csv(regiao, file.path(PASTA_SAIDA, "tab_rc00_regiao.csv"))

# Casamentos abaixo de 16 por UF e ano, de 2016 em diante.
por_uf <- registro |>
  filter(idade %in% ABAIXO_DE_16, ano >= 2016) |>
  group_by(uf, ano) |>
  summarise(n = sum(n_total_row, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = ano, values_from = n, values_fill = 0) |>
  mutate(
    pre_2016_2018 = `2016` + `2017` + `2018`,
    pos_2020_2024 = `2020` + `2021` + `2022` + `2023` + `2024`
  ) |>
  arrange(desc(pos_2020_2024))
write_csv(por_uf, file.path(PASTA_SAIDA, "tab_rc00_uf.csv"))


# Figuras: participação no total e razões entre idades ----

participacao <- contagens |>
  select(ano, `Under 16` = share_under16, `16-17` = share_1617, `18-19` = share_1819) |>
  pivot_longer(-ano, names_to = "grupo", values_to = "pct") |>
  mutate(grupo = factor(grupo, c("Under 16", "16-17", "18-19")))

grafico_participacao <- ggplot(participacao, aes(ano, pct)) +
  faixa_da_lei +
  geom_line(linewidth = 0.4, colour = COR) +
  geom_point(size = 1.1, colour = COR) +
  facet_wrap(~ grupo, scales = "free_y") +
  scale_x_continuous(breaks = seq(2004, 2024, 5)) +
  labs(x = "Year", y = "Share of all registered marriages (%)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_participacao, "fig_rc_share", altura = 8, pasta = PASTA_SAIDA)

razoes <- contagens |>
  select(ano, `15 / 16` = ratio_15_16, `Under 16 / 16-17` = ratio_u16_1617) |>
  pivot_longer(-ano, names_to = "razao", values_to = "valor")

grafico_razoes <- ggplot(razoes, aes(ano, valor)) +
  faixa_da_lei +
  geom_line(linewidth = 0.4, colour = COR) +
  geom_point(size = 1.1, colour = COR) +
  facet_wrap(~ razao, scales = "free_y") +
  scale_x_continuous(breaks = seq(2004, 2024, 5)) +
  labs(x = "Year", y = "Ratio of registered marriages") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_razoes, "fig_rc_ratio", altura = 8, pasta = PASTA_SAIDA)


# 4. Taxas por população ----
# Denominador: mulheres por idade simples, IBGE, Projeções da População,
# revisão 2024 (2000-2022 calibradas pelo Censo 2022; 2023 em diante,
# projeção). Baixado em 17/11/2026 de
# https://ftp.ibge.gov.br/Projecao_da_Populacao/Projecao_da_Populacao_2024/projecoes_2024_tab1_idade_simples.xlsx
#
# A série antiga do PIBIC (pop_ibge.xlsx, ambos os sexos) entra só como
# comparação: vezes a parcela feminina de cada idade no Censo 2022 (SIDRA 9514).

# Censo 2022, Brasil: população de 12 a 18 anos por sexo e parcela feminina.
sidra_9514 <- suppressMessages(readxl::read_excel(file.path(POP_DIR, "tabela9514.xlsx"), col_names = FALSE))
cabecalho <- unlist(sidra_9514[6, ])
linha_brasil <- unlist(sidra_9514[7, ])
stopifnot(length(cabecalho) == 26)  # colunas 3-26: 3 sexos x (Total + 12 a 18 anos)

censo22 <- tibble(
  sexo  = rep(c("total", "homens", "mulheres"), each = 8),
  idade = suppressWarnings(as.integer(sub(" anos", "", cabecalho[3:26]))),
  pop   = as.numeric(linha_brasil[3:26])
) |>
  filter(!is.na(idade)) |>
  pivot_wider(names_from = sexo, values_from = pop) |>
  mutate(parc_f = mulheres / total)

# Mulheres por idade simples e ano, Brasil, até 2024.
projecoes <- readxl::read_excel(ARQ_PROJECOES, skip = 5)
names(projecoes)[1:5] <- c("idade", "sexo", "cod", "sigla", "local")

mulheres_brasil <- projecoes |>
  filter(sigla == "BR", sexo == "Mulheres") |>
  mutate(idade = suppressWarnings(as.integer(idade))) |>
  filter(!is.na(idade)) |>
  select(idade, matches("^\\d{4}$")) |>
  pivot_longer(-idade, names_to = "ano", values_to = "pop") |>
  mutate(ano = as.integer(ano), pop = as.numeric(pop)) |>
  filter(ano <= 2024)
stopifnot(nrow(mulheres_brasil) > 0)

# Conferência: meninas de 13-15 na série antiga e na revisão 2024.
serie_antiga <- readxl::read_excel(file.path(POP_DIR, "pop_ibge.xlsx"), sheet = 1) |>
  rename(idade = 1) |>
  mutate(idade = suppressWarnings(as.integer(idade))) |>
  filter(idade %in% 13:15) |>
  pivot_longer(-idade, names_to = "ano", values_to = "pop") |>
  mutate(ano = as.integer(ano)) |>
  left_join(select(censo22, idade, parc_f), by = "idade") |>
  group_by(ano) |>
  summarise(antiga = sum(pop * parc_f), .groups = "drop")

comparacao_series <- mulheres_brasil |>
  filter(idade %in% 13:15) |>
  group_by(ano) |>
  summarise(rev2024 = sum(pop), .groups = "drop") |>
  inner_join(serie_antiga, by = "ano") |>
  mutate(dif_pct = 100 * (antiga / rev2024 - 1))
message("\nMeninas de 13-15: série antiga contra revisão 2024:")
print(filter(comparacao_series, ano %in% c(2003, 2010, 2018, 2022)))

# Soma as mulheres em grupos de idade compatíveis com os da noiva.
populacao_por_grupo <- function(com_25_29 = FALSE) {
  mulheres_brasil |>
    mutate(grupo = case_when(
      idade %in% 13:15 ~ "Under 16",
      idade %in% 16:17 ~ "16-17",
      idade %in% 18:19 ~ "18-19",
      idade %in% 20:24 ~ "20-24",
      com_25_29 & idade %in% 25:29 ~ "25-29"
    )) |>
    filter(!is.na(grupo)) |>
    group_by(ano, grupo) |>
    summarise(pop = sum(pop), .groups = "drop")
}

# Taxa anual por 100 mil e índice 2010-2012 = 100.
taxas <- contagens |>
  transmute(ano, `Under 16` = under16, `16-17`, `18-19`, `20-24`) |>
  pivot_longer(-ano, names_to = "grupo", values_to = "n") |>
  inner_join(populacao_por_grupo(), by = c("ano", "grupo")) |>
  mutate(
    por100mil = 1e5 * n / pop,
    grupo = factor(grupo, c("Under 16", "16-17", "18-19", "20-24"))
  ) |>
  group_by(grupo) |>
  mutate(indice = 100 * por100mil / mean(por100mil[ano %in% 2010:2012])) |>
  ungroup()
write_csv(taxas, file.path(PASTA_SAIDA, "tab_rc00_taxas.csv"))

# Taxa por período (com 25-29 como referência mais velha).
periodos_taxa <- contagens |>
  transmute(ano, `Under 16` = under16, `16-17`, `18-19`, `20-24`, `25-29`) |>
  pivot_longer(-ano, names_to = "grupo", values_to = "n") |>
  inner_join(populacao_por_grupo(com_25_29 = TRUE), by = c("ano", "grupo")) |>
  mutate(periodo = periodo_de(ano)) |>
  filter(!is.na(periodo)) |>
  group_by(grupo, periodo) |>
  summarise(taxa = 1e5 * sum(n) / sum(pop), .groups = "drop") |>
  pivot_wider(names_from = periodo, values_from = taxa) |>
  mutate(
    var_pre = 100 * (p2016_2018 / p2010_2012 - 1),
    var_pos = 100 * (p2020_2024 / p2016_2018 - 1),
    grupo = factor(grupo, c("Under 16", "16-17", "18-19", "20-24", "25-29"))
  ) |>
  arrange(grupo)
write_csv(periodos_taxa, file.path(PASTA_SAIDA, "tab_rc00_periodos_taxa.csv"))

message("\nTaxa por 100 mil mulheres, média por período, e variação (%):")
print(mutate(periodos_taxa, across(where(is.numeric), \(x) round(x, 1))), width = Inf)

grafico_taxas <- ggplot(taxas, aes(ano, indice, colour = grupo)) +
  faixa_da_lei +
  geom_hline(yintercept = 100, linewidth = 0.3, colour = "grey40") +
  geom_line(linewidth = 0.5) +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  scale_colour_manual(values = c("Under 16" = "#c0392b", "16-17" = "#eb6834",
                                 "18-19" = "#2a78d6", "20-24" = "#7a7a7a")) +
  labs(x = "Year", y = "Rate per population\n(index, 2010-2012 = 100)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_taxas, "fig_rc_rates", altura = 8, pasta = PASTA_SAIDA)


# 5. Municípios que registram casamentos abaixo de 16 ----

por_municipio <- registro |>
  group_by(nome_mun, uf, ano) |>
  summarise(
    n_u16 = sum(n_total_row[idade %in% ABAIXO_DE_16], na.rm = TRUE),
    n_tot = sum(n_total_row, na.rm = TRUE),
    .groups = "drop"
  )

municipios_por_ano <- por_municipio |>
  group_by(ano) |>
  summarise(
    mun_com_casamento = sum(n_tot > 0),
    mun_com_u16       = sum(n_u16 > 0),
    u16               = sum(n_u16),
    u16_top10         = sum(sort(n_u16, decreasing = TRUE)[1:10]),
    .groups = "drop"
  ) |>
  mutate(
    pct_mun   = 100 * mun_com_u16 / mun_com_casamento,
    pct_top10 = 100 * u16_top10 / u16
  )
write_csv(municipios_por_ano, file.path(PASTA_SAIDA, "tab_rc00_municipios.csv"))

maiores_depois_da_lei <- por_municipio |>
  filter(ano >= 2020) |>
  group_by(nome_mun, uf) |>
  summarise(u16 = sum(n_u16), .groups = "drop") |>
  arrange(desc(u16)) |>
  mutate(pct = 100 * u16 / sum(u16), pct_acum = cumsum(pct))
write_csv(maiores_depois_da_lei, file.path(PASTA_SAIDA, "tab_rc00_municipios_top_pos.csv"))

message("\nMunicípios com mais casamentos abaixo de 16, 2020-2024:")
print(head(maiores_depois_da_lei, 15))

grafico_municipios <- ggplot(municipios_por_ano, aes(ano, mun_com_u16)) +
  faixa_da_lei +
  geom_line(linewidth = 0.4, colour = COR) +
  geom_point(size = 1.2, colour = COR) +
  scale_x_continuous(breaks = seq(2003, 2024, 3)) +
  labs(x = "Year", y = "Municipalities with at least one\nmarriage of a bride below 16") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico_municipios, "fig_rc_municipalities", altura = 7, pasta = PASTA_SAIDA)


# 6. Mapas por UF ----

# Posição de cada UF numa grade que lembra o mapa do Brasil.
GRADE_UF <- tribble(
  ~uf, ~lin, ~col,
  "RR", 1, 2, "AP", 1, 4,
  "AM", 2, 2, "PA", 2, 3, "MA", 2, 4, "CE", 2, 5, "RN", 2, 6,
  "AC", 3, 1, "RO", 3, 2, "TO", 3, 3, "PI", 3, 4, "PE", 3, 5, "PB", 3, 6,
  "MT", 4, 2, "GO", 4, 3, "BA", 4, 4, "SE", 4, 5, "AL", 4, 6,
  "MS", 5, 2, "DF", 5, 3, "MG", 5, 4, "ES", 5, 5,
  "PR", 6, 2, "SP", 6, 3, "RJ", 6, 4,
  "SC", 7, 2, "RS", 8, 2
)

# Noivas abaixo de 16 por 1.000 casamentos, por UF e período.
uf_por_mil <- registro |>
  mutate(periodo = case_when(ano %in% 2016:2018 ~ "2016-2018", ano %in% 2020:2024 ~ "2020-2024")) |>
  filter(!is.na(periodo)) |>
  group_by(uf, periodo) |>
  summarise(
    u16 = sum(n_total_row[idade %in% ABAIXO_DE_16], na.rm = TRUE),
    tot = sum(n_total_row, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(por1000 = 1000 * u16 / tot) |>
  inner_join(GRADE_UF, by = "uf")
write_csv(uf_por_mil, file.path(PASTA_SAIDA, "tab_rc00_uf_taxa.csv"))

grafico_grade <- ggplot(uf_por_mil, aes(col, -lin, fill = por1000)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%s\n%.2f", uf, por1000)),
            size = 2.3, family = "serif", lineheight = 0.9,
            colour = if_else(uf_por_mil$por1000 > 1.2, "white", "grey15")) +
  facet_wrap(~ periodo) +
  coord_equal() +
  scale_fill_gradient(low = "#f2f2f2", high = "#c0392b", name = "Brides below 16 per 1,000 marriages") +
  theme_void(base_family = "serif", base_size = 9) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold", hjust = 0.05),
        legend.title = element_text(size = 8))
salvar_figura(grafico_grade, "fig_rc_map_uf", altura = 9, pasta = PASTA_SAIDA)

# Variação por UF dos casamentos abaixo de 16 por 100 mil meninas de 13-15,
# média anual em cada período. Antes da lei: 2003-2005 para 2016-2018.
# Depois: 2016-2018 para 2020-2024.
meninas_13_15_uf <- projecoes |>
  filter(sexo == "Mulheres", sigla %in% GRADE_UF$uf) |>
  mutate(idade = suppressWarnings(as.integer(idade))) |>
  filter(idade %in% 13:15) |>
  select(uf = sigla, matches("^\\d{4}$")) |>
  pivot_longer(-uf, names_to = "ano", values_to = "pop") |>
  mutate(ano = as.integer(ano), pop = as.numeric(pop)) |>
  group_by(uf, ano) |>
  summarise(pop = sum(pop), .groups = "drop")

variacao_uf <- registro |>
  filter(idade %in% ABAIXO_DE_16) |>
  group_by(uf, ano) |>
  summarise(u16 = sum(n_total_row, na.rm = TRUE), .groups = "drop") |>
  right_join(filter(meninas_13_15_uf, ano <= 2024), by = c("uf", "ano")) |>
  mutate(
    u16 = coalesce(u16, 0),
    periodo = case_when(ano %in% 2003:2005 ~ "p0", ano %in% 2016:2018 ~ "p1", ano %in% 2020:2024 ~ "p2")
  ) |>
  filter(!is.na(periodo)) |>
  group_by(uf, periodo) |>
  summarise(n = sum(u16), taxa = 1e5 * sum(u16) / sum(pop), .groups = "drop") |>
  pivot_wider(names_from = periodo, values_from = c(n, taxa)) |>
  mutate(
    var_antes  = 100 * (taxa_p1 / taxa_p0 - 1),
    var_depois = 100 * (taxa_p2 / taxa_p1 - 1)
  ) |>
  inner_join(GRADE_UF, by = "uf") |>
  arrange(var_depois)
write_csv(variacao_uf, file.path(PASTA_SAIDA, "tab_rc00_uf_variacao.csv"))

# Mapa geográfico da variação. UF com menos de 20 casamentos no período de
# base leva asterisco (variação ruidosa). Estados pequenos têm o rótulo fora
# do mapa, ligado por uma linha.
arquivo_geo <- here::here("data", "raw", "geo", "ufs_geobr_2020.rds")
if (!file.exists(arquivo_geo)) {
  saveRDS(geobr::read_state(year = 2020, simplified = TRUE, showProgress = FALSE), arquivo_geo)
}
contornos_uf <- readRDS(arquivo_geo) |> select(uf = abbrev_state, geometry)

variacao_longa <- bind_rows(
  transmute(variacao_uf, uf, var = var_antes, base = n_p0,
            painel = "(a) Before the law: 2003-2005 to 2016-2018"),
  transmute(variacao_uf, uf, var = var_depois, base = n_p1,
            painel = "(b) After the law: 2016-2018 to 2020-2024")
) |>
  mutate(rotulo = sprintf("%s%s\n%+.0f%%", uf, if_else(base < 20, "*", ""), var))

mapa_variacao <- contornos_uf |>
  inner_join(variacao_longa, by = "uf", relationship = "one-to-many") |>
  sf::st_as_sf()

centros <- suppressWarnings(sf::st_point_on_surface(mapa_variacao))
centros <- cbind(sf::st_drop_geometry(centros), sf::st_coordinates(centros))

ROTULO_FORA <- tribble(
  ~uf, ~lx, ~ly,
  "RN", -31.0, -3.6, "PB", -31.0, -6.2, "PE", -31.0, -8.8, "AL", -31.0, -11.4,
  "SE", -31.0, -14.0, "ES", -35.5, -20.5, "RJ", -38.5, -25.0, "DF", -43.5, -11.6
)
rotulos_dentro <- filter(centros, !uf %in% ROTULO_FORA$uf)
rotulos_fora <- centros |>
  inner_join(ROTULO_FORA, by = "uf") |>
  mutate(rotulo = sub("\n", " ", rotulo))

grafico_mapa <- ggplot(mapa_variacao) +
  geom_sf(aes(fill = pmax(pmin(var, 50), -100)), colour = "white", linewidth = 0.25) +
  geom_text(data = rotulos_dentro,
            aes(X, Y, label = rotulo, colour = if_else(var < -70, "dark", "light")),
            size = 1.8, family = "serif", lineheight = 0.85, show.legend = FALSE) +
  geom_segment(data = rotulos_fora, aes(x = X, y = Y, xend = lx - 0.3, yend = ly),
               linewidth = 0.2, colour = "grey40") +
  geom_text(data = rotulos_fora, aes(lx, ly, label = rotulo),
            hjust = 0, size = 1.8, family = "serif", colour = "grey15") +
  scale_colour_manual(values = c(dark = "white", light = "grey15")) +
  coord_sf(xlim = c(-75.5, -25), expand = FALSE, clip = "off") +
  facet_wrap(~ painel) +
  scale_fill_gradient2(low = "#2a78d6", mid = "#f2f2f2", high = "#c0392b",
                       midpoint = 0, limits = c(-100, 50),
                       name = "Change in marriages below 16 per 100,000 girls aged 13-15 (%)") +
  theme_void(base_family = "serif", base_size = 9) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold", hjust = 0.05),
        legend.title = element_text(size = 8), legend.key.width = unit(1.2, "cm")) +
  guides(fill = guide_colourbar(title.position = "top", title.hjust = 0.5))
salvar_figura(grafico_mapa, "fig_rc_map_change", altura = 10, pasta = PASTA_SAIDA)


# 7. Registro Civil contra Censo 2022 ----
# Meninas por idade: SIDRA 9514 (universo). Prevalência de união e de
# casamento civil aos 15-17 no Censo 2022 (amostra, em %), da tabela do Censo.
#
# Estoque do Registro Civil comparável ao do Censo: meninas com idade a em
# 2022 que casaram no civil na idade j <= a, no ano 2022 - (a - j).
# "Under 15" entra como 14. Ignora a data de referência do Censo (31/07/2022),
# dissolução, migração e mortalidade.

prevalencia_censo22 <- tibble(
  idade = 15:17,
  uniao = c(3.229, 6.493, 10.820),
  civil = c(0.0720, 0.3103, 0.8657)
)

registrados_2022 <- contagens |>
  filter(ano == 2022) |>
  select(`15`, `16`, `17`) |>
  pivot_longer(everything(), names_to = "idade", values_to = "rc") |>
  mutate(idade = as.integer(idade))

registrados_por_idade <- contagens |>
  select(ano, `14` = `Under 15`, `15`, `16`, `17`) |>
  pivot_longer(-ano, names_to = "j", values_to = "n") |>
  mutate(j = as.integer(j))

estoque_registrado <- map(15:17, function(a) {
  registrados_por_idade |>
    filter(j <= a, ano == 2022 - (a - j)) |>
    summarise(idade = a, rc_estoque = sum(n),
              detalhe = paste0(j, "@", ano, "=", n, collapse = "; "))
}) |>
  list_rbind()

registro_vs_censo <- censo22 |>
  select(idade, meninas = mulheres) |>
  inner_join(prevalencia_censo22, by = "idade") |>
  inner_join(registrados_2022, by = "idade") |>
  mutate(
    n_uniao        = meninas * uniao / 100,
    n_civil        = meninas * civil / 100,
    rc_por1000     = 1000 * rc / meninas,
    rc_sobre_civil = rc / n_civil
  ) |>
  inner_join(estoque_registrado, by = "idade") |>
  mutate(
    rc_estoque_pct = 100 * rc_estoque / meninas,
    razao_rc_censo = rc_estoque / n_civil
  )
write_csv(registro_vs_censo, file.path(PASTA_SAIDA, "tab_rc00_censo22.csv"))

message("\nRegistro Civil 2022 contra Censo 2022:")
print(registro_vs_censo, width = Inf)


# 8. Sexo do cônjuge menor e idade das noivas menores ----
# Noivas menores: linhas com idade da noiva abaixo de 18. Noivos menores:
# colunas h_men15 a h_17.

conjuge_menor <- registro |>
  group_by(ano) |>
  summarise(
    noivas_u18 = sum(n_total_row[idade %in% MENORES_DE_18], na.rm = TRUE),
    noivos_u18 = sum(h_men15, h_15, h_16, h_17, na.rm = TRUE),
    noivas_u16 = sum(n_total_row[idade %in% ABAIXO_DE_16], na.rm = TRUE),
    noivos_u16 = sum(h_men15, h_15, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    pct_meninas_u18 = 100 * noivas_u18 / (noivas_u18 + noivos_u18),
    pct_meninas_u16 = 100 * noivas_u16 / (noivas_u16 + noivos_u16)
  )
write_csv(conjuge_menor, file.path(PASTA_SAIDA, "tab_rc00_sexo.csv"))

idade_noivas_menores <- contagens_longas |>
  filter(idade %in% MENORES_DE_18) |>
  mutate(periodo = case_when(
    ano %in% 2010:2012 ~ "2010-2012",
    ano %in% 2016:2018 ~ "2016-2018",
    ano %in% 2020:2024 ~ "2020-2024"
  )) |>
  filter(!is.na(periodo)) |>
  group_by(periodo, idade) |>
  summarise(n = sum(n), .groups = "drop") |>
  group_by(periodo) |>
  mutate(pct = 100 * n / sum(n)) |>
  ungroup()
write_csv(idade_noivas_menores, file.path(PASTA_SAIDA, "tab_rc00_dist_menor.csv"))

message("\nrc_00_descritivas.R concluído.")
