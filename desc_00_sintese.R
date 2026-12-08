# =============================================================================
# desc_00_sintese.R
# Figura-síntese: casamento formal e união por fonte, meninas de 15 e 16-17 anos
# =============================================================================
#
# O que faz
#   Põe na mesma escala (índice, 2010 = 100; PNADC, 2012 = 100) três séries:
#   - Registro Civil: casamentos registrados por menina da mesma idade (fluxo
#     anual), com a população feminina das projeções IBGE 2024.
#   - Censo: prevalência de casamento formal e de união consensual em 2000,
#     2010 e 2022 (estoque), da tabela do relatório do Censo.
#   - PNADC: prevalência de qualquer união, medida completa (cônjuge, genro ou
#     nora, ou responsável com cônjuge), 2012-2025. Não separa formal de informal.
#
# Entradas  data/cache/rc_raw_cache.rds; projeções IBGE 2024;
#           outputs/tab_pn01_prevalencia.csv (pnadc_01_coorte_ano)
# Saídas    outputs/tab_desc00_sintese.csv; fig_synthesis_index.{pdf,png}
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Dados ----

# Censo: prevalência (%) por idade, tipo de união e ano (tabela
# tab:census-type-prevalence do relatório).
censo <- tribble(
  ~idade, ~ano, ~formal, ~consensual,
  15, 2000, 0.55, 4.52,
  15, 2010, 0.24, 4.88,
  15, 2022, 0.11, 3.12,
  16, 2000, 1.98, 7.46,
  16, 2010, 0.95, 8.41,
  16, 2022, 0.38, 6.11,
  17, 2000, 4.39, 10.71,
  17, 2010, 2.25, 12.09,
  17, 2022, 0.98, 9.84
)

# Mulheres de 15 a 17 anos por ano, Brasil.
projecoes <- readxl::read_excel(ARQ_PROJECOES, skip = 5)
names(projecoes)[1:5] <- c("idade", "sexo", "cod", "sigla", "local")
mulheres <- projecoes |>
  filter(sigla == "BR", sexo == "Mulheres") |>
  mutate(idade = suppressWarnings(as.integer(idade))) |>
  filter(idade %in% 15:17) |>
  select(idade, matches("^\\d{4}$")) |>
  pivot_longer(-idade, names_to = "ano", values_to = "pop") |>
  mutate(ano = as.integer(ano), pop = as.numeric(pop))

# Casamentos registrados por idade simples da noiva.
registro <- readRDS(file.path(CACHE_DIR, "rc_raw_cache.rds")) |>
  mutate(ano = as.integer(ano)) |>
  filter(idade_m %in% c("15 anos", "16 anos", "17 anos")) |>
  mutate(idade = as.integer(sub(" anos", "", idade_m))) |>
  group_by(ano, idade) |>
  summarise(n = sum(n_total_row, na.rm = TRUE), .groups = "drop") |>
  inner_join(mulheres, by = c("ano", "idade"))

pnadc <- read_csv(file.path(OUT_DIR, "tab_pn01_prevalencia.csv"), show_col_types = FALSE) |>
  filter(idade %in% 15:17)


# Séries e índices ----

grupo_de <- function(idade) if_else(idade == 15, "Age 15", "Ages 16-17")

serie_registro <- registro |>
  mutate(grupo = grupo_de(idade)) |>
  group_by(grupo, ano) |>
  summarise(valor = 1000 * sum(n) / sum(pop), .groups = "drop") |>
  mutate(serie = "Registered marriages per girl (Civil Registry)")

serie_censo <- censo |>
  mutate(grupo = grupo_de(idade)) |>
  group_by(grupo, ano) |>
  summarise(formal = mean(formal), consensual = mean(consensual), .groups = "drop") |>
  pivot_longer(c(formal, consensual), names_to = "tipo", values_to = "valor") |>
  mutate(serie = if_else(tipo == "formal", "Formal marriage (Census)", "Consensual union (Census)")) |>
  select(-tipo)

serie_pnadc <- pnadc |>
  mutate(grupo = grupo_de(idade)) |>
  group_by(grupo, ano) |>
  summarise(valor = sum(completa * n) / sum(n), .groups = "drop") |>
  mutate(serie = "Any union (PNADC)")

# Índice: 2010 = 100, exceto a PNADC, que começa em 2012.
sintese <- bind_rows(serie_registro, serie_censo, serie_pnadc) |>
  group_by(grupo, serie) |>
  mutate(
    base   = if (first(serie) == "Any union (PNADC)") valor[ano == 2012] else valor[ano == 2010],
    indice = 100 * valor / base
  ) |>
  ungroup()
write_csv(sintese, file.path(OUT_DIR, "tab_desc00_sintese.csv"))

message("Índice por série, anos selecionados:")
sintese |>
  filter(ano %in% c(2000, 2003, 2010, 2012, 2018, 2022, 2024)) |>
  select(grupo, serie, ano, indice) |>
  mutate(indice = round(indice)) |>
  pivot_wider(names_from = ano, values_from = indice) |>
  arrange(grupo, serie) |>
  print(width = Inf)


# Figura ----
# Séries anuais em linha contínua; o Censo, com três pontos, em pontos ligados
# por linha tracejada.

CORES <- c(
  "Registered marriages per girl (Civil Registry)" = "#c0392b",
  "Formal marriage (Census)"                       = "#eb6834",
  "Consensual union (Census)"                      = "#2a78d6",
  "Any union (PNADC)"                              = "#7a7a7a"
)
series_anuais <- filter(sintese, serie %in% c("Registered marriages per girl (Civil Registry)", "Any union (PNADC)"))
series_censo  <- filter(sintese, grepl("Census", serie))

grafico <- ggplot(sintese, aes(ano, indice, colour = serie)) +
  annotate("rect", xmin = 2019, xmax = 2020, ymin = -Inf, ymax = Inf, fill = "grey93") +
  geom_hline(yintercept = 100, linewidth = 0.3, colour = "grey40") +
  geom_line(data = series_anuais, linewidth = 0.5) +
  geom_line(data = series_censo, linewidth = 0.4, linetype = "dashed") +
  geom_point(data = series_censo, size = 2) +
  facet_wrap(~ grupo) +
  scale_y_log10(breaks = c(12.5, 25, 50, 100, 200, 400),
                labels = c("12.5", "25", "50", "100", "200", "400")) +
  scale_x_continuous(breaks = seq(2000, 2025, 5)) +
  scale_colour_manual(values = CORES, breaks = names(CORES)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(x = "Year", y = "Index, 2010 = 100 (log scale)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico, "fig_synthesis_index", altura = 9)

message("\ndesc_00_sintese.R concluído.")
