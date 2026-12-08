# =============================================================================
# censo_27_descritivas_13a30.R
# Figuras descritivas do Censo, idades 13-30, a partir de tabelas já salvas
# =============================================================================
#
# O que faz
#   1. Prevalência de união por idade em 2000, 2010 e 2022, e variação.
#   2. Intensidade regional de 2000 contra a de 2010 (dispersão).
#   3. Variação da prevalência aos 13-18 por UF contra a intensidade de 2000.
#   Não lê microdados.
#
# Entradas  outputs/tab_ft21_prevalencia.csv (censo_21b), tab_pt25_int_2000_2010.csv
#           (censo_25), tab_desc_persistencia_uf.csv (censo_13),
#           tab_cu28_intensidade.csv (censo_28)
# Saídas    outputs/tab_census_uf_change.csv; fig_census_prevalence_age,
#           fig_census_intensity_2000_2010, fig_census_uf_change
# =============================================================================

source(here::here("scripts", "00_setup.R"))

ler_tabela <- function(arquivo) read_csv(file.path(OUT_DIR, arquivo), show_col_types = FALSE)

CORES_ANO <- c("2000" = "grey50", "2010" = "#f0622d", "2022" = "#2a78d6")
tema <- tema_artigo(legenda_embaixo = TRUE) +
  theme(axis.text = element_text(colour = "grey20"), plot.tag = element_text(face = "bold"))
salvar <- function(grafico, nome, largura = 16, altura = 8) {
  salvar_figura(grafico, nome, altura = altura, largura = largura, copiar_overleaf = FALSE)
}


# 1. Prevalência por idade e variação ----

prevalencia <- ler_tabela("tab_ft21_prevalencia.csv") |> select(idade, ano, total)

variacao <- prevalencia |>
  pivot_wider(names_from = ano, values_from = total, names_prefix = "a") |>
  transmute(idade,
            `2000-2010` = 100 * (a2010 / a2000 - 1),
            `2010-2022` = 100 * (a2022 / a2010 - 1)) |>
  pivot_longer(-idade, names_to = "periodo", values_to = "var")

# Faixas: 13-18 (expostas à lei em 2022) e 19 (exposição parcial)
faixas_exposicao <- list(
  annotate("rect", xmin = 12.5, xmax = 18.5, ymin = -Inf, ymax = Inf, fill = "grey93"),
  annotate("rect", xmin = 18.5, xmax = 19.5, ymin = -Inf, ymax = Inf, fill = "grey97")
)
eixo_idade <- scale_x_continuous(breaks = seq(13, 29, 2))

painel_a <- ggplot(prevalencia, aes(idade, total, colour = factor(ano), shape = factor(ano))) +
  faixas_exposicao +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1.2) +
  eixo_idade +
  scale_colour_manual(values = CORES_ANO) +
  labs(x = "Age in census year", y = "Share in a union (%)", tag = "(a)") +
  tema

painel_b <- ggplot(variacao, aes(idade, var, colour = periodo, shape = periodo)) +
  faixas_exposicao +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1.2) +
  eixo_idade +
  scale_colour_manual(values = c("2000-2010" = "grey50", "2010-2022" = "#2a78d6")) +
  labs(x = "Age in census year", y = "Change in prevalence (%)", tag = "(b)") +
  tema

salvar(painel_a + painel_b, "fig_census_prevalence_age")


# 2. Intensidade de 2000 contra a de 2010 ----

intensidades <- ler_tabela("tab_pt25_int_2000_2010.csv")
coluna_2000 <- grep("2000|_00$", names(intensidades), value = TRUE)[1]
coluna_2010 <- grep("2010|_10$", names(intensidades), value = TRUE)[1]
message(sprintf("%s contra %s | Pearson %.3f | Spearman %.3f | n = %d",
                coluna_2000, coluna_2010,
                cor(intensidades[[coluna_2000]], intensidades[[coluna_2010]], use = "complete.obs"),
                cor(intensidades[[coluna_2000]], intensidades[[coluna_2010]], use = "complete.obs",
                    method = "spearman"),
                sum(complete.cases(intensidades[, c(coluna_2000, coluna_2010)]))))

grafico_intensidade <- ggplot(intensidades, aes(.data[[coluna_2000]], .data[[coluna_2010]])) +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.3, colour = "grey60", linetype = "dashed") +
  geom_point(size = 0.7, alpha = 0.5, colour = "#2a78d6") +
  labs(x = "Intensity, 2000 Census", y = "Intensity, 2010 Census") +
  tema +
  theme(panel.grid.major.x = element_line(linewidth = 0.25, colour = "grey90"))
salvar(grafico_intensidade, "fig_census_intensity_2000_2010", largura = 10, altura = 9)


# 3. Variação por UF contra a intensidade ----

por_uf <- ler_tabela("tab_desc_persistencia_uf.csv") |>
  left_join(ler_tabela("tab_cu28_intensidade.csv") |> select(uf, int = int_B_z), by = "uf") |>
  mutate(
    var_00_10 = 100 * (prev_2010 / prev_2000 - 1),
    var_10_22 = 100 * (prev_2022 / prev_2010 - 1)
  ) |>
  select(uf, regiao, int, prev_2000, prev_2010, prev_2022, var_00_10, var_10_22) |>
  arrange(int)
write_csv(por_uf, file.path(OUT_DIR, "tab_census_uf_change.csv"))

message(sprintf("UFs com queda em 2010-2022: %d de %d | mediana %.1f%%",
                sum(por_uf$var_10_22 < 0), nrow(por_uf), median(por_uf$var_10_22)))
message(sprintf("Correlação com a intensidade: 2000-2010 %.2f | 2010-2022 %.2f | sem o DF, 2010-2022 %.2f",
                cor(por_uf$int, por_uf$var_00_10), cor(por_uf$int, por_uf$var_10_22),
                with(filter(por_uf, uf != "DF"), cor(int, var_10_22))))

por_uf_longo <- por_uf |>
  pivot_longer(c(var_00_10, var_10_22), names_to = "periodo", values_to = "var") |>
  mutate(periodo = if_else(periodo == "var_00_10", "2000–2010", "2010–2022"))

grafico_uf <- ggplot(por_uf_longo, aes(int, var)) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_text(aes(label = uf), size = 2.1, family = "serif", colour = "#2a78d6") +
  facet_wrap(~ periodo) +
  labs(x = "Intensity, 2000 Census (SD across states)", y = "Change in prevalence at ages 13–18 (%)") +
  tema +
  theme(panel.grid.major.x = element_line(linewidth = 0.25, colour = "grey90"))
salvar(grafico_uf, "fig_census_uf_change")

message("\ncenso_27_descritivas_13a30.R concluído.")
