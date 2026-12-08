# =============================================================================
# censo_18_descritivas_idade.R
# Prevalência de união por idade (13-22) e intensidade pré-lei, 2010 e 2022
# =============================================================================
#
# Perguntas
#   A. Como a prevalência mudou em cada idade, de 2010 para 2022?
#   B. O padrão muda com a intensidade pré-lei (terços do Censo 2000 e do
#      Registro Civil)?
#   C. Tripla diferença bruta por grupo de idade.
#
# Só meninas, ponderado, sem erro-padrão. Terços como no censo_13. A variação
# em % aos 13 anos é instável (poucos casos).
#
# Entradas  painel 13-22 (censo_07 com CENSO07_IDADE_MAX=22)
# Saídas    outputs/tab_desc18_*.csv; fig_census_age_*
# Opções    CENSO18_PAINEL, CENSO18_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))

PAINEL_13A22 <- Sys.getenv("CENSO18_PAINEL",
                           file.path(CACHE_DIR, "censo_ddd_painel_individual_13a22.rds"))
OUT_18       <- Sys.getenv("CENSO18_OUT", OUT_DIR)

if (!file.exists(PAINEL_13A22))
  stop("Painel 13-22 não encontrado: ", PAINEL_13A22,
       "\nRode censo_07_ddd_prep.R com IDADE_MIN = 13L e IDADE_MAX = 22L.")

painel <- as_tibble(readRDS(PAINEL_13A22))

colunas_necessarias <- c("cod_mun", "uf", "ano", "peso", "idade", "feminino",
                         "em_uniao", "em_uniao_formal", "em_uniao_informal",
                         "exposicao_lei", "intensidade_rc", "intensidade_censo2000")
faltando <- setdiff(colunas_necessarias, names(painel))
if (length(faltando) > 0)
  stop("Painel sem as colunas: ", paste(faltando, collapse = ", "),
       ". Rode censo_07_ddd_prep.R novamente.")
stopifnot(min(painel$idade) == 13L, max(painel$idade) == 22L)

meninas <- painel |> filter(feminino == 1L)
message(sprintf("Meninas 13-22: %d linhas | %d municípios | anos: %s",
                nrow(meninas), n_distinct(meninas$cod_mun),
                paste(sort(unique(meninas$ano)), collapse = ", ")))

grupo_idade <- function(idade) {
  factor(case_when(idade <= 15L ~ "13-15", idade <= 18L ~ "16-18",
                   idade == 19L ~ "19",    TRUE ~ "20-22"),
         levels = c("13-15", "16-18", "19", "20-22"))
}

# Terços de intensidade (mesma regra do censo_13) ----

faixas_ponderadas <- function(x, w, n = 3, rotulos = NULL) {
  out <- rep(NA_integer_, length(x))
  ok  <- !is.na(x) & !is.na(w) & w > 0
  ord <- order(x[ok])
  cw  <- cumsum(w[ok][ord]) / sum(w[ok])
  f   <- pmin(n, pmax(1L, as.integer(ceiling(cw * n - 1e-9))))
  tmp <- integer(sum(ok))
  tmp[ord] <- f
  out[ok] <- tmp
  if (is.null(rotulos)) out else factor(out, levels = seq_len(n), labels = rotulos)
}

ROT3 <- c("Low", "Medium", "High")

base_pop <- meninas |> filter(idade <= 18L)
pop_mun  <- base_pop |> group_by(cod_mun) |> summarise(pop = sum(peso), .groups = "drop")
pop_uf   <- base_pop |> group_by(uf)      |> summarise(pop = sum(peso), .groups = "drop")

int_mun <- painel |>
  distinct(cod_mun, intensidade_censo2000) |>
  left_join(pop_mun, by = "cod_mun") |>
  mutate(faixa_c2000 = faixas_ponderadas(intensidade_censo2000, pop, 3, ROT3))

int_uf <- painel |>
  distinct(uf, intensidade_rc) |>
  left_join(pop_uf, by = "uf") |>
  mutate(faixa_rc = faixas_ponderadas(intensidade_rc, pop, 3, ROT3))

meninas <- meninas |>
  left_join(int_mun |> select(cod_mun, faixa_c2000), by = "cod_mun") |>
  left_join(int_uf  |> select(uf, faixa_rc),         by = "uf") |>
  mutate(grupo = grupo_idade(idade))

FONTES <- c(faixa_c2000 = "Census 2000 intensity", faixa_rc = "Civil Registry intensity")

meninas_long <- bind_rows(lapply(names(FONTES), function(col) {
  meninas |>
    filter(!is.na(.data[[col]])) |>
    mutate(fonte = FONTES[[col]], faixa = .data[[col]])
})) |>
  mutate(fonte = factor(fonte, levels = unname(FONTES)))

# (A) prevalência por idade e ano ----

mudanca_wide <- function(d, ...) {
  d |>
    pivot_wider(id_cols = c(...), names_from = ano,
                values_from = c(n_obs, prev, prev_formal, prev_informal)) |>
    mutate(dif_pp     = prev_2022 - prev_2010,
           var_pct    = 100 * (prev_2022 / prev_2010 - 1),
           log_razao  = log(prev_2022 / prev_2010))
}

resumo_prev <- function(d, ...) {
  d |>
    group_by(..., ano) |>
    summarise(n_obs         = n(),
              prev          = weighted.mean(em_uniao, peso) * 100,
              prev_formal   = weighted.mean(em_uniao_formal, peso) * 100,
              prev_informal = weighted.mean(em_uniao_informal, peso) * 100,
              .groups = "drop")
}

tab_idade <- meninas |>
  resumo_prev(idade) |>
  mudanca_wide(idade) |>
  left_join(distinct(meninas, idade, exposicao_lei), by = "idade") |>
  mutate(grupo = grupo_idade(idade)) |>
  relocate(idade, grupo, exposicao_lei)

message("\n== Prevalência de união por idade, 2010 e 2022 (meninas) ==\n")
print(tab_idade |> select(idade, exposicao_lei, prev_2010, prev_2022, dif_pp, var_pct), n = 20)
write.csv(tab_idade, file.path(OUT_18, "tab_desc18_prev_idade_ano.csv"), row.names = FALSE)

# (B) prevalência por idade, ano e terço de intensidade ----

tab_int <- meninas_long |>
  resumo_prev(fonte, faixa, idade) |>
  mudanca_wide(fonte, faixa, idade) |>
  arrange(fonte, faixa, idade)

write.csv(tab_int, file.path(OUT_18, "tab_desc18_prev_idade_intensidade.csv"), row.names = FALSE)

# (C) tripla diferença bruta por grupo de idade ----
# dd_pp  = (2022 - 2010) do grupo - (2022 - 2010) de 20-22, em pontos
# dd_log = idem em log da razão (≈ variação proporcional relativa)
# ddd_*  = dd do terço Alto - dd do terço Baixo (versão bruta do coeficiente
#          de interesse; o sinal esperado sob a hipótese da lei é negativo)

tab_grupo <- meninas_long |>
  resumo_prev(fonte, faixa, grupo) |>
  mudanca_wide(fonte, faixa, grupo) |>
  group_by(fonte, faixa) |>
  mutate(dd_pp  = dif_pp    - dif_pp[grupo == "20-22"],
         dd_log = log_razao - log_razao[grupo == "20-22"]) |>
  ungroup()

tab_ddd <- tab_grupo |>
  select(fonte, faixa, grupo, prev_2010, prev_2022, dif_pp, var_pct, dd_pp, dd_log) |>
  group_by(fonte, grupo) |>
  mutate(ddd_pp_alto_menos_baixo  = dd_pp[faixa == "High"]  - dd_pp[faixa == "Low"],
         ddd_log_alto_menos_baixo = dd_log[faixa == "High"] - dd_log[faixa == "Low"]) |>
  ungroup() |>
  arrange(fonte, grupo, faixa)

message("\n== Tripla diferença bruta (grupo vs 20-22, terço Alto - Baixo) ==\n")
print(tab_ddd |> distinct(fonte, grupo, ddd_pp_alto_menos_baixo, ddd_log_alto_menos_baixo))
write.csv(tab_ddd, file.path(OUT_18, "tab_desc18_ddd_bruto.csv"), row.names = FALSE)

# Figuras ----
# Sem título (a legenda vai no \caption do LaTeX), fonte serifada, rótulos em
# inglês, largura de 16 cm, PDF vetorial + PNG 300 dpi.
# Cores: anos = azul (2022) e laranja (2010) da paleta categórica validada,
# com linha contínua/tracejada para leitura em preto e branco; terços =
# rampa ordinal de um só azul (claro -> escuro), com formas de ponto diferentes.

theme_sci <- theme_classic(base_size = 9, base_family = "serif") +
  theme(
    axis.line          = element_line(linewidth = 0.3, colour = "grey20"),
    axis.ticks         = element_line(linewidth = 0.3, colour = "grey20"),
    axis.text          = element_text(colour = "grey20"),
    panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey90"),
    strip.background   = element_blank(),
    strip.text         = element_text(face = "bold", hjust = 0),
    legend.position    = "bottom",
    legend.title       = element_blank(),
    legend.key.width   = unit(1.6, "lines"),
    legend.margin      = margin(0, 0, 0, 0),
    plot.tag           = element_text(face = "bold", size = 10)
  )

CORES_ANO    <- c("2010" = "#eb6834", "2022" = "#2a78d6")
LINHAS_ANO   <- c("2010" = "dashed",  "2022" = "solid")
CORES_FAIXA  <- c("Low" = "#86b6ef", "Medium" = "#2a78d6", "High" = "#104281")
FORMAS_FAIXA <- c("Low" = 16, "Medium" = 17, "High" = 15)
EIXO_IDADE   <- scale_x_continuous(breaks = 13:22, expand = expansion(add = 0.3))

# Faixas de exposição em 2022: 13-18 expostas, 19 dividida, 20-22 não expostas.
camadas_exposicao <- list(
  annotate("rect", xmin = 12.5, xmax = 18.5, ymin = -Inf, ymax = Inf, fill = "grey93"),
  annotate("rect", xmin = 18.5, xmax = 19.5, ymin = -Inf, ymax = Inf, fill = "grey97")
)

salvar_fig <- function(p, nome, largura = 16, altura = 9) {
  ggsave(file.path(OUT_18, paste0(nome, ".pdf")), p, width = largura, height = altura,
         units = "cm", device = cairo_pdf)
  ggsave(file.path(OUT_18, paste0(nome, ".png")), p, width = largura, height = altura,
         units = "cm", dpi = 300, bg = "white")
  message("Figura salva: ", nome, " (.pdf e .png)")
}

# --- (A) Perfil por idade: nível e variação proporcional ---------------------

dados_nivel <- tab_idade |>
  select(idade, prev_2010, prev_2022) |>
  pivot_longer(-idade, names_to = "ano", values_to = "prev", names_prefix = "prev_")

fig_a1 <- ggplot(dados_nivel, aes(idade, prev, colour = ano, linetype = ano)) +
  camadas_exposicao +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.4) +
  EIXO_IDADE +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  scale_colour_manual(values = CORES_ANO) +
  scale_linetype_manual(values = LINHAS_ANO) +
  labs(x = "Age (years)", y = "Share in a union (%)") +
  theme_sci

fig_a2 <- ggplot(tab_idade, aes(idade, var_pct)) +
  camadas_exposicao +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
  geom_line(linewidth = 0.6, colour = "grey20") +
  geom_point(size = 1.4, colour = "grey20") +
  EIXO_IDADE +
  labs(x = "Age (years)", y = "Change 2010–2022 (%)") +
  theme_sci

fig_age_profile <- (fig_a1 | fig_a2) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")

salvar_fig(fig_age_profile, "fig_census_age_profile", altura = 8)

# --- (B) Variação 2010-2022 por idade e terço de intensidade -----------------

grafico_mudanca <- function(var, rotulo_y) {
  ggplot(tab_int, aes(idade, .data[[var]], colour = faixa, shape = faixa, group = faixa)) +
    camadas_exposicao +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
    geom_line(linewidth = 0.5) +
    geom_point(size = 1.4) +
    facet_wrap(~ fonte, ncol = 1) +
    EIXO_IDADE +
    scale_colour_manual(values = CORES_FAIXA) +
    scale_shape_manual(values = FORMAS_FAIXA) +
    labs(x = "Age (years)", y = rotulo_y,
         colour = "Pre-reform intensity tercile", shape = "Pre-reform intensity tercile") +
    theme_sci + theme(legend.title = element_text(size = 9))
}

fig_age_int_change <- (grafico_mudanca("dif_pp",  "Change 2010–2022 (p.p.)") |
                       grafico_mudanca("var_pct", "Change 2010–2022 (%)")) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") +
  plot_layout(guides = "collect") & theme(legend.position = "bottom")

salvar_fig(fig_age_int_change, "fig_census_age_intensity_change", altura = 13)

# --- (B, apêndice) Níveis por idade, ano e terço -----------------------------

dados_nivel_int <- tab_int |>
  select(fonte, faixa, idade, prev_2010, prev_2022) |>
  pivot_longer(c(prev_2010, prev_2022), names_to = "ano", values_to = "prev",
               names_prefix = "prev_")

# Faixa de exposição só nos painéis de 2022 (em 2010 ninguém foi exposto).
faixas_2022 <- tibble(ano = "2022", xmin = c(12.5, 18.5), xmax = c(18.5, 19.5),
                      preenchimento = c("grey93", "grey97"))

fig_age_int_levels <- ggplot(dados_nivel_int,
                             aes(idade, prev, colour = faixa, shape = faixa, group = faixa)) +
  geom_rect(data = faixas_2022, inherit.aes = FALSE,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = preenchimento)) +
  scale_fill_identity() +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1.3) +
  facet_grid(fonte ~ ano) +
  EIXO_IDADE +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  scale_colour_manual(values = CORES_FAIXA) +
  scale_shape_manual(values = FORMAS_FAIXA) +
  labs(x = "Age (years)", y = "Share in a union (%)",
       colour = "Pre-reform intensity tercile", shape = "Pre-reform intensity tercile") +
  theme_sci + theme(legend.title = element_text(size = 9))

salvar_fig(fig_age_int_levels, "fig_census_age_intensity_levels", altura = 12)

message("\ncenso_18_descritivas_idade.R concluído.")
