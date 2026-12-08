# =============================================================================
# censo_13_descritivas_intensidade.R
# Descritivas do painel 13-18 por intensidade regional pré-lei
# =============================================================================
#
# Perguntas
#   A. Onde a intensidade é maior, as meninas se unem mais cedo?
#   B. A prevalência de 2000 prevê a de 2010 e a de 2022 no mesmo município?
#
# Faixas de intensidade ponderadas pela população de meninas de 13-18 anos.
# A idade média em união é limitada pela janela 13-18: serve para comparar
# faixas, não como idade verdadeira. O melhor indicador de precocidade é a
# parcela das uniões abaixo de 16 anos.
#
# Entradas  data/cache/censo_ddd_painel_individual.rds (censo_07, faixa 13-18)
# Saídas    outputs/tab_desc_perfil_idade_por_intensidade.csv,
#           tab_desc_idade_media_uniao_por_intensidade.csv, tab_desc_modelos_idade_uniao.csv,
#           tab_desc_persistencia_municipios.csv, tab_desc_persistencia_decis.csv,
#           tab_desc_persistencia_uf.csv (lida pelo censo_27),
#           tab_desc_persistencia_uf_correlacoes.csv; figuras fig_desc_*
# Opções    CENSO13_PAINEL
# =============================================================================

source(here::here("scripts", "00_setup.R"))
library(fixest)


# Dados ----

PAINEL_DDD <- Sys.getenv("CENSO13_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual.rds"))
if (!file.exists(PAINEL_DDD)) {
  stop("censo_ddd_painel_individual.rds não encontrado. Rode censo_07_ddd_prep.R (faixa 13-18) primeiro.")
}
painel <- as_tibble(readRDS(PAINEL_DDD))

colunas_necessarias <- c("cod_mun", "uf", "ano", "peso", "idade", "em_uniao", "menor", "feminino",
                         "intensidade_rc", "intensidade_rc_z",
                         "intensidade_censo2000", "intensidade_censo2000_z")
faltando <- setdiff(colunas_necessarias, names(painel))
if (length(faltando) > 0)
  stop("Painel sem as colunas: ", paste(faltando, collapse = ", "),
      ". Rode censo_07_ddd_prep.R novamente.")

MIN_OBS <- 30L   # mínimo de meninas na amostra por município p/ a versão "sem municípios minúsculos"
ROT3    <- c("Baixa", "Média", "Alta")

meninas <- painel |> filter(feminino == 1L)

message(sprintf("Meninas 13-18: %d linhas | %d municípios | anos: %s",
                nrow(meninas), n_distinct(meninas$cod_mun),
                paste(sort(unique(meninas$ano)), collapse = ", ")))

# Faixas de intensidade, ponderadas pela população de meninas ----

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

pop_mun <- meninas |> group_by(cod_mun) |> summarise(pop = sum(peso), .groups = "drop")
pop_uf  <- meninas |> group_by(uf)      |> summarise(pop = sum(peso), .groups = "drop")

int_mun <- painel |>
  distinct(cod_mun, uf, intensidade_censo2000) |>
  left_join(pop_mun, by = "cod_mun") |>
  mutate(faixa_c2000 = faixas_ponderadas(intensidade_censo2000, pop, 3, ROT3),
         decil_c2000 = faixas_ponderadas(intensidade_censo2000, pop, 10))

int_uf <- painel |>
  distinct(uf, intensidade_rc) |>
  left_join(pop_uf, by = "uf") |>
  mutate(faixa_rc = faixas_ponderadas(intensidade_rc, pop, 3, ROT3))

message("\nUFs por faixa de intensidade do RC:")
print(int_uf |> arrange(intensidade_rc) |> select(uf, intensidade_rc, faixa_rc), n = 30)

meninas <- meninas |>
  left_join(int_mun |> select(cod_mun, faixa_c2000, decil_c2000), by = "cod_mun") |>
  left_join(int_uf  |> select(uf, faixa_rc),                      by = "uf")

# (A) perfil por idade, idade média das em união, razão 13-15 / 16-18 ----

descritivas_por_faixa <- function(df, col_faixa, nome_fonte) {
  d <- df |>
    filter(!is.na(.data[[col_faixa]])) |>
    rename(faixa = all_of(col_faixa))

  perfil <- d |>
    group_by(ano, faixa, idade) |>
    summarise(N_obs = n(), pct_uniao = weighted.mean(em_uniao, peso) * 100, .groups = "drop") |>
    mutate(fonte_intensidade = nome_fonte)

  uniao <- d |>
    filter(em_uniao == 1L) |>
    group_by(ano, faixa) |>
    summarise(N_uniao            = n(),
              idade_media_uniao  = weighted.mean(idade, peso),
              pct_unioes_menor16 = weighted.mean(menor, peso) * 100,
              .groups = "drop") |>
    mutate(fonte_intensidade = nome_fonte)

  razao <- d |>
    group_by(ano, faixa, menor) |>
    summarise(prev = weighted.mean(em_uniao, peso) * 100, .groups = "drop") |>
    mutate(grupo = ifelse(menor == 1L, "prev_13_15", "prev_16_18")) |>
    select(-menor) |>
    pivot_wider(names_from = grupo, values_from = prev) |>
    mutate(razao_13_15_sobre_16_18 = prev_13_15 / prev_16_18,
           fonte_intensidade = nome_fonte)

  list(perfil = perfil, uniao = uniao, razao = razao)
}

desc_c2000 <- descritivas_por_faixa(meninas, "faixa_c2000", "Censo 2000 (terços, por município)")
desc_rc    <- descritivas_por_faixa(meninas, "faixa_rc",    "RC 2012-2018 (terços, por UF)")

tab_perfil <- bind_rows(desc_c2000$perfil, desc_rc$perfil)
tab_uniao  <- bind_rows(desc_c2000$uniao,  desc_rc$uniao) |>
  left_join(bind_rows(desc_c2000$razao, desc_rc$razao),
            by = c("ano", "faixa", "fonte_intensidade"))

message("\n== Idade média das meninas em união, % das uniões <16 e razão 13-15/16-18 ==\n")
print(tab_uniao |> arrange(fonte_intensidade, ano, faixa), n = 30)

write.csv(tab_perfil, file.path(OUT_DIR, "tab_desc_perfil_idade_por_intensidade.csv"), row.names = FALSE)
write.csv(tab_uniao,  file.path(OUT_DIR, "tab_desc_idade_media_uniao_por_intensidade.csv"), row.names = FALSE)

# Figuras de perfil e precocidade ----

cores_faixa <- c("Baixa" = "#2E5FA3", "Média" = "#B8860B", "Alta" = "#993C1D")

fig_perfil <- tab_perfil |>
  ggplot(aes(x = idade, y = pct_uniao, color = faixa, group = faixa)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  facet_grid(fonte_intensidade ~ ano) +
  scale_x_continuous(breaks = 13:18) +
  scale_color_manual(values = cores_faixa, name = "Intensidade") +
  labs(title = "Prevalência de união por idade, segundo a intensidade regional pré-lei",
       subtitle = "Meninas 13-18 anos, Censos 2010 e 2022 (ponderado)",
       x = "Idade (anos)", y = "% em união") +
  theme_paper + theme(legend.position = "bottom")

ggsave(file.path(OUT_DIR, "fig_desc_perfil_idade_intensidade.png"),
      fig_perfil, width = 22, height = 18, units = "cm", dpi = 300, bg = "white")

fig_idade_media <- tab_uniao |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = faixa, y = idade_media_uniao, color = ano, group = ano)) +
  geom_line(linewidth = 1) + geom_point(size = 3) +
  facet_wrap(~ fonte_intensidade) +
  scale_color_manual(values = c("2010" = "#993C1D", "2022" = "#2E5FA3"), name = "Censo") +
  labs(title = "Idade média das meninas em união, por intensidade regional",
       subtitle = "Janela 13-18 anos: use para comparar faixas, não como idade média verdadeira de união",
       x = "Faixa de intensidade", y = "Idade média (anos)") +
  theme_paper + theme(legend.position = "bottom")

fig_menor16 <- tab_uniao |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = faixa, y = pct_unioes_menor16, color = ano, group = ano)) +
  geom_line(linewidth = 1) + geom_point(size = 3) +
  facet_wrap(~ fonte_intensidade) +
  scale_color_manual(values = c("2010" = "#993C1D", "2022" = "#2E5FA3"), name = "Censo") +
  labs(title = "% das uniões que ocorrem antes dos 16 anos",
       x = "Faixa de intensidade", y = "% das uniões (13-15 / 13-18)") +
  theme_paper + theme(legend.position = "bottom")

fig_precocidade <- fig_idade_media / fig_menor16
ggsave(file.path(OUT_DIR, "fig_desc_idade_media_uniao.png"),
      fig_precocidade, width = 22, height = 22, units = "cm", dpi = 300, bg = "white")

# Modelos simples: entre as meninas em união, a intensidade prevê idade menor? ----
# desfecho 1: idade (anos); desfecho 2: menor (=1 se <16, lido como % das uniões).
# Coeficiente negativo em idade / positivo em menor = uniões mais precoces onde
# a intensidade é maior. FE de ano sempre; versão com FE de UF para o Censo 2000
# (compara municípios dentro da mesma UF).

ajusta_modelo <- function(dados, y, x, fe, cluster, nome_modelo) {
  f <- as.formula(sprintf("%s ~ %s | %s", y, x, fe))
  m <- feols(f, data = dados, weights = ~peso, cluster = as.formula(paste0("~", cluster)))
  ct <- as.data.frame(coeftable(m))
  tibble(modelo = nome_modelo, desfecho = y, termo = rownames(ct),
         estimativa = ct[["Estimate"]], erro_padrao = ct[["Std. Error"]],
         valor_p = ct[["Pr(>|t|)"]], n_obs = nobs(m))
}

uniao_c2000 <- meninas |> filter(em_uniao == 1L, !is.na(intensidade_censo2000_z))
uniao_rc    <- meninas |> filter(em_uniao == 1L, !is.na(intensidade_rc_z))

tab_modelos <- bind_rows(
  ajusta_modelo(uniao_c2000, "idade", "intensidade_censo2000_z", "ano",      "cod_mun", "Censo 2000, FE ano"),
  ajusta_modelo(uniao_c2000, "idade", "intensidade_censo2000_z", "ano + uf", "cod_mun", "Censo 2000, FE ano + UF"),
  ajusta_modelo(uniao_c2000, "menor", "intensidade_censo2000_z", "ano",      "cod_mun", "Censo 2000, FE ano"),
  ajusta_modelo(uniao_c2000, "menor", "intensidade_censo2000_z", "ano + uf", "cod_mun", "Censo 2000, FE ano + UF"),
  ajusta_modelo(uniao_rc,    "idade", "intensidade_rc_z",        "ano",      "uf",      "RC por UF, FE ano"),
  ajusta_modelo(uniao_rc,    "menor", "intensidade_rc_z",        "ano",      "uf",      "RC por UF, FE ano")
)

message("\n== Entre meninas em união: intensidade (z) -> idade / % menor de 16 ==\n")
print(tab_modelos, n = 20)
write.csv(tab_modelos, file.path(OUT_DIR, "tab_desc_modelos_idade_uniao.csv"), row.names = FALSE)

# (B) persistência: Censo 2000 -> 2010 -> 2022 ----

prev_mun <- meninas |>
  group_by(cod_mun, ano) |>
  summarise(n_obs = n(), pop = sum(peso),
            prev = weighted.mean(em_uniao, peso) * 100, .groups = "drop") |>
  pivot_wider(names_from = ano, values_from = c(n_obs, pop, prev), names_sep = "_") |>
  left_join(int_mun |> select(cod_mun, uf, prev_2000 = intensidade_censo2000, decil_c2000), by = "cod_mun")

cor_pond <- function(x, y, w) {
  mx <- weighted.mean(x, w); my <- weighted.mean(y, w)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}

linha_persistencia <- function(d, x, y, w, n_ref, rotulo, amostra) {
  d <- d |> filter(!is.na(.data[[x]]), !is.na(.data[[y]]), !is.na(.data[[w]]), !is.na(.data[[n_ref]]))
  tibble(
    comparacao       = rotulo,
    amostra          = amostra,
    n_mun            = nrow(d),
    pearson          = cor(d[[x]], d[[y]]),
    pearson_pond     = cor_pond(d[[x]], d[[y]], d[[w]]),
    spearman         = cor(d[[x]], d[[y]], method = "spearman"),
    inclinacao_pond  = unname(coef(lm(d[[y]] ~ d[[x]], weights = d[[w]]))[2])
  )
}

prev_mun <- prev_mun |>
  mutate(n_ref_2010 = n_obs_2010,
         n_ref_2022 = n_obs_2022,
         n_ref_1022 = pmin(n_obs_2010, n_obs_2022))

tab_persistencia <- bind_rows(
  lapply(c("todos os municípios" = 0L, "com >= MIN_OBS meninas na amostra" = MIN_OBS), function(minimo) {
    nome_amostra <- if (minimo == 0L) "todos os municípios" else sprintf("com >= %d meninas na amostra", minimo)
    bind_rows(
      linha_persistencia(prev_mun |> filter(n_ref_2010 >= minimo), "prev_2000", "prev_2010", "pop_2010", "n_ref_2010", "Censo 2000 -> 2010", nome_amostra),
      linha_persistencia(prev_mun |> filter(n_ref_2022 >= minimo), "prev_2000", "prev_2022", "pop_2022", "n_ref_2022", "Censo 2000 -> 2022", nome_amostra),
      linha_persistencia(prev_mun |> filter(n_ref_1022 >= minimo), "prev_2010", "prev_2022", "pop_2022", "n_ref_1022", "Censo 2010 -> 2022", nome_amostra)
    )
  })
)

message("\n== Persistência entre municípios (prevalência de união, meninas 13-18) ==\n")
print(tab_persistencia, n = 10)
write.csv(tab_persistencia, file.path(OUT_DIR, "tab_desc_persistencia_municipios.csv"), row.names = FALSE)

# Dispersão: 2000 contra 2010 e 2022, por município ----

scatter_dados <- bind_rows(
  prev_mun |> transmute(cod_mun, ano = "2010", x = prev_2000, y = prev_2010, pop = pop_2010),
  prev_mun |> transmute(cod_mun, ano = "2022", x = prev_2000, y = prev_2022, pop = pop_2022)
) |> filter(!is.na(x), !is.na(y), !is.na(pop))

fig_scatter <- scatter_dados |>
  ggplot(aes(x = x, y = y)) +
  geom_point(aes(size = pop), alpha = 0.2, color = "#2E5FA3") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  geom_smooth(aes(weight = pop), method = "lm", se = FALSE, color = "#993C1D") +
  facet_wrap(~ ano, labeller = labeller(ano = function(a) paste("Censo", a))) +
  scale_size_continuous(range = c(0.3, 5), guide = "none") +
  labs(title = "Persistência: prevalência de união no município, Censo 2000 vs. 2010/2022",
       subtitle = "Meninas 13-18; tamanho = população de meninas; tracejado = 45 graus; vermelho = ajuste ponderado",
       x = "% em união no Censo 2000", y = "% em união no Censo posterior") +
  theme_paper

ggsave(file.path(OUT_DIR, "fig_desc_persistencia_scatter.png"),
      fig_scatter, width = 24, height = 12, units = "cm", dpi = 300, bg = "white")

# Decis da prevalência de 2000: como evoluem até 2022 ----
# Obs.: decis formados por uma medida de 2000 com ruído amostral; parte da
# queda/convergência nos decis extremos pode ser regressão à média. A prevalência
# de 2000 por decil usa a população de 2010 como peso (aproximação).

decis_pos <- meninas |>
  filter(!is.na(decil_c2000)) |>
  group_by(decil_c2000, ano) |>
  summarise(prev = weighted.mean(em_uniao, peso) * 100,
            prev_13_15 = weighted.mean(em_uniao[menor == 1L], peso[menor == 1L]) * 100,
            .groups = "drop")

decis_2000 <- int_mun |>
  filter(!is.na(decil_c2000), !is.na(pop)) |>
  group_by(decil_c2000) |>
  summarise(prev = weighted.mean(intensidade_censo2000, pop), .groups = "drop") |>
  mutate(ano = 2000L, prev_13_15 = NA_real_)

tab_decis <- bind_rows(decis_2000, decis_pos) |> arrange(decil_c2000, ano)
write.csv(tab_decis, file.path(OUT_DIR, "tab_desc_persistencia_decis.csv"), row.names = FALSE)

message("\n== Prevalência por decil de intensidade do Censo 2000 ==\n")
print(tab_decis |> select(decil_c2000, ano, prev) |> pivot_wider(names_from = ano, values_from = prev), n = 10)

fig_decis <- tab_decis |>
  mutate(ano = factor(ano)) |>
  ggplot(aes(x = decil_c2000, y = prev, color = ano, group = ano)) +
  geom_line(linewidth = 1) + geom_point(size = 2.5) +
  scale_x_continuous(breaks = 1:10) +
  scale_color_manual(values = c("2000" = "#555555", "2010" = "#993C1D", "2022" = "#2E5FA3"), name = "Censo") +
  labs(title = "Persistência por decil de intensidade (Censo 2000)",
       subtitle = "Meninas 13-18; decis ponderados pela população de meninas",
       x = "Decil da prevalência de união em 2000 (1 = menor)", y = "% em união") +
  theme_paper + theme(legend.position = "bottom")

ggsave(file.path(OUT_DIR, "fig_desc_persistencia_decis.png"),
      fig_decis, width = 20, height = 13, units = "cm", dpi = 300, bg = "white")

# Nível UF: 2000, 2010, 2022 e a taxa do Registro Civil ----
# prev_2000 por UF = média das prevalências municipais de 2000, ponderada pela
# população de meninas de 2010 (aproximação: o cache de 2000 não guarda pesos).

prev_uf <- meninas |>
  group_by(uf, ano) |>
  summarise(prev = weighted.mean(em_uniao, peso) * 100, .groups = "drop") |>
  pivot_wider(names_from = ano, values_from = prev, names_prefix = "prev_")

prev_uf_2000 <- int_mun |>
  filter(!is.na(intensidade_censo2000), !is.na(pop)) |>
  group_by(uf) |>
  summarise(prev_2000 = weighted.mean(intensidade_censo2000, pop), .groups = "drop")

tab_uf <- prev_uf_2000 |>
  left_join(prev_uf, by = "uf") |>
  left_join(painel |> distinct(uf, intensidade_rc), by = "uf") |>
  mutate(regiao = get_regiao(uf),
         dif_2022_2000 = prev_2022 - prev_2000,
         razao_2022_2000 = prev_2022 / prev_2000) |>
  arrange(desc(prev_2000))

message("\n== Prevalência de união por UF: 2000, 2010, 2022 e taxa RC ==\n")
print(tab_uf, n = 30)
write.csv(tab_uf, file.path(OUT_DIR, "tab_desc_persistencia_uf.csv"), row.names = FALSE)

cor_uf <- tibble(
  par = c("2000 vs 2010", "2000 vs 2022", "2010 vs 2022", "RC vs 2000", "RC vs 2010", "RC vs 2022"),
  pearson  = c(cor(tab_uf$prev_2000, tab_uf$prev_2010), cor(tab_uf$prev_2000, tab_uf$prev_2022),
               cor(tab_uf$prev_2010, tab_uf$prev_2022), cor(tab_uf$intensidade_rc, tab_uf$prev_2000),
               cor(tab_uf$intensidade_rc, tab_uf$prev_2010), cor(tab_uf$intensidade_rc, tab_uf$prev_2022)),
  spearman = c(cor(tab_uf$prev_2000, tab_uf$prev_2010, method = "spearman"),
               cor(tab_uf$prev_2000, tab_uf$prev_2022, method = "spearman"),
               cor(tab_uf$prev_2010, tab_uf$prev_2022, method = "spearman"),
               cor(tab_uf$intensidade_rc, tab_uf$prev_2000, method = "spearman"),
               cor(tab_uf$intensidade_rc, tab_uf$prev_2010, method = "spearman"),
               cor(tab_uf$intensidade_rc, tab_uf$prev_2022, method = "spearman")),
  n_ufs = nrow(tab_uf)
)
message("\n== Correlações entre UFs ==\n")
print(cor_uf)
write.csv(cor_uf, file.path(OUT_DIR, "tab_desc_persistencia_uf_correlacoes.csv"), row.names = FALSE)

fig_uf <- tab_uf |>
  select(uf, prev_2000, prev_2010, prev_2022) |>
  pivot_longer(-uf, names_to = "ano", values_to = "prev", names_prefix = "prev_") |>
  mutate(uf = forcats::fct_reorder(uf, prev, .fun = function(v) v[1], .desc = FALSE)) |>
  ggplot(aes(x = prev, y = uf, color = ano)) +
  geom_point(size = 2.8) +
  scale_color_manual(values = c("2000" = "#555555", "2010" = "#993C1D", "2022" = "#2E5FA3"), name = "Censo") +
  labs(title = "Prevalência de união por UF, Censos 2000, 2010 e 2022",
       subtitle = "Meninas 13-18; UFs ordenadas pela prevalência em 2000",
       x = "% em união", y = NULL) +
  theme_paper + theme(legend.position = "bottom")

ggsave(file.path(OUT_DIR, "fig_desc_persistencia_uf.png"),
      fig_uf, width = 16, height = 20, units = "cm", dpi = 300, bg = "white")

message("\ncenso_13_descritivas_intensidade.R concluído.")
