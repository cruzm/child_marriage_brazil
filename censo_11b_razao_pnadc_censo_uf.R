# =============================================================================
# censo_11b_razao_pnadc_censo_uf.R
# A PNADC subestima a união mais em umas UFs do que em outras?
# =============================================================================
#
# Por quê
#   A PNADC acha menos uniões que o Censo 2022. Se a diferença variasse com a
#   intensidade pré-lei da UF, comparações regionais com a PNADC ficariam
#   enviesadas.
#
# O que faz
#   Razão PNADC / Censo da prevalência de união aos 13-18 em 2022, por UF e
#   por idade, nas três medidas da PNADC; e o teste
#     y ~ pnadc x int | uf^idade + fonte^idade
#   em Poisson, células fonte x UF x idade, erro agrupado por UF. Só 2022: não
#   testa mudança no tempo.
#
# Memória
#   O cache completo da PNADC é lido sem cópia (setDT) e reduzido logo na
#   leitura ao ano de 2022 e às colunas usadas.
#
# Entradas  pnadc_anual_cache.rds, painel 13-30 (censo_07), cache de 2000
#           (censo_25), intensidade (censo_23)
# Saídas    outputs/tab_cp11b_razao_uf.csv, _razao_idade, _teste; fig_pnadc_census_ratio_uf
# Opções    CENSO11B_ANUAL, CENSO11B_PAINEL, CENSO11B_2000, CENSO11B_INT, CENSO11B_OUT
# =============================================================================

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_intensidade_uf.R"))
library(fixest)


# Parâmetros ----

ARQUIVO_PNADC  <- Sys.getenv("CENSO11B_ANUAL",  file.path(CACHE_DIR, "pnadc_anual_cache.rds"))
ARQUIVO_PAINEL <- Sys.getenv("CENSO11B_PAINEL", file.path(CACHE_DIR, "censo_ddd_painel_individual_13a30.rds"))
ARQUIVO_2000   <- Sys.getenv("CENSO11B_2000",   file.path(CACHE_DIR, "censo_ddd_2000_individual_cache_13a30.rds"))
ARQUIVO_INT    <- Sys.getenv("CENSO11B_INT",    file.path(CACHE_DIR, "censo_intensidade_micro_2000.rds"))
PASTA_SAIDA    <- Sys.getenv("CENSO11B_OUT",    OUT_DIR)
MEDIDAS <- c(conjuge  = "Spouse of head",
             ampla    = "Spouse or child-in-law",
             completa = "Spouse, child-in-law or head with spouse")


# Dados ----

intensidade_uf <- carregar_intensidade_uf(ARQUIVO_2000, ARQUIVO_INT) |> select(uf, int = int_B_z)

# PNADC 2022: lida sem cópia e reduzida às colunas usadas.
COLUNAS_PNADC <- c("Ano", "UF", "UPA", "n_domic", "V1014", "pes_comcalib", "condno_domic", "sexo", "idade")
pnadc <- readRDS(ARQUIVO_PNADC)
data.table::setDT(pnadc)
pnadc[, setdiff(names(pnadc), COLUNAS_PNADC) := NULL]
pnadc <- pnadc[as.integer(as.character(Ano)) == 2022L]
invisible(gc())

pnadc[, `:=`(idade  = as.integer(as.character(idade)),
             cond   = as.character(condno_domic),
             mulher = as.character(sexo) == "Feminino",
             dom    = paste(UPA, n_domic, V1014))]
pnadc[, conj := grepl("^Cônjuge", cond)]
pnadc[, tem_conj := any(conj), by = dom]  # precisa de todas as pessoas do domicílio
pnadc <- pnadc[mulher == TRUE & idade >= 13L & idade <= 18L & !is.na(pes_comcalib)]
pnadc[, `:=`(conjuge  = as.integer(conj),
             ampla    = as.integer(conj | cond == "Genro ou nora"),
             completa = as.integer(conj | cond == "Genro ou nora" |
                                     (cond == "Pessoa responsável pelo domicílio" & tem_conj)))]
celulas_pnadc <- as.data.frame(pnadc[, list(
  conjuge  = sum(conjuge * pes_comcalib) / sum(pes_comcalib),
  ampla    = sum(ampla * pes_comcalib) / sum(pes_comcalib),
  completa = sum(completa * pes_comcalib) / sum(pes_comcalib),
  peso     = sum(pes_comcalib),
  n        = .N
), by = .(uf = uf_to_sigla(as.character(UF)), idade)])
rm(pnadc)
invisible(gc())

# Censo 2022, mesmas idades
celulas_censo <- as_tibble(readRDS(ARQUIVO_PAINEL)) |>
  filter(feminino == 1L, ano == 2022L, idade <= 18L) |>
  group_by(uf, idade) |>
  summarise(censo = sum(em_uniao * peso) / sum(peso), peso = sum(peso), n = n(), .groups = "drop") |>
  as.data.frame()
invisible(gc())


# Razões PNADC / Censo ----

# Prevalência (%) aos 13-18, com os pesos de cada fonte, por `por`.
prevalencia_por <- function(celulas, colunas, por) {
  celulas |>
    group_by(across(all_of(por))) |>
    summarise(across(all_of(colunas), ~ 100 * weighted.mean(.x, peso)), .groups = "drop")
}

razao_uf <- prevalencia_por(celulas_pnadc, names(MEDIDAS), "uf") |>
  pivot_longer(all_of(names(MEDIDAS)), names_to = "medida", values_to = "pct_pnadc") |>
  left_join(prevalencia_por(celulas_censo, "censo", "uf") |> rename(pct_censo = censo), by = "uf") |>
  left_join(intensidade_uf, by = "uf") |>
  mutate(razao = pct_pnadc / pct_censo, regiao = get_regiao(uf))

razao_idade <- prevalencia_por(celulas_pnadc, names(MEDIDAS), "idade") |>
  pivot_longer(all_of(names(MEDIDAS)), names_to = "medida", values_to = "pct_pnadc") |>
  left_join(prevalencia_por(celulas_censo, "censo", "idade") |> rename(pct_censo = censo), by = "idade") |>
  mutate(razao = pct_pnadc / pct_censo)

write_csv(razao_uf,    file.path(PASTA_SAIDA, "tab_cp11b_razao_uf.csv"))
write_csv(razao_idade, file.path(PASTA_SAIDA, "tab_cp11b_razao_idade.csv"))


# Teste: a razão varia com a intensidade? ----

teste <- map(names(MEDIDAS), function(medida_escolhida) {
  empilhado <- bind_rows(
    celulas_pnadc |> transmute(uf, idade, y = .data[[medida_escolhida]], peso, pnadc = 1L),
    celulas_censo |> transmute(uf, idade, y = censo, peso, pnadc = 0L)
  ) |>
    left_join(intensidade_uf, by = "uf") |>
    mutate(pnadc_int = pnadc * int) |>
    # Cada fonte com a mesma massa total: o Censo não pesa mais só por ter outra escala de peso.
    group_by(pnadc) |>
    mutate(peso = peso / sum(peso)) |>
    ungroup() |>
    as.data.frame()

  modelo <- fepois(y ~ pnadc_int | uf^idade + pnadc^idade, data = empilhado, weights = ~peso,
                   cluster = ~uf, notes = FALSE)
  razoes <- filter(razao_uf, medida == medida_escolhida)
  tibble(medida = medida_escolhida,
         estimativa = coef(modelo)[["pnadc_int"]], erro_padrao = se(modelo)[["pnadc_int"]],
         valor_p = pvalue(modelo)[["pnadc_int"]],
         razao_min = min(razoes$razao), razao_mediana = median(razoes$razao), razao_max = max(razoes$razao),
         cor_razao_int = cor(razoes$razao, razoes$int))
}) |>
  list_rbind()
write_csv(teste, file.path(PASTA_SAIDA, "tab_cp11b_teste.csv"))
print(mutate(teste, across(where(is.numeric), \(x) round(x, 3))), width = Inf)


# Figura ----

pontos <- mutate(razao_uf, medida = factor(unname(MEDIDAS[medida]), levels = unname(MEDIDAS)))
grafico <- ggplot(pontos, aes(int, razao)) +
  geom_hline(yintercept = 1, linewidth = 0.3, colour = "grey60", linetype = "dashed") +
  geom_text(aes(label = uf), size = 2, family = "serif", colour = "#2a78d6") +
  facet_wrap(~ medida) +
  labs(x = "Intensity, 2000 Census (SD across states)", y = "PNADC / Census prevalence, ages 13–18, 2022") +
  tema_artigo() +
  theme(strip.text = element_text(face = "bold", hjust = 0, size = 7))
salvar_figura(grafico, "fig_pnadc_census_ratio_uf", altura = 7, pasta = PASTA_SAIDA, copiar_overleaf = FALSE)

message("\ncenso_11b_razao_pnadc_censo_uf.R concluído.")
