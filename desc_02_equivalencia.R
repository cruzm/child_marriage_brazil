# =============================================================================
# desc_02_equivalencia.R
# Testes de equivalência: que tamanho de efeito os nulos descartam?
# =============================================================================
#
# Ideia
#   "Não significativo" não quer dizer "efeito pequeno". O teste de
#   equivalência diz quais quedas ficam descartadas. Para uma queda, a
#   hipótese nula é "o efeito é pelo menos tão negativo quanto m":
#     H0: tau <= m  contra  H1: tau > m,   p = 1 - Phi((tau - m) / ep)
#   Rejeitar H0 a 5% descarta quedas de tamanho |m| ou maior. A maior queda
#   que não se consegue descartar é o limite inferior do intervalo de 90%,
#   tau - 1,645 ep (o lado relevante do TOST de Schuirmann, 1987).
#
# Margens de referência
#   SINASC (p.p.): -0,85 (a lei eliminar o casamento declarado logo abaixo de
#     16) e -0,43 (metade disso).
#   Registro Civil (log pontos): log(0,5), queda pela metade além da
#     tendência, e log(0,75), queda de um quarto.
#
# Entradas  outputs/tab_sn07_picchetti.csv, tab_sn05_razao.csv,
#           tab_sn08_tendencia.csv, tab_rc02_resumo.csv, tab_rc02_placebo.csv
# Saídas    outputs/tab_desc02_equivalencia.csv
# =============================================================================

source(here::here("scripts", "00_setup.R"))

ler_tabela <- function(arquivo) read_csv(file.path(OUT_DIR, arquivo), show_col_types = FALSE)


# Estimativas ----

sinasc <- ler_tabela("tab_sn07_picchetti.csv") |> filter(desfecho == "casada")
sinasc_razao <- ler_tabela("tab_sn05_razao.csv") |>
  filter(desfecho == "casada", metodo == "(a) Log ratio, MSE-optimal h")
sinasc_tendencia <- ler_tabela("tab_sn08_tendencia.csv") |>
  filter(desfecho == "casada", projecao == "Linear pre-law trend")
registro <- ler_tabela("tab_rc02_resumo.csv") |>
  filter(especificacao == "Projected pre-law trend", !startsWith(comparacao, "Placebo"))
registro_placebo <- ler_tabela("tab_rc02_placebo.csv") |>
  filter(especificacao == "Projected pre-law trend")

# Uma linha do SINASC em p.p., a partir da especificação do sinasc_07.
linha_sinasc <- function(especificacao, rotulo) {
  escolhida <- filter(sinasc, espec == especificacao)
  tibble(fonte = "SINASC", escala = "pp", estimativa = rotulo,
         tau = 100 * escolhida$tau, ep = 100 * escolhida$se)
}

estimativas <- bind_rows(
  linha_sinasc("Main, calendar age, MSE-optimal h", "Change in jump at 16, main"),
  linha_sinasc("Clustered by state, same bandwidths", "Change in jump at 16, clustered by state"),
  linha_sinasc("Post = conception after the law", "Change in jump at 16, post by conception"),
  tibble(fonte = "SINASC", escala = "pp", estimativa = "Deviation from projected pre-law trend",
         tau = 100 * sinasc_tendencia$efeito, ep = 100 * sinasc_tendencia$se),
  tibble(fonte = "SINASC", escala = "log", estimativa = "Log ratio below / above 16",
         tau = sinasc_razao$tau, ep = sinasc_razao$se),
  tibble(fonte = "Civil Registry", escala = "log",
         estimativa = paste(registro$comparacao, "(projected trend)"),
         tau = registro$estimativa, ep = registro$erro_padrao),
  tibble(fonte = "Civil Registry", escala = "log",
         estimativa = paste(registro_placebo$comparacao, "(projected trend)"),
         tau = registro_placebo$estimativa, ep = registro_placebo$erro_padrao)
)


# Testes ----

Z_90 <- qnorm(0.95)

# p-valor unilateral de H0: a queda é pelo menos tão grande quanto a margem.
p_queda <- function(tau, ep, margem) pnorm((tau - margem) / ep, lower.tail = FALSE)

equivalencia <- estimativas |>
  mutate(
    menor_margem      = tau - Z_90 * ep,
    maior_margem_alta = tau + Z_90 * ep,
    margem_1 = if_else(escala == "pp", -0.85, log(0.5)),
    margem_2 = if_else(escala == "pp", -0.43, log(0.75)),
    p_m1     = p_queda(tau, ep, margem_1),
    p_m2     = p_queda(tau, ep, margem_2),
    margem1  = if_else(escala == "pp", "-0.85 p.p.", "-50%"),
    margem2  = if_else(escala == "pp", "-0.43 p.p.", "-25%"),
    menor_margem_pct = if_else(escala == "log", 100 * (exp(menor_margem) - 1), NA_real_),
    tau_pct          = if_else(escala == "log", 100 * (exp(tau) - 1), NA_real_)
  ) |>
  select(-margem_1, -margem_2)

write_csv(equivalencia, file.path(OUT_DIR, "tab_desc02_equivalencia.csv"))

equivalencia |>
  select(fonte, estimativa, tau, ep, menor_margem, menor_margem_pct, margem1, p_m1, margem2, p_m2) |>
  mutate(across(c(tau, ep, menor_margem), \(x) round(x, 3)),
         menor_margem_pct = round(menor_margem_pct, 1),
         across(c(p_m1, p_m2), \(x) round(x, 4))) |>
  print(width = Inf)

message("\ndesc_02_equivalencia.R concluído.")
