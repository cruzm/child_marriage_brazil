# =============================================================================
# pns_05_descritivas.R
# Descritivas da PNS para o relatório (sem modelo)
# =============================================================================
#
# O que faz
#   1. União atual aos 13-18 anos: 2019 por tipo, e "casada legalmente" em 2013
#      e 2019 (a única medida comparável entre as duas ondas).
#   2. Tábua de vida da primeira união por coorte de nascimento e mediana da
#      idade à primeira união.
#   3. Indicador ODS 5.3.1: mulheres de 20-24 anos que começaram a viver em
#      união antes dos 15, 16 e 18 anos, por região e cor ou raça.
#   4. Idade de início entre as que se uniram antes dos 18.
#
# Dois cuidados com a pergunta retrospectiva (idade ao começar a viver com o
# primeiro cônjuge, PNS 2019)
#   Censura: mulheres jovens ainda podem se unir. Calcular "antes dos 18" só
#     entre as que já se uniram faz a união precoce parecer crescer nas coortes
#     jovens. Por isso a tábua de vida: risco de primeira união em cada idade,
#     com cada mulher em risco dos 10 anos até a idade anterior à atual, e
#     incidência acumulada 1 - prod(1 - risco).
#   Memória: quem "não sabe" a idade (7% das que já se uniram) fica fora; a
#     parcela é reportada por coorte.
#
# Erro-padrão
#   O cache não tem UPA nem estrato. Usamos a aproximação binomial com o tamanho
#   efetivo de Kish, n_ef = (soma w)^2 / soma w^2, que ignora o conglomerado e
#   subestima o erro. Os números de casos acompanham as tabelas.
#
# Entradas  data/cache/pns_uniao_cache.rds (pns_03); peso: peso_domic
# Saídas    outputs/tab_pns05_atual.csv, _tabua, _coorte, _mediana, _memoria,
#           _ods, _dist; fig_pns_cohort_lifetable, fig_pns_sdg
# Opções    PNS05_CACHE (arquivo de entrada), PNS05_OUT (pasta de saída)
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Parâmetros ----

ARQUIVO     <- Sys.getenv("PNS05_CACHE", file.path(CACHE_DIR, "pns_uniao_cache.rds"))
PASTA_SAIDA <- Sys.getenv("PNS05_OUT", OUT_DIR)

REGIOES <- c("1" = "North", "2" = "Northeast", "3" = "Southeast", "4" = "South", "5" = "Center-West")
REGIAO_DA_UF <- c(
  "Rondônia" = 1, "Acre" = 1, "Amazonas" = 1, "Roraima" = 1, "Pará" = 1, "Amapá" = 1,
  "Tocantins" = 1, "Maranhão" = 2, "Piauí" = 2, "Ceará" = 2, "Rio Grande do Norte" = 2,
  "Paraíba" = 2, "Pernambuco" = 2, "Alagoas" = 2, "Sergipe" = 2, "Bahia" = 2,
  "Minas Gerais" = 3, "Espírito Santo" = 3, "Rio de Janeiro" = 3, "São Paulo" = 3,
  "Paraná" = 4, "Santa Catarina" = 4, "Rio Grande do Sul" = 4, "Mato Grosso do Sul" = 5,
  "Mato Grosso" = 5, "Goiás" = 5, "Distrito Federal" = 5
)
COORTES <- sprintf("%d-%d", seq(1950, 2000, 5), seq(1954, 2004, 5))
MINIMO_EM_RISCO <- 100  # mulheres em risco para reportar a tábua numa idade

# Proporção ponderada (%) com erro-padrão binomial pelo tamanho efetivo de Kish.
proporcao_kish <- function(y, w) {
  validos <- !is.na(y)
  y <- y[validos]
  w <- w[validos]
  p <- sum(w * y) / sum(w)
  n_efetivo <- sum(w)^2 / sum(w^2)
  tibble(est = 100 * p, se = 100 * sqrt(p * (1 - p) / n_efetivo), n = length(y), casos = sum(y))
}


# Dados ----

pns <- readRDS(ARQUIVO) |>
  mutate(
    regiao = REGIOES[as.character(REGIAO_DA_UF[as.character(uf)])],
    raca = case_when(
      cor_raca == "Branca" ~ "White",
      cor_raca %in% c("Preta", "Parda") ~ "Black or brown",
      TRUE ~ "Other"
    ),
    casada_legal = as.integer(estado_civil %in% "Casado(a)")
  )
stopifnot(!anyNA(pns$regiao))

# Mulheres de 10 anos ou mais em 2019, com ano de nascimento e peso.
# inicio: idade ao começar a primeira união (abaixo de 10 conta como 10).
pns_2019 <- pns |>
  filter(Ano == 2019L, idade >= 10L, !is.na(nasc_ano_n), nasc_ano_n < 9000L, !is.na(peso_domic)) |>
  mutate(
    w        = peso_domic,
    nao_sabe = !is.na(inicio_sabe) & inicio_sabe != "Idade",
    inicio   = if_else(!is.na(age_inicio_uniao) & age_inicio_uniao < 10, 10, age_inicio_uniao),
    coorte   = paste0(5 * (nasc_ano_n %/% 5), "-", 5 * (nasc_ano_n %/% 5) + 4)
  )
message(sprintf("PNS 2019, mulheres de 10+: %d | já se uniram, com idade: %d | não sabe: %d",
                nrow(pns_2019), sum(!is.na(pns_2019$inicio)), sum(pns_2019$nao_sabe)))


# 1. União atual aos 13-18 ----
# 2019: qualquer união = tem cônjuge no domicílio (tipo_uniao informado);
# casamento civil e união consensual pela natureza da união.

uniao_atual <- map(13:18, function(a) {
  idade_2019 <- filter(pns_2019, idade == a)
  idade_2013 <- filter(pns, Ano == 2013L, idade == a, !is.na(peso_domic))
  bind_rows(
    proporcao_kish(as.integer(!is.na(idade_2019$tipo_uniao)), idade_2019$w) |>
      mutate(medida = "Any union, 2019"),
    proporcao_kish(as.integer(idade_2019$tipo_uniao %in% "Casamento civil"), idade_2019$w) |>
      mutate(medida = "Civil marriage, 2019"),
    proporcao_kish(as.integer(grepl("^Uni", idade_2019$tipo_uniao)), idade_2019$w) |>
      mutate(medida = "Consensual union, 2019"),
    proporcao_kish(idade_2013$casada_legal, idade_2013$peso_domic) |>
      mutate(medida = "Legally married, 2013"),
    proporcao_kish(idade_2019$casada_legal, idade_2019$w) |>
      mutate(medida = "Legally married, 2019")
  ) |>
    mutate(idade = a, .before = 1) |>
    relocate(medida, .after = idade)
}) |>
  list_rbind()
write_csv(uniao_atual, file.path(PASTA_SAIDA, "tab_pns05_atual.csv"))


# 2. Tábua de vida por coorte ----
# Cada mulher fica "em risco" em cada idade a, dos 10 anos até a idade anterior
# à atual, enquanto não tiver se unido. O evento na idade a é começar a união
# em a. Uniões na idade atual ficam fora, porque essa idade ainda não terminou.

mulheres_em_risco <- pns_2019 |>
  filter(!nao_sabe, idade >= 11L) |>
  mutate(
    ultima_idade = pmin(if_else(is.na(inicio), idade - 1L, pmin(inicio, idade - 1L)), 60L),
    idade_evento = if_else(!is.na(inicio) & inicio <= idade - 1L, as.integer(inicio), NA_integer_)
  ) |>
  filter(ultima_idade >= 10L)

# Uma linha por mulher e idade em risco.
pessoa_idade <- mulheres_em_risco |>
  select(coorte, w, idade_evento, ultima_idade) |>
  mutate(anos_em_risco = ultima_idade - 9) |>
  uncount(anos_em_risco, .id = "k") |>
  mutate(a = 9L + k, evento = as.integer(!is.na(idade_evento) & a == idade_evento))

tabua <- pessoa_idade |>
  group_by(coorte, a) |>
  summarise(h = sum(w * evento) / sum(w), em_risco = n(), eventos = sum(evento), .groups = "drop") |>
  arrange(coorte, a) |>
  group_by(coorte) |>
  mutate(ci = 100 * (1 - cumprod(1 - h))) |>  # % que já se uniu até o fim da idade a
  ungroup()
write_csv(tabua, file.path(PASTA_SAIDA, "tab_pns05_tabua.csv"))

# "Antes de x anos" = unida até o fim da idade x - 1.
antes_de <- map(c(15, 16, 18, 20), function(x) {
  tabua |>
    filter(a == x - 1, coorte %in% COORTES) |>
    transmute(coorte, antes_de = x,
              tabua = if_else(em_risco >= MINIMO_EM_RISCO, ci, NA_real_), em_risco)
}) |>
  list_rbind()

# Comparação: a conta das figuras antigas, só entre quem já se uniu (enviesada).
so_entre_unidas <- map(c(16, 18), function(x) {
  pns_2019 |>
    filter(coorte %in% COORTES, !is.na(inicio)) |>
    group_by(coorte) |>
    summarise(ingenuo_entre_unidas = 100 * weighted.mean(inicio < x, w), .groups = "drop") |>
    mutate(antes_de = x)
}) |>
  list_rbind()

por_coorte <- antes_de |>
  left_join(so_entre_unidas, by = c("coorte", "antes_de")) |>
  arrange(coorte, antes_de)
write_csv(por_coorte, file.path(PASTA_SAIDA, "tab_pns05_coorte.csv"))

# Mediana: idade em que a incidência acumulada passa de 50%, interpolada.
media_entre_unidas <- pns_2019 |>
  filter(!is.na(inicio)) |>
  group_by(coorte) |>
  summarise(media_entre_unidas = weighted.mean(inicio, w), .groups = "drop")

mediana <- tabua |>
  filter(coorte %in% COORTES, em_risco >= MINIMO_EM_RISCO) |>
  group_by(coorte) |>
  summarise(mediana = {
    i <- which(ci >= 50)[1]
    ci_anterior <- c(0, ci)[i]
    if (is.na(i)) NA_real_ else a[i] + 1 - (ci[i] - 50) / (ci[i] - ci_anterior)
  }, .groups = "drop") |>
  left_join(media_entre_unidas, by = "coorte")
write_csv(mediana, file.path(PASTA_SAIDA, "tab_pns05_mediana.csv"))

# "Não sabe" por coorte, entre as que já se uniram.
memoria <- pns_2019 |>
  filter(coorte %in% COORTES, !is.na(inicio) | nao_sabe) |>
  group_by(coorte) |>
  summarise(nao_sabe = 100 * weighted.mean(nao_sabe, w), n = n(), .groups = "drop") |>
  arrange(coorte)
write_csv(memoria, file.path(PASTA_SAIDA, "tab_pns05_memoria.csv"))


# 3. ODS 5.3.1: mulheres de 20-24 anos unidas antes dos 15, 16 e 18 ----

mulheres_20_24 <- pns_2019 |>
  filter(between(idade, 20L, 24L), !nao_sabe) |>
  mutate(
    antes15 = as.integer(!is.na(inicio) & inicio < 15),
    antes16 = as.integer(!is.na(inicio) & inicio < 16),
    antes18 = as.integer(!is.na(inicio) & inicio < 18),
    Brazil  = "Brazil",
    Region  = regiao,
    Race    = raca
  )

# Indicador para cada categoria de um corte ("Brazil", "Region" ou "Race").
ods_por_corte <- function(corte) {
  mulheres_20_24 |>
    group_by(grupo = .data[[corte]]) |>
    summarise(
      p15 = proporcao_kish(antes15, w)$est, se15 = proporcao_kish(antes15, w)$se,
      p16 = proporcao_kish(antes16, w)$est, se16 = proporcao_kish(antes16, w)$se,
      p18 = proporcao_kish(antes18, w)$est, se18 = proporcao_kish(antes18, w)$se,
      n = n(),
      .groups = "drop"
    ) |>
    rename(antes15 = p15, antes16 = p16, antes18 = p18) |>
    arrange(grupo) |>
    mutate(corte = corte, .before = 1)
}
ods <- map(c("Brazil", "Region", "Race"), ods_por_corte) |> list_rbind()
write_csv(ods, file.path(PASTA_SAIDA, "tab_pns05_ods.csv"))


# 4. Idade de início entre as unidas antes dos 18 (mulheres de 18-24) ----

idade_inicio <- pns_2019 |>
  filter(between(idade, 18L, 24L), !is.na(inicio), inicio < 18) |>
  group_by(idade_inicio = pmax(inicio, 13)) |>
  summarise(n = n(), w = sum(w), .groups = "drop") |>
  arrange(idade_inicio) |>
  mutate(pct = 100 * w / sum(w))
write_csv(idade_inicio, file.path(PASTA_SAIDA, "tab_pns05_dist.csv"))


# Conferência no console ----

message("\nUnião atual 13-18 (%):")
uniao_atual |>
  select(idade, medida, est) |>
  pivot_wider(names_from = medida, values_from = est) |>
  mutate(across(-idade, \(x) round(x, 2))) |>
  print(width = Inf)
message("\nODS 5.3.1, mulheres de 20-24 (%):")
ods |>
  mutate(across(where(is.double), \(x) round(x, 1))) |>
  print(width = Inf)


# Figuras ----

tema <- tema_artigo(legenda_embaixo = TRUE) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
copiar <- PASTA_SAIDA == OUT_DIR

coortes_figura <- por_coorte |>
  filter(antes_de %in% c(16, 18)) |>
  pivot_longer(c(tabua, ingenuo_entre_unidas), names_to = "variable", values_to = "value") |>
  mutate(
    painel   = paste("Before", antes_de),
    variable = if_else(variable == "tabua", "All women (life table)", "Only women already in union")
  ) |>
  filter(!is.na(value))

grafico_coortes <- ggplot(coortes_figura, aes(coorte, value, colour = variable, group = variable)) +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1.3) +
  facet_wrap(~ painel, scales = "free_y") +
  expand_limits(y = 0) +
  scale_colour_manual(values = c("#2a78d6", "grey55")) +
  labs(x = "Birth cohort", y = "Women who started a first union (%)") +
  tema
salvar_figura(grafico_coortes, "fig_pns_cohort_lifetable", altura = 9, pasta = PASTA_SAIDA,
              copiar_overleaf = copiar)

ods_figura <- ods |>
  filter(corte != "Brazil") |>
  mutate(
    grupo = factor(grupo, c(REGIOES, "White", "Black or brown", "Other")),
    corte = factor(corte, c("Region", "Race"))
  )
media_brasil <- ods$antes18[ods$corte == "Brazil"]

grafico_ods <- ggplot(ods_figura, aes(grupo, antes18)) +
  geom_col(fill = "#2a78d6", width = 0.6) +
  geom_errorbar(aes(ymin = antes18 - 1.96 * se18, ymax = antes18 + 1.96 * se18),
                width = 0.15, linewidth = 0.3) +
  geom_hline(yintercept = media_brasil, linetype = "dashed", linewidth = 0.3) +
  facet_grid(~ corte, scales = "free_x", space = "free_x") +
  labs(x = NULL, y = "Women aged 20-24 in union before 18 (%)") +
  tema
salvar_figura(grafico_ods, "fig_pns_sdg", altura = 8, pasta = PASTA_SAIDA, copiar_overleaf = copiar)

message("\npns_05_descritivas.R concluído.")
