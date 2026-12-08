# =============================================================================
# sinasc_08_tendencia_pre.R
# O degrau aos 16 anos, depois da lei, se desvia da reta que seguia antes?
# =============================================================================
#
# Usa só os degraus anuais do sinasc_07 (tab_sn07_anos.csv): o degrau aos 16
# em cada ano k relativo à lei (k = -7 a 5), com a mesma banda em todos os anos
# e amostras independentes entre anos. Não lê microdados; roda em segundos.
#
# Conta
#   Antes da lei (k = -7 a -1): degrau_k = a + b k + erro, mínimos quadrados
#     ponderados com pesos 1/se_k^2 e variância V(a, b) = (X'WX)^-1.
#   Depois da lei (k = 0 a 5): desvio_k = degrau_k - (a + b k), com variância
#     se_k^2 + x_k' V x_k (as amostras pós são independentes das pré).
#   Efeito médio: média dos desvios com pesos 1/se_k^2 normalizados; a
#     variância soma a parte amostral e a da reta projetada.
#   Comparação: a mesma conta com projeção constante (b = 0), a média pré-lei.
#   É a restrição de tendência linear de Rambachan e Roth (2023), com a
#   tendência estimada só antes da lei.
#
# Entradas  outputs/tab_sn07_anos.csv (sinasc_07)
# Saídas    outputs/tab_sn08_tendencia.csv, tab_sn08_anos.csv,
#           fig_sinasc_trend_proj.{pdf,png} (copiada para o Overleaf)
# Opções    SINASC08_ANOS (arquivo de entrada), SINASC08_OUT (pasta de saída)
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Parâmetros e dados ----

ARQUIVO_ANOS <- Sys.getenv("SINASC08_ANOS", file.path(OUT_DIR, "tab_sn07_anos.csv"))
PASTA_SAIDA  <- Sys.getenv("SINASC08_OUT", OUT_DIR)
DESFECHOS    <- c(casada = "Married", consensual = "Consensual union")

degraus <- read_csv(ARQUIVO_ANOS, show_col_types = FALSE)
stopifnot(!anyDuplicated(degraus[, c("desfecho", "ano_lei")]), all(degraus$se > 0))


# Projeção da reta pré-lei ----

# Matriz de regressores para os anos k: só constante, ou constante e k.
regressores <- function(k, com_tendencia) {
  if (com_tendencia) cbind(1, k) else matrix(1, length(k), 1)
}

# Ajusta a reta (ou a média) aos degraus pré-lei de um desfecho e devolve:
#   anos    degrau, projeção e desvio em cada ano, com erros-padrão
#   resumo  inclinação, ajuste pré-lei e efeito médio pós-lei (com e sem o ano 0)
projetar <- function(serie, com_tendencia = TRUE) {
  pre <- filter(serie, ano_lei < 0)
  X <- regressores(pre$ano_lei, com_tendencia)
  W <- diag(1 / pre$se^2)
  V <- solve(t(X) %*% W %*% X)
  coeficientes <- drop(V %*% t(X) %*% W %*% pre$degrau)
  qui2_pre <- sum((pre$degrau - drop(X %*% coeficientes))^2 / pre$se^2)

  X_todos <- regressores(serie$ano_lei, com_tendencia)
  anos <- serie |>
    mutate(
      proj      = drop(X_todos %*% coeficientes),
      se_proj   = sqrt(rowSums((X_todos %*% V) * X_todos)),
      desvio    = degrau - proj,
      se_desvio = sqrt(se^2 + se_proj^2)
    )

  # Média ponderada dos desvios nos anos k e seu erro-padrão.
  efeito_medio <- function(anos_k) {
    pos <- filter(anos, ano_lei %in% anos_k)
    peso <- (1 / pos$se^2) / sum(1 / pos$se^2)
    x_medio <- colSums(peso * regressores(pos$ano_lei, com_tendencia))
    c(est = sum(peso * pos$desvio),
      se  = sqrt(sum(peso^2 * pos$se^2) + drop(t(x_medio) %*% V %*% x_medio)))
  }
  todos_pos <- efeito_medio(0:5)
  sem_ano_0 <- efeito_medio(1:5)

  list(
    anos = select(anos, desfecho, ano_lei, degrau, se, proj, se_proj, desvio, se_desvio),
    resumo = tibble(
      projecao      = if (com_tendencia) "Linear pre-law trend" else "Constant (pre-law mean)",
      inclinacao    = if (com_tendencia) coeficientes[2] else NA_real_,
      se_inclinacao = if (com_tendencia) sqrt(V[2, 2]) else NA_real_,
      qui2_pre      = qui2_pre,
      gl_pre        = nrow(pre) - length(coeficientes),
      efeito        = todos_pos[["est"]],
      se            = todos_pos[["se"]],
      efeito_sem0   = sem_ano_0[["est"]],
      se_sem0       = sem_ano_0[["se"]]
    )
  )
}

serie_de <- function(desfecho_escolhido) {
  degraus |> filter(desfecho == desfecho_escolhido) |> arrange(ano_lei)
}


# Tabelas ----

tendencia <- map(names(DESFECHOS), function(y) {
  bind_rows(projetar(serie_de(y), TRUE)$resumo, projetar(serie_de(y), FALSE)$resumo) |>
    mutate(desfecho = y)
}) |>
  list_rbind() |>
  mutate(
    p            = 2 * pnorm(-abs(efeito / se)),
    p_sem0       = 2 * pnorm(-abs(efeito_sem0 / se_sem0)),
    p_inclinacao = 2 * pnorm(-abs(inclinacao / se_inclinacao)),
    p_qui2_pre   = pchisq(qui2_pre, gl_pre, lower.tail = FALSE)
  ) |>
  relocate(desfecho, projecao)
write_csv(tendencia, file.path(PASTA_SAIDA, "tab_sn08_tendencia.csv"))

por_ano <- map(names(DESFECHOS), \(y) projetar(serie_de(y), TRUE)$anos) |> list_rbind()
write_csv(por_ano, file.path(PASTA_SAIDA, "tab_sn08_anos.csv"))

message("\nTendência pré-lei projetada, em p.p. (inclinação em p.p. por ano):")
tendencia |>
  transmute(desfecho, projecao,
            inclinacao = 100 * inclinacao, se_incl = 100 * se_inclinacao, p_incl = p_inclinacao,
            efeito = 100 * efeito, se = 100 * se, p,
            sem0 = 100 * efeito_sem0, se_sem0 = 100 * se_sem0, p_sem0) |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  print(width = Inf)


# Figura ----

pontos <- por_ano |>
  mutate(
    desfecho = factor(DESFECHOS[desfecho], DESFECHOS),
    periodo  = factor(if_else(ano_lei < 0, "Before the law", "After the law"),
                      c("Before the law", "After the law"))
  )

grafico <- ggplot(pontos, aes(ano_lei)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_vline(xintercept = -0.5, linetype = "dashed", linewidth = 0.3) +
  geom_ribbon(aes(ymin = 100 * (proj - 1.96 * se_proj), ymax = 100 * (proj + 1.96 * se_proj)),
              fill = "grey85") +
  geom_line(aes(y = 100 * proj), linewidth = 0.4, colour = "grey40") +
  geom_errorbar(aes(ymin = 100 * (degrau - 1.96 * se), ymax = 100 * (degrau + 1.96 * se), colour = periodo),
                width = 0.15, linewidth = 0.3) +
  geom_point(aes(y = 100 * degrau, colour = periodo), size = 1.3) +
  scale_colour_manual(values = c("grey20", "#2a78d6")) +
  scale_x_continuous(breaks = sort(unique(pontos$ano_lei))) +
  facet_wrap(~ desfecho, scales = "free_y") +
  labs(x = "Years since the law (birth date)", y = "Jump at 16 (p.p.)") +
  tema_artigo(legenda_embaixo = TRUE)
salvar_figura(grafico, "fig_sinasc_trend_proj", altura = 8, pasta = PASTA_SAIDA)

message("\nsinasc_08_tendencia_pre.R concluído.")
