# =============================================================================
# util_censo.R: peças comuns dos modelos regionais do Censo
# =============================================================================
# ler_parquet_2000(colunas)          colunas da amostra do Censo 2000 (censobr)
# colapsar_celulas(dados, desfechos) médias ponderadas por microrregião x idade x ano
# ajustar_modelo(formula, dados, familia)  LPM (feols) ou Poisson (fepois),
#                                    peso = peso, erro agrupado por "regiao"
# contrastes_periodos(modelo, nome_00, nome_22)  coeficientes de 2000 e 2022
#                                    (ref. 2010), mudanças por período e excesso
# marcas_idade(idade_ref), EIXO_IDADE, tema_censo()   elementos das figuras
# =============================================================================

# Lê colunas do parquet da amostra do Censo 2000 baixado pelo censobr.
ler_parquet_2000 <- function(colunas) {
  invisible(censobr::read_population(year = 2000, showProgress = FALSE))
  parquet <- list.files(censobr::get_censobr_cache_dir(), pattern = "^2000_population.*\\.parquet$",
                        recursive = TRUE, full.names = TRUE)
  if (length(parquet) == 0) stop("Parquet do Censo 2000 não encontrado no cache do censobr.")
  arrow::read_parquet(parquet[1], col_select = dplyr::all_of(colunas))
}

# Células microrregião x idade x ano: média ponderada de cada desfecho, soma dos
# pesos e número de pessoas. Os regressores dos modelos só variam nessas
# dimensões, então os coeficientes são os do modelo individual.
colapsar_celulas <- function(dados, desfechos = "em_uniao") {
  tabela <- data.table::as.data.table(dados)
  medias <- tabela[, c(lapply(.SD, function(y) sum(y * peso) / sum(peso)),
                       list(peso = sum(peso), n_ind = .N)),
                   by = c("cod_micro", "idade", "ano"), .SDcols = desfechos]
  as.data.frame(medias)
}

# LPM ou Poisson com peso e erro agrupado pela coluna "regiao". Devolve NULL
# (com aviso) se o ajuste falhar; guarda o número de pessoas em n_individuos.
ajustar_modelo <- function(formula, dados, familia, coluna_peso = "peso") {
  formula <- as.formula(formula)
  pesos <- as.formula(paste0("~", coluna_peso))
  modelo <- tryCatch(
    if (familia == "LPM") {
      fixest::feols(formula, data = dados, weights = pesos, cluster = ~regiao)
    } else {
      fixest::fepois(formula, data = dados, weights = pesos, cluster = ~regiao)
    },
    error = function(e) {
      warning("Falhou: ", deparse(formula), " | ", conditionMessage(e))
      NULL
    }
  )
  if (!is.null(modelo)) modelo$n_individuos <- sum(dados$n_ind)
  modelo
}

# A partir dos coeficientes de 2000 e de 2022 (referência 2010): os próprios
# coeficientes, a mudança 2000-2010 (-coef_2000), a mudança 2010-2022
# (coef_2022) e o excesso (coef_2022 + 1,2 coef_2000), que é a mudança
# 2010-2022 além da tendência 2000-2010 projetada por 12 anos.
contrastes_periodos <- function(modelo, nome_00, nome_22) {
  b <- coef(modelo)
  if (!(nome_00 %in% names(b)) || !(nome_22 %in% names(b))) return(NULL)
  V <- vcov(modelo)[c(nome_00, nome_22), c(nome_00, nome_22)]

  combinacoes <- list(
    coef_2000   = c(1, 0),
    coef_2022   = c(0, 1),
    mudanca_pre = c(-1, 0),
    mudanca_pos = c(0, 1),
    excesso     = c(1.2, 1)
  )
  purrr::imap(combinacoes, function(pesos, quantidade) {
    estimativa <- sum(pesos * b[c(nome_00, nome_22)])
    erro <- sqrt(drop(t(pesos) %*% V %*% pesos))
    tibble::tibble(quantidade = quantidade, estimativa = estimativa, erro_padrao = erro,
                   valor_p = 2 * pnorm(-abs(estimativa / erro)))
  }) |>
    purrr::list_rbind()
}

# Figuras por idade: faixas das idades expostas à lei em 2022 (13-18) e da
# exposição parcial (19), linha na idade de referência e no zero.
marcas_idade <- function(idade_ref = 20) {
  list(
    ggplot2::annotate("rect", xmin = 12.5, xmax = 18.5, ymin = -Inf, ymax = Inf, fill = "grey93"),
    ggplot2::annotate("rect", xmin = 18.5, xmax = 19.5, ymin = -Inf, ymax = Inf, fill = "grey97"),
    ggplot2::geom_vline(xintercept = idade_ref, linetype = "dashed", linewidth = 0.3, colour = "grey50"),
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40")
  )
}
EIXO_IDADE <- ggplot2::scale_x_continuous(breaks = 13:30, labels = function(x) ifelse(x %% 2 == 1, x, ""))

tema_censo <- function() {
  tema_artigo(legenda_embaixo = TRUE) +
    ggplot2::theme(axis.text = ggplot2::element_text(colour = "grey20"),
                   legend.key.width = ggplot2::unit(1.6, "lines"),
                   legend.margin = ggplot2::margin(0, 0, 0, 0))
}
