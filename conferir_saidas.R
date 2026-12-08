# =============================================================================
# conferir_saidas.R: as tabelas novas batem com as antigas?
# =============================================================================
# Compara cada tab_*.csv de outputs/ com o arquivo de mesmo nome numa pasta de
# referência (por padrão, PIBIC/outputs, onde estão as saídas anteriores à
# reorganização de 2026-12). Números são comparados com tolerância relativa de
# 1e-8, porque mudar a ordem das linhas ou o formato de gravação muda os
# últimos dígitos sem mudar o resultado.
#
# Uso, a partir da raiz do projeto:
#   Rscript scripts/conferir_saidas.R                     # todas as tabelas
#   Rscript scripts/conferir_saidas.R PIBIC/outputs tab_rc02   # só as que começam assim
# Resultado no console e em outputs/conferencia_saidas.csv.
# =============================================================================

library(dplyr)
library(readr)

argumentos <- commandArgs(trailingOnly = TRUE)
PASTA_REFERENCIA <- if (length(argumentos) >= 1) argumentos[1] else here::here("PIBIC", "outputs")
PREFIXO          <- if (length(argumentos) >= 2) argumentos[2] else "tab_"
PASTA_NOVA       <- Sys.getenv("OUT_DIR", here::here("outputs"))
TOLERANCIA       <- 1e-8

# Compara duas tabelas e devolve "igual", "igual (tolerância)" ou a diferença.
comparar_tabelas <- function(nova, antiga) {
  if (!identical(dim(nova), dim(antiga))) {
    return(sprintf("dimensões diferentes: %s vs %s",
                   paste(dim(nova), collapse = "x"), paste(dim(antiga), collapse = "x")))
  }
  if (!identical(names(nova), names(antiga))) return("colunas diferentes")

  problemas <- character()
  maior_diferenca <- 0
  for (coluna in names(nova)) {
    x <- nova[[coluna]]
    y <- antiga[[coluna]]
    if (is.numeric(x) && is.numeric(y)) {
      if (!identical(is.na(x), is.na(y))) {
        problemas <- c(problemas, paste(coluna, "(NAs)"))
        next
      }
      escala <- pmax(abs(x), abs(y), 1e-12)
      relativa <- max(abs(x - y) / escala, 0, na.rm = TRUE)
      maior_diferenca <- max(maior_diferenca, relativa)
      if (relativa > TOLERANCIA) problemas <- c(problemas, sprintf("%s (dif. rel. %.1e)", coluna, relativa))
    } else if (!identical(as.character(x), as.character(y))) {
      problemas <- c(problemas, coluna)
    }
  }
  if (length(problemas)) return(paste("difere em:", paste(problemas, collapse = ", ")))
  if (maior_diferenca == 0) "igual" else sprintf("igual (tolerância; maior dif. rel. %.1e)", maior_diferenca)
}

ler <- function(arquivo) read_csv(arquivo, show_col_types = FALSE, guess_max = 1e5, na = c("", "NA"))

arquivos <- list.files(PASTA_NOVA, pattern = paste0("^", PREFIXO, ".*\\.csv$"))

conferencia <- tibble(arquivo = arquivos) |>
  rowwise() |>
  mutate(resultado = {
    antigo <- file.path(PASTA_REFERENCIA, arquivo)
    if (!file.exists(antigo)) "sem referência" else comparar_tabelas(ler(file.path(PASTA_NOVA, arquivo)), ler(antigo))
  }) |>
  ungroup()

write_csv(conferencia, file.path(PASTA_NOVA, "conferencia_saidas.csv"))
print(count(conferencia, situacao = sub(":.*| \\(.*", "", resultado)))
print(filter(conferencia, !startsWith(resultado, "igual")), n = Inf)
