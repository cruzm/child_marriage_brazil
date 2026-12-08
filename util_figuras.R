# =============================================================================
# util_figuras.R: aparência e gravação das figuras do relatório
# =============================================================================
# Carregado pelo 00_setup.R. Todas as figuras seguem o mesmo padrão: fonte com
# serifa, 16 cm de largura, PDF (vetorial, para o LaTeX) e PNG a 300 dpi.
#
#   grafico + tema_artigo()                       aparência padrão
#   salvar_figura(grafico, "fig_nome", altura = 8) grava PDF e PNG em OUT_DIR e
#                                                  copia para o Overleaf
# =============================================================================

# Pasta de figuras do Overleaf; nos testes, PASTA_FIGURAS_OVERLEAF aponta para outra.
PASTA_FIGURAS_OVERLEAF <- Sys.getenv("PASTA_FIGURAS_OVERLEAF",
                                     here::here("draft", "overleaf", "resultados", "figures"))

# Tema base. Ajustes de um gráfico específico vão depois: tema_artigo() + theme(...).
tema_artigo <- function(legenda_embaixo = FALSE) {
  tema <- ggplot2::theme_classic(base_size = 9, base_family = "serif") +
    ggplot2::theme(
      axis.line          = ggplot2::element_line(linewidth = 0.3, colour = "grey20"),
      axis.ticks         = ggplot2::element_line(linewidth = 0.3, colour = "grey20"),
      panel.grid.major.y = ggplot2::element_line(linewidth = 0.25, colour = "grey90"),
      strip.background   = ggplot2::element_blank(),
      strip.text         = ggplot2::element_text(face = "bold", hjust = 0)
    )
  if (legenda_embaixo) {
    tema <- tema + ggplot2::theme(legend.position = "bottom", legend.title = ggplot2::element_blank())
  }
  tema
}

# Grava o gráfico como <nome>.pdf e <nome>.png em `pasta`. Se a pasta de figuras
# do Overleaf existir, copia os dois arquivos para lá.
salvar_figura <- function(grafico, nome, altura, largura = 16, pasta = OUT_DIR,
                          copiar_overleaf = TRUE) {
  arquivo_pdf <- file.path(pasta, paste0(nome, ".pdf"))
  arquivo_png <- file.path(pasta, paste0(nome, ".png"))

  ggplot2::ggsave(arquivo_pdf, grafico, width = largura, height = altura,
                  units = "cm", device = grDevices::cairo_pdf)
  ggplot2::ggsave(arquivo_png, grafico, width = largura, height = altura,
                  units = "cm", dpi = 300, bg = "white")

  if (copiar_overleaf && dir.exists(PASTA_FIGURAS_OVERLEAF)) {
    file.copy(c(arquivo_pdf, arquivo_png), PASTA_FIGURAS_OVERLEAF, overwrite = TRUE)
  }
  invisible(c(arquivo_pdf, arquivo_png))
}
