# =============================================================================
# sinasc_00_download.R
# Baixa os microdados do SINASC por UF e ano, do FTP do DATASUS
# =============================================================================
#
# O que baixa (dados públicos, arquivos .dbc)
#   Definitivos 2012-2022 da pasta NOV/DNRES (cerca de 1,8 GB) e 2023-2024 da
#   pasta 1996_/Dados/DNRES (cerca de 232 MB), que a NOV não tem. Os dois vão
#   para a mesma pasta local; o layout de 2024 é o mesmo de 2022 (61 colunas).
#   A 1996_ também tem versões reeditadas de 2013 e 2016, não usadas aqui.
#   Preliminares (2025 em diante) só com INCLUIR_PRELIM = TRUE, numa pasta
#   separada, porque ainda podem ser revisados.
#
# Pode rodar de novo: arquivos já baixados com o tamanho certo são pulados.
#
# Saídas    data/raw/sinasc/{definitivo,preliminar}/DNxxAAAA.dbc e inventario.csv
# Opções    SINASC_SIMULAR=1 (só lista o que seria baixado)
# =============================================================================

source(here::here("scripts", "00_setup.R"))


# Parâmetros ----


ANOS_DEF       <- 2012:2022     # pasta NOV/DNRES
ANOS_DEF_NOVOS <- 2023:2024     # pasta 1996_/Dados/DNRES
ANOS_PRELIM    <- 2025:2026     # em nov/2026, o FTP só tinha 2025 e 2026
INCLUIR_PRELIM <- FALSE
CONFERIR       <- TRUE          # lê cada arquivo depois de baixar
SIMULAR        <- Sys.getenv("SINASC_SIMULAR", "0") == "1"

FTP <- "ftp://ftp.datasus.gov.br/dissemin/publicos/SINASC/"
DIR <- here("data", "raw", "sinasc")
UFS <- c("AC","AL","AM","AP","BA","CE","DF","ES","GO","MA","MG","MS","MT","PA","PB",
         "PE","PI","PR","RJ","RN","RO","RR","RS","SC","SE","SP","TO")

# Listagem ----

listar <- function(pasta) {
  txt <- rawToChar(curl::curl_fetch_memory(paste0(FTP, pasta))$content)
  l <- strsplit(txt, "\r?\n")[[1]]
  p <- strsplit(trimws(l[nzchar(l)]), "\\s+")
  tibble(arquivo = vapply(p, function(x) x[length(x)], ""),
         bytes   = vapply(p, function(x) as.numeric(x[length(x) - 1]), 0))
}

alvo <- function(pasta, anos, destino) {
  # alguns anos vêm com extensão .DBC, em maiúsculas
  esperado <- tidyr::crossing(uf = UFS, ano = anos) |> mutate(arquivo = sprintf("DN%s%d.dbc", uf, ano))
  ftp <- listar(pasta) |> transmute(arquivo = sub("\\.dbc$", ".dbc", arquivo, ignore.case = TRUE), nome_ftp = arquivo, bytes)
  esperado |>
    left_join(ftp, by = "arquivo") |>
    mutate(url = paste0(FTP, pasta, nome_ftp), destino = file.path(destino, arquivo))
}

lista <- bind_rows(alvo("NOV/DNRES/", ANOS_DEF, file.path(DIR, "definitivo")),
                   alvo("1996_/Dados/DNRES/", ANOS_DEF_NOVOS, file.path(DIR, "definitivo")))
if (INCLUIR_PRELIM) lista <- bind_rows(lista, alvo("PRELIM/DNRES/", ANOS_PRELIM, file.path(DIR, "preliminar")))

faltam_ftp <- lista |> filter(is.na(bytes))
if (nrow(faltam_ftp)) message("Não estão no FTP: ", paste(faltam_ftp$arquivo, collapse = ", "))
lista <- lista |> filter(!is.na(bytes))
message(sprintf("%d arquivos, %.0f MB no total.", nrow(lista), sum(lista$bytes) / 2^20))

# Download ----

baixar <- function(url, destino, bytes, tentativas = 3) {
  if (file.exists(destino) && file.size(destino) == bytes) return("já existia")
  for (k in seq_len(tentativas)) {
    ok <- tryCatch({ curl::curl_download(url, destino, quiet = TRUE); TRUE }, error = function(e) FALSE)
    if (ok && file.size(destino) == bytes) return("baixado")
    Sys.sleep(5 * k)
  }
  if (file.exists(destino)) file.remove(destino)
  "falhou"
}

if (SIMULAR) {
  print(lista |> group_by(ano) |> summarise(arquivos = n(), MB = round(sum(bytes) / 2^20)), n = 30)
  message("Simulação: nada foi baixado.")
} else {
  for (d in unique(dirname(lista$destino))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  lista$status <- NA_character_
  for (i in seq_len(nrow(lista))) {
    lista$status[i] <- baixar(lista$url[i], lista$destino[i], lista$bytes[i])
    message(sprintf("[%d/%d] %s: %s", i, nrow(lista), lista$arquivo[i], lista$status[i]))
  }

  # Conferência ----

  lista$linhas <- NA_integer_
  if (CONFERIR) for (i in which(lista$status != "falhou")) {
    d <- tryCatch(datasusr::read_datasus_dbc(lista$destino[i], select = "IDADEMAE", guess_types = FALSE, verbose = FALSE),
                  error = function(e) NULL)
    lista$linhas[i] <- if (is.null(d)) NA_integer_ else nrow(d)
  }
  write.csv(lista |> select(uf, ano, arquivo, bytes, status, linhas), file.path(DIR, "inventario.csv"), row.names = FALSE)

  message("\nNascimentos por ano:")
  print(lista |> group_by(ano) |> summarise(arquivos = n(), falhas = sum(status == "falhou"),
                                            nao_lidos = sum(is.na(linhas) & status != "falhou"),
                                            nascimentos = sum(linhas, na.rm = TRUE)), n = 30)
  if (any(lista$status == "falhou")) message("Há falhas: rode o script de novo para tentar só esses arquivos.")
}

message("\nsinasc_00_download.R concluído.")
