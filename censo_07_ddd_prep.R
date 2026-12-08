# =============================================================================
# censo_07_ddd_prep.R
# Painel individual dos Censos 2010 e 2022 para os modelos por intensidade
# =============================================================================
#
# Entradas  CSVs do Censo 2022 em CENSO2022_DIR (acesso restrito); Censo 2010 e
#           2000 (parquet do censobr); data/cache/painel_mun_taxas.rds (18);
#           mapa município-microrregião
# Saídas    data/cache/censo_ddd_painel_individual{,_13a22,_13a30}.rds e os
#           caches anuais censo_ddd_2010_cache*, censo_ddd_2022_cache*,
#           censo_ddd_2000_intensidade_cache.rds
# Opções    CENSO07_IDADE_MIN, CENSO07_IDADE_MAX, CENSO07_CACHE_OUT, CENSO07_PARQUET_2010
#
# Faixa etária (IDADE_MIN e IDADE_MAX, logo abaixo):
#   13-30  atual: 13-18 expostas, 19 coorte dividida, 20-30 não expostas
#   13-22  versão anterior (censo_18 a censo_21)
#   13-18  painel original, com os dois sexos (censo_08, 14, 15 e 16)
# Fora de 13-18 só ficam as meninas. Caches e painel levam a faixa no nome, para não
# sobrescrever o painel que os scripts antigos leem.
#
# Censo 2022 (CSV de pessoas): P0080 município (7 dígitos); P0111 peso; P0160 sexo;
#   P0181 idade; P0280 convivência (1 vive, 2 já viveu, 3 nunca);
#   P0290 natureza (1-3 casamento, 4 consensual).
# Censo 2010 (censobr): code_muni; V0010 peso (já na escala certa); V0601 sexo;
#   V6036 idade; V0637 convivência; V0639 natureza, com a mesma codificação.
#   Os ZIPs públicos só identificam município nas maiores cidades; o censobr traz o
#   crosswalk de área de ponderação para município.
# Outras: urbano (P0140, V1006); raca (P0210, V0606); renda_pc (D0360, V6531), em R$
#   correntes, então só compara dentro do ano; cod_micro (util_microrregiao.R).
#
# em_uniao: convivência == 1.
# Intensidade: RC 2012-2018 (14-15 anos) e Censo 2000 (prevalência 13-18).

source(here::here("scripts", "00_setup.R"))
source(here::here("scripts", "util_microrregiao.R"))
library(data.table)

# censobr (Censo 2010/2000) e arrow (leitura direta do parquet cacheado,
# ver comentário na seção 2 sobre por que não usar read_population()
# encadeado com collect()) só são checados quando as seções que os usam
# realmente rodam (não bloqueia quem só quer reler o cache já pronto).

# Faixa etária do painel 2010/2022 (ver cabeçalho). c(13L, 18L) reproduz o
# painel original, com os nomes de arquivo originais.
# Padrão 13-30 (painel principal). O run_all.R também roda 13-22 (censo_18) e
# 13-18 (censo_13) definindo CENSO07_IDADE_MIN e CENSO07_IDADE_MAX.
IDADE_MIN <- as.integer(Sys.getenv("CENSO07_IDADE_MIN", "13"))
IDADE_MAX <- as.integer(Sys.getenv("CENSO07_IDADE_MAX", "30"))
stopifnot(is.integer(IDADE_MIN), is.integer(IDADE_MAX), IDADE_MIN <= 16L, IDADE_MAX >= 16L)

SUFIXO_FAIXA <- if (IDADE_MIN == 13L && IDADE_MAX == 18L) "" else sprintf("_%da%d", IDADE_MIN, IDADE_MAX)
FAIXA_TXT    <- sprintf("%d-%d anos", IDADE_MIN, IDADE_MAX)

# Meninos só no painel original (13-18), onde serviam de placebo.
MANTER_MENINOS <- IDADE_MIN == 13L && IDADE_MAX == 18L
SEXOS          <- if (MANTER_MENINOS) 1:2 else 2L

# Pasta de saída dos caches (variável de ambiente só para teste em dados
# sintéticos; sem ela, CACHE_DIR). As entradas agregadas (painel_mun_taxas,
# intensidade do Censo 2000, mapa de microrregiões) continuam em CACHE_DIR.
CACHE_SAIDA <- Sys.getenv("CENSO07_CACHE_OUT", CACHE_DIR)

CACHE_DDD_2022  <- file.path(CACHE_SAIDA, sprintf("censo_ddd_2022_cache%s.rds", SUFIXO_FAIXA))
CACHE_DDD_2010  <- file.path(CACHE_SAIDA, sprintf("censo_ddd_2010_cache%s.rds", SUFIXO_FAIXA))
CACHE_DDD_PANEL <- file.path(CACHE_SAIDA, sprintf("censo_ddd_painel_individual%s.rds", SUFIXO_FAIXA))

# Colunas que todo cache anual precisa ter (as três últimas entraram com a
# faixa 13-30; caches antigos sem elas são refeitos).
COLS_CACHE <- c("natureza", "urbano", "raca", "renda_pc")

# Um cache só é reaproveitado se tiver as colunas acima E cobrir exatamente
# a faixa etária e os sexos pedidos.
cache_valido <- function(dados) {
  !is.null(dados) && all(COLS_CACHE %in% names(dados)) &&
    min(dados$idade) == IDADE_MIN && max(dados$idade) == IDADE_MAX &&
    setequal(unique(dados$sexo), SEXOS)
}

# Cor ou raça agrupada (mesma codificação em P0210 e V0606):
# 1 branca, 2 preta, 3 amarela, 4 parda, 5 indígena, 9 ignorada.
agrupar_raca <- function(codigo) {
  factor(case_when(codigo == 1L ~ "branca",
                   codigo %in% c(2L, 4L) ~ "preta_parda",
                   codigo %in% c(3L, 5L) ~ "outra",
                   TRUE ~ NA_character_),
         levels = c("branca", "preta_parda", "outra"))
}

# Datas que definem a exposição à lei no Censo 2022.
DATA_LEI      <- as.Date("2019-03-12")  # Lei 13.811/2019
DATA_REF_2022 <- as.Date("2022-07-31")  # data de referência do Censo 2022

# Fração da janela de risco (13 a 16 anos exatos, isto é, as idades 13-15)
# vivida sob a lei, para quem tem `idade` anos completos na data de
# referência de 2022. Supõe datas de nascimento uniformes dentro de cada
# idade e tira a média na coorte (grade de 1.000 pontos). Valores:
# 13-15 = 1,00; 16 = 0,94; 17 = 0,63; 18 = 0,30; 19 = 0,03; 20+ = 0.
# Definida pela idade; só tem sentido multiplicada por post (em 2010
# ninguém foi exposto).
exposicao_lei_por_idade <- function(idade, janela = c(13, 16)) {
  gap  <- as.numeric(DATA_REF_2022 - DATA_LEI) / 365.25
  grid <- (seq_len(1000) - 0.5) / 1000
  vapply(idade, function(a) {
    idade_na_lei <- a + grid - gap
    fracao <- (janela[2] - pmax(idade_na_lei, janela[1])) / diff(janela)
    mean(pmin(pmax(fracao, 0), 1))
  }, numeric(1))
}

# Censo 2022: extração por UF, com código de município ----

UFS_2022 <- c(11,12,13,14,15,16,17,21,22,23,24,25,26,27,28,29,
             31,32,33,35,41,42,43,50,51,52,53)

ler_censo2022_ddd_uf <- function(uf) {
  fp <- file.path(CENSO2022_DIR, as.character(uf), sprintf("Pessoas_%d_controlado.csv", uf))
  if (!file.exists(fp)) {
    warning(sprintf("Arquivo não encontrado para UF %d: %s", uf, fp))
    return(NULL)
  }
  fd <- file.path(CENSO2022_DIR, as.character(uf), sprintf("Domicilios_%d_controlado.csv", uf))
  message(sprintf("  UF %d: lendo...", uf))
  # P0040 microrregião (conferência), P0100 controle do domicílio, P0140
  # situação do domicílio, P0210 cor ou raça.
  dt <- tryCatch(
    fread(fp, sep = ";", select = c("P0040", "P0080", "P0100", "P0111", "P0140", "P0160", "P0181",
                                    "P0210", "P0280", "P0290"),
         encoding = "UTF-8", colClasses = "character", na.strings = c("", "NA")),
    error = function(e) { warning(sprintf("  UF %d falhou: %s", uf, e$message)); NULL }
  )
  if (is.null(dt)) return(NULL)
  # D0360: rendimento domiciliar per capita (R$), ligado pelo controle do domicílio.
  dom <- tryCatch(
    fread(fd, sep = ";", select = c("D0100", "D0360"), colClasses = "character", na.strings = c("", "NA")),
    error = function(e) { warning(sprintf("  UF %d (domicílios) falhou: %s", uf, e$message)); NULL }
  )
  if (is.null(dom)) return(NULL)
  dom <- unique(dom, by = "D0100")

  dt <- dt |>
    as_tibble() |>
    left_join(as_tibble(dom), by = c("P0100" = "D0100")) |>
    transmute(
      cod_mun   = suppressWarnings(as.integer(P0080)),
      cod_micro_p0040 = suppressWarnings(as.integer(P0040)),
      peso      = suppressWarnings(as.numeric(P0111)),
      sexo      = suppressWarnings(as.integer(P0160)),
      idade     = suppressWarnings(as.integer(P0181)),
      conviv    = suppressWarnings(as.integer(P0280)),
      natureza  = suppressWarnings(as.integer(P0290)),
      urbano    = as.integer(suppressWarnings(as.integer(P0140)) == 1L),
      raca      = agrupar_raca(suppressWarnings(as.integer(P0210))),
      renda_pc  = suppressWarnings(as.numeric(D0360))
    ) |>
    filter(!is.na(peso), !is.na(idade), idade >= IDADE_MIN, idade <= IDADE_MAX,
          sexo %in% SEXOS, !is.na(cod_mun)) |>
    mutate(em_uniao = as.integer(conviv == 1L),
          ano = 2022L)

  message(sprintf("  UF %d: %d pessoas de %s.", uf, nrow(dt), FAIXA_TXT))
  dt
}

censo_ddd_2022 <- if (file.exists(CACHE_DDD_2022)) readRDS(CACHE_DDD_2022) else NULL
if (!is.null(censo_ddd_2022) && !cache_valido(censo_ddd_2022)) {
  message("Cache DDD 2022 sem as colunas atuais ou com outra faixa etária/sexo -- refazendo a leitura dos CSVs...")
  censo_ddd_2022 <- NULL
}
if (!is.null(censo_ddd_2022)) {
  message("Carregando cache DDD Censo 2022...")
  # (cache já carregado acima)
} else {
  # Confere as 27 UFs ANTES de ler: ler_censo2022_ddd_uf() só emite warning
  # quando falta um arquivo, e o painel sairia incompleto sem ninguém
  # perceber (ex.: cópia dos microdados ainda em andamento).
  arquivos_2022 <- file.path(CENSO2022_DIR, UFS_2022, sprintf("Pessoas_%d_controlado.csv", UFS_2022))
  arquivos_dom  <- file.path(CENSO2022_DIR, UFS_2022, sprintf("Domicilios_%d_controlado.csv", UFS_2022))
  faltando <- UFS_2022[!file.exists(arquivos_2022) | !file.exists(arquivos_dom)]
  if (length(faltando) > 0)
    stop(sprintf("Faltam os microdados do Censo 2022 de %d UF(s): %s\nPasta lida (CENSO2022_DIR): %s\nConfira se a cópia terminou e se o .Renviron aponta para a pasta certa (reinicie o R depois de editar).",
                 length(faltando), paste(faltando, collapse = ", "), CENSO2022_DIR))

  message(sprintf("Lendo Censo 2022 por UF para o painel DDD (%s; sexos: %s)...",
                  FAIXA_TXT, paste(SEXOS, collapse = ",")))
  lista <- purrr::map(UFS_2022, ler_censo2022_ddd_uf)
  falhas <- UFS_2022[vapply(lista, is.null, logical(1))]
  if (length(falhas) > 0)
    stop(sprintf("Leitura falhou para a(s) UF(s): %s (ver warnings acima). Arquivo corrompido ou cópia incompleta?",
                 paste(falhas, collapse = ", ")))
  censo_ddd_2022 <- bind_rows(Filter(Negate(is.null), lista))
  saveRDS(censo_ddd_2022, CACHE_DDD_2022, compress = "xz")
  message(sprintf("Cache salvo: %d linhas.", nrow(censo_ddd_2022)))
}

message(sprintf("Censo 2022 DDD: %d linhas | %d municípios distintos",
                nrow(censo_ddd_2022), n_distinct(censo_ddd_2022$cod_mun)))

# Censo 2010: via censobr::read_population() (município já harmonizado) ----

censo_ddd_2010 <- if (file.exists(CACHE_DDD_2010)) readRDS(CACHE_DDD_2010) else NULL
if (!is.null(censo_ddd_2010) && !cache_valido(censo_ddd_2010)) {
  message("Cache DDD 2010 sem as colunas atuais ou com outra faixa etária/sexo -- refazendo a leitura do parquet...")
  censo_ddd_2010 <- NULL
}
if (!is.null(censo_ddd_2010)) {
  message("Carregando cache DDD Censo 2010...")
  # (cache já carregado acima)
} else {
  if (!requireNamespace("censobr", quietly = TRUE))
    stop("Pacote censobr não instalado. Rode install.packages('censobr') primeiro.")

  # NÃO usar censobr::read_population(year, ...) |> dplyr::collect() aqui --
  # esse collect() trava com "NotImplemented: Call to R (...) from a non-R
  # thread from an unsupported context" (bug conhecido do pacote arrow,
  # github.com/apache/arrow/issues/37302, ainda não corrigido em versões
  # recentes -- não é bug do censobr nem foi resolvido trocando
  # showProgress ou options(arrow.use_threads)). Contorno: deixa
  # read_population() garantir que o parquet está baixado/cacheado (sem
  # coletar o resultado), depois lê o parquet cacheado direto com
  # arrow::read_parquet() -- um caminho de leitura simples que não passa
  # pelo mecanismo de Dataset/duckdb que trava. col_select evita estourar
  # memória lendo as ~250 colunas do arquivo completo do Brasil quando só
  # precisamos de 5.
  # CENSO07_PARQUET_2010 só para teste em dados sintéticos.
  parquet_2010 <- Sys.getenv("CENSO07_PARQUET_2010", "")
  if (!nzchar(parquet_2010)) {
    message("Lendo Censo 2010 via censobr (baixa/cacheia na primeira vez, se necessário)...")
    invisible(censobr::read_population(year = 2010, showProgress = FALSE))

    cache_dir_censobr <- censobr::get_censobr_cache_dir()
    parquet_2010 <- list.files(cache_dir_censobr, pattern = "^2010_population.*\\.parquet$",
                               recursive = TRUE, full.names = TRUE)
    if (length(parquet_2010) == 0)
      stop("Parquet do Censo 2010 não encontrado no cache do censobr (", cache_dir_censobr,
          ") mesmo após read_population(). Rode manualmente censobr::read_population(2010) e confira o erro.")
  }

  # V1006 situação do domicílio, V6531 rendimento domiciliar per capita (R$),
  # V0606 cor ou raça.
  message(sprintf("  Lendo parquet direto: %s", parquet_2010[1]))
  pop_2010 <- arrow::read_parquet(
    parquet_2010[1],
    col_select = c("code_muni", "V0010", "V0601", "V6036", "V0637", "V0639", "V1006", "V6531", "V0606")
  )

  censo_ddd_2010 <- pop_2010 |>
    transmute(
      cod_mun  = suppressWarnings(as.integer(code_muni)),
      peso     = suppressWarnings(as.numeric(V0010)),
      sexo     = suppressWarnings(as.integer(V0601)),
      idade    = suppressWarnings(as.integer(V6036)),
      conviv   = suppressWarnings(as.integer(V0637)),
      natureza = suppressWarnings(as.integer(V0639)),
      urbano   = as.integer(suppressWarnings(as.integer(V1006)) == 1L),
      raca     = agrupar_raca(suppressWarnings(as.integer(V0606))),
      renda_pc = suppressWarnings(as.numeric(V6531))
    ) |>
    filter(!is.na(peso), !is.na(idade), idade >= IDADE_MIN, idade <= IDADE_MAX,
          sexo %in% SEXOS, !is.na(cod_mun)) |>
    mutate(em_uniao = as.integer(conviv == 1L), ano = 2010L) |>
    select(cod_mun, peso, sexo, idade, em_uniao, natureza, urbano, raca, renda_pc, ano)
  rm(pop_2010); invisible(gc())

  saveRDS(censo_ddd_2010, CACHE_DDD_2010, compress = "xz")
  message(sprintf("Cache salvo: %d linhas.", nrow(censo_ddd_2010)))
}

message(sprintf("Censo 2010 DDD: %d linhas | %d municípios distintos",
                nrow(censo_ddd_2010), n_distinct(censo_ddd_2010$cod_mun)))

# Intensidade regional: RC 2012-2018, agregado por UF (não município) ----
# taxa_rc_10k só existe a partir de 2012 (denominador populacional do painel
# municipal não cobre 2003-2011 -- mesmo motivo por trás de PNADC_YEARS em
# 00_setup.R). A janela pré-lei usável é 2012-2018 (2019 já é o ano da lei,
# fora por segurança), confirmado empiricamente antes de escrever este bloco.
#
# POR QUE POR UF, NÃO POR MUNICÍPIO: censo_10_diagnostico_ruido_rc.R achou
# que 92,4% dos municípios têm 0-2 casamentos formais (14-15 anos) somados
# nos 7 anos inteiros de 2012-2018 -- uma "taxa" calculada com 0-2 eventos
# não é sinal, é ruído de amostra pequena. Isso também explica a correlação
# ~0 encontrada em censo_09_diagnostico_intensidades.R entre esta
# intensidade e a do Censo 2000: erro de medida no RC atenua o beta4 dessa
# fonte na direção de zero (clássico viés de atenuação por erro de medida),
# não uma discordância real sobre o conceito de intensidade.
# Agregando por UF (27 unidades) em vez de município (~5.500), cada UF tem
# casamentos suficientes pra a taxa significar alguma coisa de verdade.
#
# A taxa é recalculada a partir da SOMA de casamentos e população por UF-ano
# (não a média das taxas municipais já calculadas) -- é o jeito
# estatisticamente correto de agregar uma razão: soma os numeradores, soma
# os denominadores, divide no final. Fazer média das taxas municipais
# manteria distorcido o peso de municípios pequenos e ruidosos.
#
# CORREÇÃO já feita antes: painel_mun_taxas.rds tem várias linhas por
# cod_mun-ano, uma por grupo_etario (14-15, 15-16, 16-17, 17-18, 15, 16, 17
# -- ver 17_painel_mun_pop_denom.R). Usa-se aqui só "14-15" -- grupo mais
# próximo do "Menor_i" do DDD (13-15) e já usado como referência de
# intensidade de casamento infantil no resto do projeto.

PAINEL_MUN_TAXAS <- file.path(CACHE_DIR, "painel_mun_taxas.rds")
if (!file.exists(PAINEL_MUN_TAXAS))
  stop("painel_mun_taxas.rds não encontrado. Rode 18_painel_mun_taxas.R primeiro.")

painel_mun_taxas <- readRDS(PAINEL_MUN_TAXAS)

# uf em painel_mun_taxas.rds é a sigla de 2 letras (ex.: "RO"), não o
# código numérico -- confirmado direto nos dados (ex.: cod_mun 1100015 =
# Alta Floresta D'Oeste, uf = "RO").
intensidade_rc_uf <- painel_mun_taxas |>
  filter(ano >= 2012, ano <= 2018, grupo_etario == "14-15") |>
  group_by(uf, ano) |>
  summarise(
    casamentos_ano = sum(n_casamentos, na.rm = TRUE),
    pop_ano        = sum(pop_estimada, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(pop_ano > 0) |>
  mutate(taxa_uf_10k_ano = casamentos_ano / pop_ano * 10000) |>
  group_by(uf) |>
  summarise(intensidade_rc = mean(taxa_uf_10k_ano, na.rm = TRUE), .groups = "drop") |>
  mutate(intensidade_rc_z = as.numeric(scale(intensidade_rc)))

message(sprintf("Intensidade RC: %d UFs com taxa média 2012-2018 (grupo 14-15) calculada.",
                nrow(intensidade_rc_uf)))

# Intensidade regional: fonte alternativa: Censo 2000 (mesmo município) ----
# Fonte alternativa à intensidade via RC, para robustez (ver documento
# metodológico). O RC só registra casamento FORMAL -- a intensidade
# construída a partir dele pode estar confundida com a qualidade/cobertura
# do cartório em cada município, não só com a prática real de união.
#
# O Censo 2000 tem a MESMA estrutura de pergunta de nupcialidade que 2010 e
# 2022 (confirmado no layout oficial -- ver "LE PESSOAS.sas" do pacote de
# documentação do Censo 2000):
#   V4752 -- idade calculada em anos completos. ATENÇÃO: a documentação SAS
#            original ("LE PESSOAS.sas") diz "V4572" -- provavelmente dígitos
#            trocados/erro de transcrição na documentação de 2015, porque
#            essa coluna não existe no parquet real do censobr. Confirmado
#            empiricamente testando várias colunas candidatas: V4752 tem
#            131 valores distintos, mediana 24, máximo 130 -- distribuição
#            de idade plausível; a coluna seguinte na mesma sequência,
#            V4754, tem exatamente 12 valores distintos (0-11), batendo com
#            "idade em meses, só para menores de 1 ano" da documentação.
#   P001  -- peso amostral
#   V0436 -- vive em companhia de cônjuge/companheiro (1=Sim, 2=Não mas
#            viveu, 3=Nunca viveu) -- idêntica a V0637 (2010) / P0280 (2022)
#   V0437 -- natureza da última união (1-3=formal, 4=união consensual,
#            5=nunca viveu) -- idêntica a V0639 (2010) / P0290 (2022)
# Granularidade de município confirmada empiricamente via censobr (mesmo
# crosswalk área-de-ponderação -> município usado para 2010): Acre (22
# municípios reais) retornou exatamente 22 code_muni distintos para 2000.
#
# Constrói a prevalência de em_uniao entre meninas de 13-18 anos por
# município no Censo 2000 -- a mesma faixa etária e definição usada no
# outcome de 2010/2022, mas numa onda bem anterior à lei (19 anos antes) e
# numa fonte de dados independente do RC.

CACHE_DDD_2000 <- file.path(CACHE_DIR, "censo_ddd_2000_intensidade_cache.rds")

if (file.exists(CACHE_DDD_2000)) {
  message("Carregando cache de intensidade Censo 2000...")
  intensidade_censo2000 <- readRDS(CACHE_DDD_2000)
} else {
  if (!requireNamespace("censobr", quietly = TRUE))
    stop("Pacote censobr não instalado. Rode install.packages('censobr') primeiro.")

  # Mesmo contorno da seção do Censo 2010 acima (ver comentário lá para a
  # causa exata do erro do arrow) -- lê o parquet cacheado direto em vez de
  # usar censobr::read_population() |> collect().
  message("Lendo Censo 2000 via censobr (baixa/cacheia na primeira vez, se necessário)...")
  invisible(censobr::read_population(year = 2000, showProgress = FALSE))

  cache_dir_censobr <- censobr::get_censobr_cache_dir()
  parquet_2000 <- list.files(cache_dir_censobr, pattern = "^2000_population.*\\.parquet$",
                             recursive = TRUE, full.names = TRUE)
  if (length(parquet_2000) == 0)
    stop("Parquet do Censo 2000 não encontrado no cache do censobr (", cache_dir_censobr,
        ") mesmo após read_population(). Rode manualmente censobr::read_population(2000) e confira o erro.")

  message(sprintf("  Lendo parquet direto: %s", parquet_2000[1]))
  pop_2000 <- arrow::read_parquet(
    parquet_2000[1],
    col_select = c("code_muni", "P001", "V0401", "V4752", "V0436")
  )

  intensidade_censo2000 <- pop_2000 |>
    transmute(
      cod_mun = suppressWarnings(as.integer(code_muni)),
      peso    = suppressWarnings(as.numeric(P001)),
      sexo    = suppressWarnings(as.integer(V0401)),
      idade   = suppressWarnings(as.integer(V4752)),
      conviv  = suppressWarnings(as.integer(V0436))
    ) |>
    filter(sexo == 2L, !is.na(peso), !is.na(idade), idade >= 13L, idade <= 18L, !is.na(cod_mun)) |>
    mutate(em_uniao_2000 = as.integer(conviv == 1L)) |>
    group_by(cod_mun) |>
    summarise(intensidade_censo2000 = weighted.mean(em_uniao_2000, peso, na.rm = TRUE) * 100,
             .groups = "drop") |>
    mutate(intensidade_censo2000_z = as.numeric(scale(intensidade_censo2000)))

  saveRDS(intensidade_censo2000, CACHE_DDD_2000, compress = "xz")
}

message(sprintf("Intensidade Censo 2000: %d municípios com prevalência calculada.",
                nrow(intensidade_censo2000)))

# Painel final: empilha 2010+2022, cruza com as duas intensidades, cria eixos do DDD ----
# intensidade_rc_z agora é por UF (ver seção 3) -- precisa derivar a UF de
# cada linha a partir do cod_mun (2 primeiros dígitos do código IBGE de 7
# dígitos) antes de cruzar. intensidade_censo2000_z continua por município
# (não tem o problema de amostra pequena do RC -- vem de prevalência entre
# uma população bem maior, não de contagem rara de registro administrativo).
#
# Usa left_join (não inner_join) nas duas fontes: pode faltar intensidade
# de uma fonte e não da outra; censo_08_ddd_regressao.R filtra NAs na hora
# de rodar cada especificação.

# Fração de exposição calculada uma vez por idade (a função usa uma grade de
# 1.000 pontos; aplicá-la linha a linha em milhões de linhas seria lento).
lookup_exposicao <- tibble(idade = IDADE_MIN:IDADE_MAX) |>
  mutate(exposicao_lei = exposicao_lei_por_idade(idade))

# Microrregião pela tabela do IBGE (mesma definição em 2010 e 2022).
mapa_micro <- carregar_mapa_microrregiao()

censo_ddd_painel <- bind_rows(censo_ddd_2010, censo_ddd_2022) |>
  mutate(uf = uf_to_sigla(substr(as.character(cod_mun), 1, 2))) |>
  left_join(mapa_micro |> select(cod_mun, cod_micro), by = "cod_mun") |>
  left_join(intensidade_rc_uf,     by = "uf") |>
  left_join(intensidade_censo2000, by = "cod_mun") |>
  mutate(
    # natureza: 1-3 = casamento (civil e/ou religioso), 4 = união consensual;
    # só preenchida para quem vive em união (conviv == 1). formal + informal
    # = em_uniao quando natureza está preenchida (conferido abaixo).
    em_uniao_formal   = as.integer(em_uniao == 1L & natureza %in% 1:3),
    em_uniao_informal = as.integer(em_uniao == 1L & natureza == 4L),
    menor    = as.integer(idade < 16L),   # eixo 1 do desenho original (menor de 16 vs 16-18)
    post     = as.integer(ano == 2022L),  # eixo 2: tempo
    feminino = as.integer(sexo == 2L),    # separa meninas (amostra principal) de meninos
    # Desenho por exposição (faixa 13-22). Definidos pela idade; a exposição
    # só existe em 2022, então entram nas regressões multiplicados por post.
    #   exposto: 1 = 13-18 (menos de 16 na data da lei), 0 = 20 ou mais
    #            (nunca exposta), NA = 19 (coorte dividida, fica fora do
    #            coeficiente resumo e entra no estudo de evento por idade).
    #   exposicao_lei: fração das idades 13-15 vivida sob a lei (contínua),
    #            entra pelo left_join com lookup_exposicao logo abaixo.
    exposto       = case_when(idade <= 18L ~ 1L, idade >= 20L ~ 0L, TRUE ~ NA_integer_)
  ) |>
  left_join(lookup_exposicao, by = "idade")

# Conferência das frações de exposição (valores do .tex: 1,00 / 0,94 / 0,63 /
# 0,30 / 0,02 / 0).
print(lookup_exposicao)
stopifnot(
  abs(exposicao_lei_por_idade(13:15) - 1) < 1e-9,
  abs(exposicao_lei_por_idade(16L) - 0.937) < 0.005,
  abs(exposicao_lei_por_idade(17L) - 0.629) < 0.005,
  abs(exposicao_lei_por_idade(18L) - 0.296) < 0.005,
  exposicao_lei_por_idade(20:22) == 0
)

message(sprintf(
  "\nPainel DDD final (%s): %d linhas | %d municípios | %d microrregiões | %d UFs distintas | %d linhas com intensidade RC (por UF) | %d linhas com intensidade Censo 2000 (por município)",
  FAIXA_TXT, nrow(censo_ddd_painel), n_distinct(censo_ddd_painel$cod_mun), n_distinct(censo_ddd_painel$cod_micro),
  n_distinct(censo_ddd_painel$uf),
  sum(!is.na(censo_ddd_painel$intensidade_rc_z)),
  sum(!is.na(censo_ddd_painel$intensidade_censo2000_z))
))

# Conferência da microrregião: em 2022, a tabela do IBGE deve bater com P0040.
sem_micro <- sum(is.na(censo_ddd_painel$cod_micro))
if ("cod_micro_p0040" %in% names(censo_ddd_painel)) {
  conf <- censo_ddd_painel |> filter(ano == 2022L, !is.na(cod_micro_p0040))
  message(sprintf("Microrregião: %d linhas sem microrregião | em 2022, tabela IBGE = P0040 em %.3f%% das linhas",
                  sem_micro, 100 * mean(conf$cod_micro == conf$cod_micro_p0040, na.rm = TRUE)))
  censo_ddd_painel <- censo_ddd_painel |> select(-cod_micro_p0040)
}
if (sem_micro > 0) warning(sprintf("%d linhas sem microrregião (município fora da tabela do IBGE).", sem_micro))

message("\nDistribuição das variáveis novas (ponderada, por ano):")
print(censo_ddd_painel |>
        group_by(ano) |>
        summarise(pct_urbano      = 100 * weighted.mean(urbano, peso, na.rm = TRUE),
                  pct_preta_parda = 100 * weighted.mean(raca == "preta_parda", peso, na.rm = TRUE),
                  pct_raca_na     = 100 * mean(is.na(raca)),
                  renda_pc_mediana = median(renda_pc, na.rm = TRUE),
                  pct_renda_na    = 100 * mean(is.na(renda_pc)),
                  n_micro         = n_distinct(cod_micro), .groups = "drop"))

uniao_sem_natureza <- with(censo_ddd_painel, sum(peso[em_uniao == 1L & (is.na(natureza) | !natureza %in% 1:4)]) /
                                             sum(peso[em_uniao == 1L]))
message(sprintf("Uniões sem natureza classificável (1-4): %.4f%% (ponderado) -- formal + informal = em_uniao fora disso.",
                100 * uniao_sem_natureza))
stopifnot(with(censo_ddd_painel, all(em_uniao_formal + em_uniao_informal <= em_uniao)))

saveRDS(censo_ddd_painel, CACHE_DDD_PANEL, compress = "xz")
message(sprintf("Painel salvo em: %s", CACHE_DDD_PANEL))

message("\ncenso_07_ddd_prep.R concluído.")
