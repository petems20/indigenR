#' URL do GeoPackage do BC250 (IBGE) para uma versão
#' @keywords internal
#' @noRd
.bc250_url <- function(versao) {
  paste0(
    "https://geoftp.ibge.gov.br/cartas_e_mapas/bases_cartograficas_continuas/bc250/",
    "versao", substr(versao, 1, 4), "/geopackage/bc250_", versao, ".zip"
  )
}

#' Valida o nome de uma versão do BC250 (ex. "2023_11_23")
#' @keywords internal
#' @noRd
.bc250_valida_versao <- function(versao) {
  if (length(versao) != 1 || is.na(versao) || !grepl("^[0-9]{4}_[0-9]{2}_[0-9]{2}$", versao)) {
    stop(
      "'versao' deve ser uma versao do BC250 no formato AAAA_MM_DD (ex. \"2023_11_23\").",
      call. = FALSE
    )
  }
  invisible(versao)
}

#' Diretório das bases do BC250 dentro do cache do pacote
#' @keywords internal
#' @noRd
.bc250_dir <- function(cache_dir) {
  file.path(cache_dir, "bc250")
}

#' Baixa o extrato de rios do BC250 (IBGE) para o cache local
#'
#' @description
#' Baixa uma única vez o GeoPackage nacional do BC250 (zip de ~830 MB), extrai as linhas de
#' hidrografia com potencial navegável — drenagem navegável, "rio com nome" e hidrovias, a
#' mesma seleção do método de acessibilidade multimodal — e grava um GeoPackage recortado ao
#' Brasil em \code{<cache_dir>/bc250/rios_<versao>.gpkg}. O resultado cobre a lacuna crítica
#' do OpenStreetMap na Amazônia: o OSM não traz a linha central do Rio Amazonas (só a margem
#' como área e as rotas de barco), de modo que sem o BC250 o leito principal some da rede
#' hidroviária.
#'
#' A base só é registrada no cache (metadados em `rios_<versao>.csv`) depois de gravada por
#' inteiro; `atualizar = TRUE` refaz o download mesmo com a versão já em cache.
#'
#' @param versao Versão do BC250 no formato `AAAA_MM_DD`. Padrão: `"2023_11_23"`.
#' @param cache_dir Diretório de cache do pacote. Padrão:
#'   \code{tools::R_user_dir("indigenR", "cache")}; a base fica na subpasta `bc250`.
#' @param atualizar Se `TRUE`, baixa e extrai de novo mesmo que a versão já esteja no cache.
#' @param arquivo_zip Caminho do zip do BC250 já baixado, para usar no lugar do download. O
#'   arquivo não é apagado.
#' @param max_tries Número máximo de tentativas do download.
#' @param verbose Se `TRUE`, exibe progresso.
#'
#' @return Invisivelmente, o caminho do GeoPackage no cache.
#'
#' @seealso \code{\link{bc250_bases_cache}}, \code{\link{grafo_multimodal_regional}}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' bc250_baixa_base()
#' }
bc250_baixa_base <- function(versao = "2023_11_23",
                             cache_dir = tools::R_user_dir("indigenR", "cache"),
                             atualizar = FALSE,
                             arquivo_zip = NULL,
                             max_tries = 3,
                             verbose = TRUE) {
  .bc250_valida_versao(versao)

  dir_base <- .bc250_dir(cache_dir)
  gpkg <- file.path(dir_base, paste0("rios_", versao, ".gpkg"))
  metadados <- file.path(dir_base, paste0("rios_", versao, ".csv"))

  if (!atualizar && file.exists(metadados)) {
    if (verbose) message("BC250 '", versao, "' — ja esta no cache: ", gpkg)
    return(invisible(gpkg))
  }

  dir.create(dir_base, recursive = TRUE, showWarnings = FALSE)
  dir_provisorio <- file.path(dir_base, paste0(".provisorio_", versao))
  unlink(dir_provisorio, recursive = TRUE)
  dir.create(dir_provisorio)
  on.exit(unlink(dir_provisorio, recursive = TRUE), add = TRUE)

  url <- .bc250_url(versao)

  if (is.null(arquivo_zip)) {
    arquivo_zip <- file.path(dir_provisorio, "bc250.zip")
    if (verbose) message("BC250 '", versao, "' — baixando ", url, " (~830 MB)")
    tentativa <- 1
    repeat {
      resp <- tryCatch(
        httr::GET(url, httr::write_disk(arquivo_zip, overwrite = TRUE),
                  httr::timeout(3600), if (verbose) httr::progress()),
        error = function(e) e
      )
      if (!inherits(resp, "error")) break
      if (tentativa >= max_tries) {
        stop("Falha de conexao ao baixar o BC250 apos ", tentativa, " tentativas.\n",
             resp$message, call. = FALSE)
      }
      wait_time <- 2 ^ (tentativa - 1)
      if (verbose) message("Erro de conexao. Nova tentativa em ", wait_time, " segundos...")
      Sys.sleep(wait_time)
      tentativa <- tentativa + 1
    }
    url_origem <- url
    apagar_zip <- TRUE
  } else {
    if (!file.exists(arquivo_zip)) stop("Arquivo nao encontrado: ", arquivo_zip, call. = FALSE)
    url_origem <- normalizePath(arquivo_zip, winslash = "/")
    apagar_zip <- FALSE
  }

  if (verbose) message("BC250 '", versao, "' — descompactando")
  gpkg_nacional <- utils::unzip(arquivo_zip, exdir = dir_provisorio)
  gpkg_nacional <- gpkg_nacional[grepl("\\.gpkg$", gpkg_nacional)]
  if (length(gpkg_nacional) != 1) {
    stop("O zip do BC250 nao contem um unico GeoPackage (", length(gpkg_nacional), " encontrados).",
         call. = FALSE)
  }

  if (verbose) message("BC250 '", versao, "' — extraindo rios navegaveis, rios com nome e hidrovias")

  # Mesma selecao do metodo de referência (dados_funai, R/acesso_ti.R): o BC250 so marca
  # navegabilidade em ~0,5% dos trechos de drenagem e nao traz largura; a aproximacao e' a
  # união dos trechos navegaveis, dos "Rio ..." com nome (nao igarape/corrego) e das hidrovias.
  drenagem <- sf::st_read(
    gpkg_nacional,
    layer = "hid_trecho_drenagem_l",
    query = paste(
      "SELECT nome, CASE WHEN navegavel = 'Sim' THEN 'drenagem navegavel' ELSE 'rio com nome' END AS origem,",
      "geom FROM hid_trecho_drenagem_l",
      "WHERE navegavel = 'Sim' OR nome LIKE 'Rio %'"
    ),
    quiet = TRUE
  )
  hidrovias <- sf::st_read(
    gpkg_nacional,
    layer = "hdv_trecho_hidroviario_l",
    query = "SELECT nome, 'hidrovia' AS origem, geom FROM hdv_trecho_hidroviario_l",
    quiet = TRUE
  )

  rios <- rbind(drenagem, hidrovias)
  rios <- rios[!sf::st_is_empty(rios), ]
  rios <- .normaliza_linhas(rios)

  gpkg_provisorio <- file.path(dir_provisorio, "rios.gpkg")
  sf::st_write(rios, gpkg_provisorio, layer = "rios", quiet = TRUE)

  caixa <- sf::st_bbox(rios)
  meta <- data.frame(
    versao = versao,
    origem = url_origem,
    baixado_em = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    n_linhas = nrow(rios),
    xmin = caixa[["xmin"]], ymin = caixa[["ymin"]], xmax = caixa[["xmax"]], ymax = caixa[["ymax"]]
  )

  unlink(metadados)
  if (!file.copy(gpkg_provisorio, gpkg, overwrite = TRUE)) {
    stop("Nao foi possivel gravar a base em ", gpkg, call. = FALSE)
  }
  meta_provisorio <- file.path(dir_provisorio, "meta.csv")
  utils::write.csv(meta, meta_provisorio, row.names = FALSE)
  file.copy(meta_provisorio, metadados, overwrite = TRUE)

  if (verbose) message("BC250 '", versao, "' — ", nrow(rios), " linhas no cache: ", gpkg)
  invisible(gpkg)
}

#' Lista as bases do BC250 disponíveis no cache
#'
#' @param cache_dir Diretório de cache do pacote. Padrão:
#'   \code{tools::R_user_dir("indigenR", "cache")}.
#'
#' @return Uma tibble, uma linha por versão baixada com \code{\link{bc250_baixa_base}}:
#'   `versao`, `origem` (URL ou arquivo usado), `baixado_em`, `n_linhas`, o retângulo
#'   envolvente (`xmin`, `ymin`, `xmax`, `ymax`) e `caminho` do GeoPackage. Vazia se não
#'   houver nenhuma.
#'
#' @export
#'
#' @examples
#' bc250_bases_cache()
bc250_bases_cache <- function(cache_dir = tools::R_user_dir("indigenR", "cache")) {
  arquivos <- list.files(.bc250_dir(cache_dir), pattern = "^rios_.*\\.csv$", full.names = TRUE)
  if (length(arquivos) == 0) {
    return(tibble::tibble(
      versao = character(), origem = character(), baixado_em = character(),
      n_linhas = numeric(), xmin = numeric(), ymin = numeric(),
      xmax = numeric(), ymax = numeric(), caminho = character()
    ))
  }
  meta <- do.call(rbind, lapply(arquivos, function(a) {
    utils::read.csv(a, stringsAsFactors = FALSE, colClasses = c(versao = "character"))
  }))
  meta$caminho <- file.path(.bc250_dir(cache_dir), paste0("rios_", meta$versao, ".gpkg"))
  meta <- meta[file.exists(meta$caminho), ]
  tibble::as_tibble(meta)
}

#' Remove bases do BC250 do cache
#'
#' @param versao Versão(ões) a remover, como informadas em \code{\link{bc250_baixa_base}}.
#'   Se `NULL`, remove todas.
#' @param cache_dir Diretório de cache do pacote. Padrão:
#'   \code{tools::R_user_dir("indigenR", "cache")}.
#' @param verbose Se `TRUE`, informa o que foi removido.
#'
#' @return Invisivelmente, as versões removidas.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' bc250_limpa_cache()
#' }
bc250_limpa_cache <- function(versao = NULL,
                              cache_dir = tools::R_user_dir("indigenR", "cache"),
                              verbose = TRUE) {
  presentes <- bc250_bases_cache(cache_dir)$versao
  alvo <- if (is.null(versao)) presentes else intersect(versao, presentes)
  for (v in alvo) {
    unlink(file.path(.bc250_dir(cache_dir), paste0("rios_", v, c(".csv", ".gpkg"))))
  }
  if (verbose) {
    message(
      if (length(alvo) == 0) "BC250 — nenhuma base removida do cache."
      else paste0("BC250 — removida(s) do cache: ", paste(alvo, collapse = ", "))
    )
  }
  invisible(alvo)
}

#' Lê os rios do BC250 de uma área, a partir das bases locais do cache
#'
#' @return sf de linhas com colunas `nome`, `origem` e geometria, recortado ao `bbox`
#'   (LINESTRING uniforme); `NULL` se nenhuma base cobre a área pedida.
#' @keywords internal
#' @noRd
.bc250_le_rios <- function(bbox, cache_dir) {
  bases <- bc250_bases_cache(cache_dir)
  if (nrow(bases) == 0) return(NULL)

  caixa_wkt <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(.bbox_nomeado(bbox), crs = 4326)))

  partes <- lapply(bases$caminho, function(caminho) {
    suppressWarnings(
      sf::st_read(caminho, layer = "rios", wkt_filter = caixa_wkt, quiet = TRUE)
    )
  })
  rios <- do.call(rbind, partes)
  if (nrow(rios) == 0) return(rios)

  .normaliza_linhas(suppressWarnings(
    sf::st_crop(rios, .bbox_nomeado(bbox))
  ))
}
