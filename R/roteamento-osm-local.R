#' Classes de via do OSM que entram na rede de estradas do método regional
#' @keywords internal
#' @noRd
.regional_classes_estrada <- function() {
  c("motorway", "trunk", "primary", "secondary", "tertiary", "unclassified", "residential",
    "track", "motorway_link", "trunk_link", "primary_link", "secondary_link", "tertiary_link",
    "service", "living_street")
}

#' Baixa rios, estradas e balsas do OSM de uma região para o cache local
#'
#' @description
#' Variante multimodal de \code{\link{hidrovias_baixa_base}}: baixa uma única vez o extrato
#' OSM da região (`.osm.pbf` do OpenStreetMap France) e extrai as três camadas que o grafo
#' regional precisa — \strong{rios} (`waterway`), \strong{estradas} (`highway`) e
#' \strong{balsas} (`route = "ferry"`) — cada uma num GeoPackage próprio, em
#' \code{<cache_dir>/osm/<regiao>_<camada>.gpkg}, com índice espacial para leitura por área.
#'
#' As balsas incluem tanto travessias curtas quanto rotas longas mapeadas (Manaus–Santarém,
#' Santarém–Óbidos): o grafo regional filtra as rotas de mais de 30 km (elas duplicam o rio
#' sem correnteza e dominam a rede — armadilha registrada no método de referência), mas a
#' base local guarda tudo.
#'
#' A base só é registrada no cache (metadados `osm_<regiao>.csv`) depois de gravada por
#' inteiro; um download interrompido não deixa base parcial visível.
#'
#' @param regiao Nome do extrato do OpenStreetMap France para o Brasil, como em
#'   \code{\link{hidrovias_baixa_base}} (ex. `"north"`, `"north/para"`).
#' @param cache_dir Diretório de cache do pacote. Padrão:
#'   \code{tools::R_user_dir("indigenR", "cache")}; a base fica na subpasta `osm`.
#' @param tipos_hidrovia Valores da tag `waterway` a extrair. Padrão: `c("river", "canal")`.
#' @param classes_estrada Valores da tag `highway` a extrair. Padrão: as classes do método
#'   regional (ver \code{\link{grafo_multimodal_regional}}).
#' @param atualizar Se `TRUE`, baixa e extrai de novo mesmo que a região já esteja no cache.
#' @param arquivo_pbf Caminho de um extrato `.osm.pbf` já baixado, para usar no lugar do
#'   download. O arquivo não é apagado.
#' @param url URL do extrato. Por padrão montada a partir de `regiao`.
#' @param max_tries Número máximo de tentativas do download.
#' @param verbose Se `TRUE`, exibe progresso.
#'
#' @return Invisivelmente, os caminhos dos três GeoPackages no cache.
#'
#' @seealso \code{\link{osm_multimodal_bases_cache}}, \code{\link{grafo_multimodal_regional}},
#'   \code{\link{hidrovias_baixa_base}}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' osm_multimodal_baixa_base("north")
#' }
osm_multimodal_baixa_base <- function(regiao,
                                      cache_dir = tools::R_user_dir("indigenR", "cache"),
                                      tipos_hidrovia = c("river", "canal"),
                                      classes_estrada = .regional_classes_estrada(),
                                      atualizar = FALSE,
                                      arquivo_pbf = NULL,
                                      url = .hidrovias_url(regiao),
                                      max_tries = 5,
                                      verbose = TRUE) {
  .hidrovias_valida_regiao(regiao)

  dir_base <- file.path(cache_dir, "osm")
  nome <- .hidrovias_nome(regiao)
  metadados <- file.path(dir_base, paste0(nome, ".csv"))
  camadas <- c("rios", "estradas", "balsas")
  gpkg <- file.path(dir_base, paste0(nome, "_", camadas, ".gpkg"))

  if (!atualizar && file.exists(metadados) && all(file.exists(gpkg))) {
    if (verbose) message("OSM multimodal '", regiao, "' — ja esta no cache: ", dir_base)
    return(invisible(gpkg))
  }

  dir.create(dir_base, recursive = TRUE, showWarnings = FALSE)
  dir_provisorio <- file.path(dir_base, paste0(".provisorio_", nome))
  unlink(dir_provisorio, recursive = TRUE)
  dir.create(dir_provisorio)
  on.exit(unlink(dir_provisorio, recursive = TRUE), add = TRUE)

  if (is.null(arquivo_pbf)) {
    arquivo_pbf <- file.path(dir_provisorio, "extrato.osm.pbf")
    if (verbose) message("OSM multimodal '", regiao, "' — baixando ", url)
    .hidrovias_baixa_pbf(url, arquivo_pbf, max_tries = max_tries, verbose = verbose)
    url_origem <- url
  } else {
    if (!file.exists(arquivo_pbf)) stop("Arquivo nao encontrado: ", arquivo_pbf, call. = FALSE)
    url_origem <- normalizePath(arquivo_pbf, winslash = "/")
  }

  tipos_sql <- paste0("'", gsub("'", "''", tipos_hidrovia), "'", collapse = ", ")
  classes_sql <- paste0("'", gsub("'", "''", classes_estrada), "'", collapse = ", ")

  queries <- list(
    rios = list(
      query = paste0(
        "SELECT osm_id, waterway, name, other_tags FROM lines ",
        "WHERE waterway IN (", tipos_sql, ")"
      ),
      colunas = .hidrovias_colunas()
    ),
    estradas = list(
      query = paste0(
        "SELECT osm_id, highway, name, other_tags FROM lines ",
        "WHERE highway IN (", classes_sql, ")"
      ),
      colunas = c("osm_id", "highway", "surface", "name")
    ),
    # route nao e campo nativo do driver OSM do GDAL: as rotas de balsa vem no hstore
    # `other_tags`; o filtro roda durante a varredura do PBF (OGR SQL LIKE).
    balsas = list(
      query = "SELECT osm_id, name, other_tags FROM lines WHERE other_tags LIKE '%\"route\"=>\"ferry\"%'",
      colunas = c("osm_id", "name")
    )
  )

  meta <- NULL

  for (camada in camadas) {

    if (verbose) message("OSM multimodal '", regiao, "' — extraindo ", camada)

    linhas <- tryCatch(
      sf::st_read(arquivo_pbf, query = queries[[camada]]$query, quiet = TRUE),
      error = function(e) {
        stop(
          "Nao foi possivel ler o extrato OSM (", conditionMessage(e), "). O arquivo baixado ",
          "pode estar incompleto ou nao ser um .osm.pbf.", call. = FALSE
        )
      }
    )
    if (camada == "rios") {
      for (chave in c("width", "boat", "motorboat", "draft")) {
        linhas[[chave]] <- .tag_hstore(linhas$other_tags, chave)
      }
    }
    if (camada == "estradas") {
      # surface nao e campo nativo do driver OSM do GDAL: vem no hstore `other_tags`
      linhas$surface <- .tag_hstore(linhas$other_tags, "surface")
    }
    linhas <- linhas[, queries[[camada]]$colunas]
    linhas <- linhas[!sf::st_is_empty(linhas), ]

    gpkg_provisorio <- file.path(dir_provisorio, paste0(camada, ".gpkg"))
    sf::st_write(linhas, gpkg_provisorio, layer = camada, quiet = TRUE)

    caixa <- sf::st_bbox(linhas)
    meta <- rbind(meta, data.frame(
      regiao = regiao,
      camada = camada,
      origem = url_origem,
      baixado_em = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      n_linhas = nrow(linhas),
      xmin = caixa[["xmin"]], ymin = caixa[["ymin"]], xmax = caixa[["xmax"]], ymax = caixa[["ymax"]]
    ))
  }

  unlink(metadados)
  ok <- vapply(seq_along(camadas), function(i) {
    file.copy(file.path(dir_provisorio, paste0(camadas[i], ".gpkg")), gpkg[i], overwrite = TRUE)
  }, logical(1))
  if (!all(ok)) stop("Nao foi possivel gravar as bases em ", dir_base, call. = FALSE)
  meta_provisorio <- file.path(dir_provisorio, "meta.csv")
  utils::write.csv(meta, meta_provisorio, row.names = FALSE)
  file.copy(meta_provisorio, metadados, overwrite = TRUE)

  if (verbose) {
    message(
      "OSM multimodal '", regiao, "' — ",
      paste(camadas, meta$n_linhas, sep = ": ", collapse = ", "), " — no cache: ", dir_base
    )
  }
  invisible(gpkg)
}

#' Lista as bases OSM multimodais disponíveis no cache
#'
#' @param cache_dir Diretório de cache do pacote. Padrão:
#'   \code{tools::R_user_dir("indigenR", "cache")}.
#'
#' @return Uma tibble, uma linha por camada (`rios`, `estradas`, `balsas`) de cada região
#'   baixada com \code{\link{osm_multimodal_baixa_base}}: `regiao`, `camada`, `origem`,
#'   `baixado_em`, `n_linhas` e o retângulo envolvente (`xmin`, `ymin`, `xmax`, `ymax`).
#'   Vazia se não houver nenhuma.
#'
#' @export
#'
#' @examples
#' osm_multimodal_bases_cache()
osm_multimodal_bases_cache <- function(cache_dir = tools::R_user_dir("indigenR", "cache")) {
  arquivos <- list.files(file.path(cache_dir, "osm"), pattern = "\\.csv$", full.names = TRUE)
  if (length(arquivos) == 0) {
    return(tibble::tibble(
      regiao = character(), camada = character(), origem = character(),
      baixado_em = character(), n_linhas = numeric(),
      xmin = numeric(), ymin = numeric(), xmax = numeric(), ymax = numeric()
    ))
  }
  meta <- do.call(rbind, lapply(arquivos, function(a) {
    m <- utils::read.csv(a, stringsAsFactors = FALSE,
                         colClasses = c(regiao = "character", camada = "character"))
    m[!duplicated(m[c("regiao", "camada")]), ]
  }))
  tibble::as_tibble(meta)
}

#' Lê uma camada da base OSM multimodal de uma área
#'
#' Lê todos os extratos cujo retângulo envolvente cruza `bbox`, recorta, junta sem duplicar e
#' normaliza para LINESTRING uniforme.
#'
#' @return sf de linhas (ou 0 linhas), `NULL` se nenhuma base cobre a área.
#' @keywords internal
#' @noRd
.osm_multimodal_le <- function(bbox, camada, cache_dir) {
  bases <- osm_multimodal_bases_cache(cache_dir)
  if (nrow(bases) == 0) return(NULL)
  bases <- bases[bases$camada == camada, ]
  if (nrow(bases) == 0) return(NULL)

  cruza <- bases$xmin <= bbox[3] & bases$xmax >= bbox[1] &
    bases$ymin <= bbox[4] & bases$ymax >= bbox[2]
  bases <- bases[cruza, ]
  if (nrow(bases) == 0) return(NULL)

  caixa_wkt <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(.bbox_nomeado(bbox), crs = 4326)))

  partes <- lapply(split(bases, bases$regiao), function(b) {
    suppressWarnings(
      sf::st_read(
        file.path(cache_dir, "osm", paste0(.hidrovias_nome(b$regiao[1]), "_", camada, ".gpkg")),
        layer = camada, wkt_filter = caixa_wkt, quiet = TRUE
      )
    )
  })
  if (length(partes) == 1) {
    linhas <- partes[[1]]
  } else {
    linhas <- do.call(rbind, partes)
    linhas <- linhas[!duplicated(sf::st_as_binary(sf::st_geometry(linhas))), ]
  }
  if (nrow(linhas) == 0) return(linhas)

  .normaliza_linhas(suppressWarnings(
    sf::st_crop(linhas, .bbox_nomeado(bbox))
  ))
}
