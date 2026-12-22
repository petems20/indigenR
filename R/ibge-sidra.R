# Cliente da API de valores do SIDRA (IBGE) e atalhos do Censo Demográfico 2022 por Terra
# Indígena. Fontes públicas, sem autenticação.
#
# adaptado de dados_funai/R/territorio.R, censo_ti.R e censo_localidades.R @ 6204434
#
# Duas APIs do IBGE, com códigos de nível territorial que NÃO batem entre si:
#  - metadados (servicodados.ibge.gov.br/api/v3/agregados): lista "N125" para Terra Indígena
#    e não lista o nível "Coordenação Regional da Funai";
#  - valores (apisidra.ibge.gov.br/values): Terra Indígena é "n1125", "n125" é a porção
#    estadual da TI e "n1124" é a Coordenação Regional da Funai.

.sidra_url_valores <- "https://apisidra.ibge.gov.br/values"
.sidra_url_metadados <- "https://servicodados.ibge.gov.br/api/v3/agregados"

#' GET com retentativa e backoff exponencial, devolvendo o texto da resposta
#'
#' Repete em erro de conexão, HTTP 429 e 5xx. Em outro erro HTTP, para com a mensagem do
#' próprio SIDRA (ex.: "Parâmetro N1125 (Nível territorial) incompatível com a tabela").
#'
#' @keywords internal
#' @noRd
.sidra_get_texto <- function(url, contexto, max_tries = 5, verbose = TRUE) {
  tentativa <- 1
  repeat {
    resp <- tryCatch(
      httr::GET(url, httr::timeout(600), httr::user_agent("indigenR (R; httr)")),
      error = function(e) e
    )
    erro <- inherits(resp, "error")
    sc <- if (erro) NA_integer_ else httr::status_code(resp)
    if (erro || sc == 429 || sc >= 500) {
      if (tentativa >= max_tries) {
        stop("Falha ao ", contexto, " após ", tentativa, " tentativas: ",
             if (erro) resp$message else paste("HTTP", sc), call. = FALSE)
      }
      espera <- 2 ^ (tentativa - 1)
      if (verbose) message("SIDRA: ", if (erro) "erro de conexão" else paste("HTTP", sc),
                           ". Nova tentativa em ", espera, " s...")
      Sys.sleep(espera)
      tentativa <- tentativa + 1
      next
    }
    texto <- httr::content(resp, "text", encoding = "UTF-8")
    if (sc >= 400) stop("SIDRA recusou a consulta ao ", contexto, " (HTTP ", sc, "): ",
                        trimws(gsub("<[^>]+>", " ", texto)), call. = FALSE)
    return(texto)
  }
}

#' Metadados de uma tabela (agregado) do SIDRA
#'
#' @description Lê os metadados de uma tabela na API de agregados do IBGE e devolve as
#' variáveis e as categorias de cada classificação em formato longo. Serve para escolher os
#' códigos de uma consulta a \code{\link{ibge_sidra}}, achar a categoria "Total" de uma
#' classificação e saber a hierarquia das categorias (\code{nivel}).
#'
#' Atenção: os níveis territoriais listados pelos metadados não são os códigos aceitos pela
#' API de valores. Para Terra Indígena use \code{"n1125"} em \code{\link{ibge_sidra}}
#' (os metadados mostram "N125").
#'
#' @param tabela Código da tabela (agregado), ex.: \code{9954}.
#' @inheritParams ibge_sidra
#'
#' @return Lista com \code{nome} (título da tabela), \code{periodos}, \code{variaveis}
#'   (\code{tibble}: \code{variavel}, \code{nome}, \code{unidade}) e \code{categorias}
#'   (\code{tibble}: \code{classificacao}, \code{nome_classificacao}, \code{categoria},
#'   \code{nome_categoria}, \code{nivel}).
#'
#' @export
#' @examples
#' \dontrun{
#' m <- ibge_sidra_metadados(10397)
#' subset(m$categorias, classificacao == "1840" & nivel == 0)
#' }
ibge_sidra_metadados <- function(tabela, max_tries = 5, verbose = TRUE) {
  texto <- .sidra_get_texto(sprintf("%s/%s/metadados", .sidra_url_metadados, tabela),
                            paste("ler os metadados da tabela", tabela), max_tries, verbose)
  m <- jsonlite::fromJSON(texto)
  cl <- m$classificacoes
  categorias <- if (length(cl) && NROW(cl)) {
    dplyr::bind_rows(lapply(seq_len(nrow(cl)), function(i) {
      cats <- cl$categorias[[i]]
      tibble::tibble(classificacao = as.character(cl$id[i]), nome_classificacao = cl$nome[i],
                     categoria = as.character(cats$id), nome_categoria = cats$nome,
                     nivel = as.integer(cats$nivel))
    }))
  } else {
    tibble::tibble(classificacao = character(), nome_classificacao = character(), categoria = character(),
                   nome_categoria = character(), nivel = integer())
  }
  list(
    nome = m$nome,
    periodos = m$periodicidade,
    variaveis = tibble::tibble(variavel = as.character(m$variaveis$id), nome = m$variaveis$nome,
                               unidade = m$variaveis$unidade),
    categorias = categorias
  )
}

#' Monta o caminho de uma consulta à API de valores
#' @keywords internal
#' @noRd
.sidra_caminho <- function(tabela, nivel, localidades, variaveis, periodos, classificacoes) {
  junta <- function(x) paste(as.character(x), collapse = ",")
  partes <- c(paste0("t/", tabela), paste0(tolower(nivel), "/", junta(localidades)),
              paste0("v/", junta(variaveis)), paste0("p/", junta(periodos)))
  if (length(classificacoes)) {
    nomes <- sub("^c", "", names(classificacoes))
    partes <- c(partes, paste0("c", nomes, "/", vapply(classificacoes, junta, character(1))))
  }
  paste(partes, collapse = "/")
}

#' Converte o símbolo do SIDRA em número e motivo
#'
#' "-" é zero absoluto; "X" é sigilo (valor omitido para não identificar o informante);
#' ".." não se aplica; "..." não disponível.
#' @keywords internal
#' @noRd
.sidra_valor <- function(v) {
  v <- trimws(as.character(v))
  situacao <- dplyr::case_when(v == "-" ~ "zero absoluto", v == "X" ~ "sigilo", v == ".." ~ "não se aplica",
                               v == "..." ~ "não disponível", TRUE ~ NA_character_)
  valor <- dplyr::if_else(v == "-", 0, suppressWarnings(as.numeric(v)))
  situacao[is.na(situacao) & is.na(valor)] <- "não numérico"
  list(valor = valor, situacao = situacao)
}

#' Nome de coluna a partir do rótulo do SIDRA (minúsculas, sem acento, com "_")
#' @keywords internal
#' @noRd
.sidra_nome_coluna <- function(x) {
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]+", "_", tolower(x))
  gsub("^_|_$", "", x)
}

#' Uma consulta (sem lotes) à API de valores; devolve as linhas brutas e o cabeçalho
#' @keywords internal
#' @noRd
.sidra_consulta <- function(caminho, max_tries, verbose) {
  texto <- .sidra_get_texto(paste0(.sidra_url_valores, "/", caminho), paste("consultar", caminho), max_tries, verbose)
  d <- jsonlite::fromJSON(texto)
  if (!is.data.frame(d) || nrow(d) < 1) stop("Resposta inesperada do SIDRA para ", caminho, call. = FALSE)
  list(cabecalho = unlist(d[1, ]), linhas = tibble::as_tibble(d[-1, , drop = FALSE]))
}

#' Consulta a API de valores do SIDRA (IBGE)
#'
#' @description Consulta qualquer tabela do SIDRA e devolve uma linha por valor, já com o
#' número convertido e o motivo quando não há número (zero absoluto, sigilo, não se aplica).
#' Divide a consulta em lotes quando ela passaria do limite da API (cerca de 50 mil valores
#' por requisição): pelas categorias de uma classificação (\code{lote_classificacao}) ou
#' pelas localidades (\code{lote_localidades}).
#'
#' Níveis territoriais úteis para povos indígenas (códigos da API de valores):
#' \itemize{
#'   \item \code{"n1125"}: Terra Indígena;
#'   \item \code{"n125"}: Terra Indígena por Unidade da Federação (porção estadual);
#'   \item \code{"n1124"}: Coordenação Regional da Funai. A vinculação TI-CR usada pelo IBGE
#'     vem do cadastro da Funai na data da coleta e pode estar desatualizada; para números
#'     por CR, prefira agregar as TIs (\code{"n1125"}) com a vinculação vigente;
#'   \item \code{"n6"}: município; \code{"n3"}: UF; \code{"n1"}: Brasil.
#' }
#' O catálogo das tabelas do Censo 2022 sobre indígenas, com os níveis de cada uma, está em
#' \code{\link{ibge_censo_tabelas_indigenas}}.
#'
#' @param tabela Código da tabela, ex.: \code{9954}.
#' @param nivel Nível territorial na API de valores, ex.: \code{"n1125"} (Terra Indígena),
#'   \code{"n6"} (município).
#' @param localidades Códigos das localidades ou \code{"all"}.
#' @param variaveis Códigos das variáveis, \code{"all"} ou \code{"allxp"} (todas, sem as de
#'   percentual).
#' @param periodos Períodos (ex.: \code{2022}), \code{"all"} ou \code{"last"}.
#' @param classificacoes Lista nomeada: nome = código da classificação (com ou sem "c"),
#'   valor = códigos das categorias ou \code{"all"}. Ex.: \code{list(c2 = 6794, c287 = 100362)}.
#'   Classificação omitida vem no total, quando a tabela permite.
#' @param lote_classificacao Código de uma classificação de \code{classificacoes} cujas
#'   categorias serão divididas em lotes de \code{tamanho_lote}. Se o valor dela for
#'   \code{"all"}, as categorias são lidas dos metadados.
#' @param lote_localidades Se \code{TRUE}, divide as localidades em lotes de
#'   \code{tamanho_lote} (com \code{localidades = "all"}, lidas na API de localidades).
#' @param tamanho_lote Categorias ou localidades por requisição.
#' @param formato \code{"longo"} (padrão) ou \code{"bruto"}: as colunas originais da API
#'   (\code{NC}, \code{NN}, \code{V}, \code{D1C}, \code{D1N}, ...), sem a linha de cabeçalho,
#'   com o cabeçalho em \code{attr(resultado, "cabecalho")}.
#' @param max_tries Número de retentativas por requisição HTTP.
#' @param verbose Se \code{TRUE} (padrão), exibe mensagens de progresso.
#'
#' @return \code{tibble} longo com \code{tabela}, \code{nivel}, \code{codigo_localidade},
#'   \code{localidade}, \code{variavel}, \code{nome_variavel}, \code{unidade},
#'   \code{periodo}, um par de colunas por classificação (\code{<classificacao>_codigo} e
#'   \code{<classificacao>}, nomeadas pelo rótulo do SIDRA, ex.: \code{sexo_codigo} e
#'   \code{sexo}), \code{valor} (numérico; zero absoluto vira 0) e \code{situacao}
#'   (\code{NA} quando há número; senão \code{"sigilo"}, \code{"não se aplica"} etc.; zero
#'   absoluto fica marcado como \code{"zero absoluto"}).
#'
#' @export
#' @examples
#' \dontrun{
#' # População indígena residente por Terra Indígena (Censo 2022)
#' pop <- ibge_sidra(9954, "n1125", variaveis = 1432, periodos = 2022,
#'                   classificacoes = list(c2 = 6794, c287 = 100362, c1 = 6795))
#'
#' # Pessoas indígenas por etnia e TI, em lotes de 80 etnias
#' etnias <- ibge_sidra(10397, "n1125", variaveis = 1432, periodos = 2022,
#'                      classificacoes = list(c1840 = "all", c2108 = 80316),
#'                      lote_classificacao = "1840", tamanho_lote = 80)
#' }
ibge_sidra <- function(tabela, nivel = "n1", localidades = "all", variaveis = "allxp", periodos = "all",
                       classificacoes = NULL, lote_classificacao = NULL, lote_localidades = FALSE,
                       tamanho_lote = 80, formato = c("longo", "bruto"), max_tries = 5, verbose = TRUE) {
  formato <- match.arg(formato)
  if (length(classificacoes) && (is.null(names(classificacoes)) || any(names(classificacoes) == ""))) {
    stop("classificacoes deve ser uma lista nomeada pelo código da classificação.", call. = FALSE)
  }
  if (length(classificacoes)) names(classificacoes) <- sub("^c", "", names(classificacoes))

  lotes_class <- list(NULL)
  if (!is.null(lote_classificacao)) {
    lote_classificacao <- sub("^c", "", as.character(lote_classificacao))
    if (!lote_classificacao %in% names(classificacoes)) {
      stop("lote_classificacao precisa estar em classificacoes.", call. = FALSE)
    }
    cats <- classificacoes[[lote_classificacao]]
    if (identical(as.character(cats), "all")) {
      m <- ibge_sidra_metadados(tabela, max_tries, verbose)
      cats <- m$categorias$categoria[m$categorias$classificacao == lote_classificacao]
    }
    lotes_class <- split(cats, ceiling(seq_along(cats) / tamanho_lote))
  }
  lotes_loc <- list(localidades)
  if (isTRUE(lote_localidades)) {
    locs <- localidades
    if (identical(as.character(locs), "all")) {
      texto <- .sidra_get_texto(sprintf("%s/%s/localidades/%s", .sidra_url_metadados, tabela, toupper(nivel)),
                                paste("listar as localidades da tabela", tabela), max_tries, verbose)
      locs <- jsonlite::fromJSON(texto)$id
      if (!length(locs)) stop("A API de localidades não listou o nível ", nivel, " da tabela ", tabela,
                              "; informe as localidades.", call. = FALSE)
    }
    lotes_loc <- split(locs, ceiling(seq_along(locs) / tamanho_lote))
  }

  n_lotes <- length(lotes_class) * length(lotes_loc)
  partes <- vector("list", n_lotes)
  cabecalho <- NULL
  k <- 0
  for (lc in lotes_class) for (ll in lotes_loc) {
    k <- k + 1
    cl <- classificacoes
    if (!is.null(lc)) cl[[lote_classificacao]] <- lc
    caminho <- .sidra_caminho(tabela, nivel, ll, variaveis, periodos, cl)
    if (verbose && n_lotes > 1) message("SIDRA ", tabela, ": lote ", k, " de ", n_lotes)
    r <- .sidra_consulta(caminho, max_tries, verbose)
    if (is.null(cabecalho)) cabecalho <- r$cabecalho
    partes[[k]] <- r$linhas
  }
  bruto <- dplyr::bind_rows(partes)

  if (formato == "bruto") {
    attr(bruto, "cabecalho") <- cabecalho
    return(bruto)
  }
  .sidra_longo(bruto, cabecalho, tabela, nivel)
}

#' Converte as linhas brutas da API de valores para o formato longo
#' @keywords internal
#' @noRd
.sidra_longo <- function(bruto, cabecalho, tabela, nivel) {
  dims <- sort(unique(as.integer(sub("^D([0-9]+)C$", "\\1", grep("^D[0-9]+C$", names(bruto), value = TRUE)))))
  # D1 = localidade, D2 = variável, D3 = período; D4 em diante, as classificações na ordem pedida
  v <- .sidra_valor(bruto$V)
  out <- tibble::tibble(
    tabela = as.character(tabela), nivel = tolower(nivel),
    codigo_localidade = bruto$D1C, localidade = bruto$D1N,
    variavel = bruto$D2C, nome_variavel = bruto$D2N, unidade = bruto$MN,
    periodo = bruto$D3C
  )
  usados <- names(out)
  for (d in dims[dims >= 4]) {
    rotulo <- .sidra_nome_coluna(cabecalho[[paste0("D", d, "N")]])
    if (!nzchar(rotulo) || rotulo %in% usados) rotulo <- paste0("d", d)
    out[[paste0(rotulo, "_codigo")]] <- bruto[[paste0("D", d, "C")]]
    out[[rotulo]] <- bruto[[paste0("D", d, "N")]]
    usados <- c(usados, rotulo)
  }
  out$valor <- v$valor
  out$situacao <- v$situacao
  out
}

#' Catálogo das tabelas do Censo Demográfico 2022 sobre povos indígenas no SIDRA
#'
#' @description Tabelas do Censo 2022 no SIDRA que tratam de indígenas ou saem por Terra
#' Indígena (levantamento de 22/12/2026), com tema e níveis territoriais. Os níveis foram
#' conferidos na API de valores, porque os metadados do IBGE não listam Terra Indígena com o
#' código aceito na consulta (\code{"n1125"}) nem listam a Coordenação Regional da Funai
#' (\code{"n1124"}).
#'
#' @return \code{tibble}: \code{tabela}, \code{nome}, \code{tema} (atribuído pelo título, a
#'   conferir), \code{por_ti} (\code{"n1125"} e \code{"n125"}), \code{por_municipio},
#'   \code{niveis_administrativos}, \code{tem_nivel_cr_funai} (\code{"n1124"}) e
#'   \code{classificacoes}.
#'
#' @export
#' @examples
#' \dontrun{
#' cat <- ibge_censo_tabelas_indigenas()
#' subset(cat, por_ti == "sim")
#' }
ibge_censo_tabelas_indigenas <- function() {
  arq <- system.file("extdata", "censo2022_tabelas_indigenas.csv", package = "indigenR")
  if (!nzchar(arq)) stop("Catálogo não encontrado na instalação do pacote.", call. = FALSE)
  readr::read_csv(arq, col_types = readr::cols(.default = "c"), progress = FALSE)
}

#' População residente em Terras Indígenas, total e indígena (Censo 2022)
#'
#' @description Tabela 9954 do SIDRA. Por padrão, a população total da TI e a indígena,
#' sem desagregação. Com \code{por_sexo_idade = TRUE}, só a indígena, por sexo e grupo de
#' idade (categorias-folha, que somam o total).
#'
#' @param nivel \code{"n1125"} (Terra Indígena, padrão) ou \code{"n125"} (porção estadual
#'   da TI).
#' @param por_sexo_idade Se \code{TRUE}, desagrega a população indígena por sexo e grupo de
#'   idade.
#' @inheritParams ibge_sidra
#'
#' @return \code{tibble} no formato de \code{\link{ibge_sidra}}. A chave da TI é o código do
#'   IBGE (\code{codigo_localidade}); a correspondência com o código da Funai está na camada
#'   de Terras Indígenas do IBGE (campo \code{cd_funai}).
#'
#' @export
#' @examples
#' \dontrun{
#' pop <- ibge_censo_pop_ti()
#' }
ibge_censo_pop_ti <- function(nivel = "n1125", por_sexo_idade = FALSE, max_tries = 5, verbose = TRUE) {
  if (!por_sexo_idade) {
    return(ibge_sidra(9954, nivel, variaveis = "all", periodos = "all",
                      classificacoes = list(c2 = 6794, c287 = 100362, c1 = 6795),
                      max_tries = max_tries, verbose = verbose))
  }
  idades <- c(93070, 93084, 93085, 93086, 93087, 93088, 93089, 93090, 93091, 93092,
              93093, 93094, 93095, 93096, 93097, 93098, 49108, 49109, 60040, 60041, 6653)
  ibge_sidra(9954, nivel, variaveis = 1432, periodos = "all",
             classificacoes = list(c2 = c(4, 5), c287 = idades, c1 = 6795),
             max_tries = max_tries, verbose = verbose)
}

#' Pessoas indígenas residentes em Terras Indígenas por etnia (Censo 2022)
#'
#' @description Tabela 10397 do SIDRA, declaração da etnia como única ou dupla somadas.
#' Consulta em lotes de etnias (o total passa do limite da API) e descarta os zeros.
#'
#' Quem declarou duas etnias conta em cada uma: não some etnias para obter o total da TI. As
#' categorias são hierárquicas (\code{nivel_etnia} 0 = povo, 1 ou mais = subgrupo); somar os
#' níveis conta as pessoas em dobro.
#'
#' As linhas com \code{situacao == "sigilo"} (\code{valor} \code{NA}) são etnias presentes
#' na TI cuja contagem o IBGE omitiu por ser pequena; mantê-las mostra a presença da etnia.
#' Em 2022 são cerca de 10 mil linhas com sigilo e 2,8 mil com número.
#'
#' @inheritParams ibge_censo_pop_ti
#' @param tamanho_lote Etnias por requisição.
#'
#' @return \code{tibble} no formato de \code{\link{ibge_sidra}}, mais \code{nivel_etnia}.
#'
#' @export
ibge_censo_etnia_ti <- function(nivel = "n1125", tamanho_lote = 80, max_tries = 5, verbose = TRUE) {
  m <- ibge_sidra_metadados(10397, max_tries, verbose)
  cats <- m$categorias[m$categorias$classificacao == "1840", ]
  d <- ibge_sidra(10397, nivel, variaveis = 1432, periodos = "all",
                  classificacoes = list(c1840 = cats$categoria, c2108 = 80316),
                  lote_classificacao = "1840", tamanho_lote = tamanho_lote,
                  max_tries = max_tries, verbose = verbose)
  col <- .sidra_coluna_classificacao(d, cats$categoria)
  d <- d[!(d$situacao %in% "zero absoluto"), ]
  d$nivel_etnia <- cats$nivel[match(d[[col]], cats$categoria)]
  d
}

#' Pessoas indígenas de 2 anos ou mais em Terras Indígenas por língua indígena (Censo 2022)
#'
#' @description Tabela 10402 do SIDRA: tronco, família e língua indígena falada ou utilizada
#' no domicílio (declaração única, dupla ou tripla somadas). Consulta em lotes e descarta os
#' zeros; as linhas com sigilo ficam, com \code{valor} \code{NA}.
#'
#' Quem fala mais de uma língua conta em cada uma. \code{eh_lingua} marca as categorias que
#' são língua (folha da hierarquia abaixo do tronco); as demais são tronco, família ou
#' resposta residual ("Não determinada", "Não sabe", "Mal definida").
#'
#' @inheritParams ibge_censo_pop_ti
#' @param tamanho_lote Categorias por requisição.
#'
#' @return \code{tibble} no formato de \code{\link{ibge_sidra}}, mais \code{nivel_lingua} e
#'   \code{eh_lingua}.
#'
#' @export
ibge_censo_lingua_ti <- function(nivel = "n1125", tamanho_lote = 60, max_tries = 5, verbose = TRUE) {
  m <- ibge_sidra_metadados(10402, max_tries, verbose)
  cats <- m$categorias[m$categorias$classificacao == "2105", ]
  niv <- cats$nivel
  folha <- c(niv[-1] <= niv[-length(niv)], TRUE) & niv > 0
  d <- ibge_sidra(10402, nivel, variaveis = 5140, periodos = "all",
                  classificacoes = list(c2105 = cats$categoria, c2112 = 80729),
                  lote_classificacao = "2105", tamanho_lote = tamanho_lote,
                  max_tries = max_tries, verbose = verbose)
  col <- .sidra_coluna_classificacao(d, cats$categoria)
  d <- d[!(d$situacao %in% "zero absoluto"), ]
  i <- match(d[[col]], cats$categoria)
  d$nivel_lingua <- niv[i]
  d$eh_lingua <- folha[i]
  d
}

#' Acha a coluna de código que contém as categorias pedidas
#' @keywords internal
#' @noRd
.sidra_coluna_classificacao <- function(d, categorias) {
  cols <- grep("_codigo$", setdiff(names(d), "codigo_localidade"), value = TRUE)
  cols[which.max(vapply(cols, function(cc) mean(d[[cc]] %in% categorias), numeric(1)))]
}

#' Perguntas do questionário de localidades indígenas do Censo 2022 no SIDRA
#'
#' Tabela -> variável (10723 = todas as localidades; 10724 = localidades com escola) e
#' classificações-pergunta.
#' @keywords internal
#' @noRd
.censo_localidades_perguntas <- function() {
  list(
    "10603" = list(variavel = "10723", perguntas = c("2288", "2289")),
    "10605" = list(variavel = "10723", perguntas = c("2290", "2293", "2294")),
    "10607" = list(variavel = "10723", perguntas = "2295"),
    "10609" = list(variavel = "10723", perguntas = c("2296", "2297")),
    "10611" = list(variavel = "10723", perguntas = "2298"),
    "10613" = list(variavel = "10723", perguntas = c("2299", "2300", "2301")),
    "10615" = list(variavel = "10723", perguntas = "2302"),
    "10617" = list(variavel = "10724", perguntas = c("2304", "2305")),
    "10619" = list(variavel = "10724", perguntas = c("2307", "2308", "2309")),
    "10621" = list(variavel = "10724", perguntas = c("2310", "2312", "2313")),
    "10623" = list(variavel = "10723", perguntas = "2314"),
    "10625" = list(variavel = "10723", perguntas = c("2315", "2316", "2317")),
    "10627" = list(variavel = "10723", perguntas = "2318"),
    "10629" = list(variavel = "10723", perguntas = "2380")
  )
}

#' Localidades indígenas em Terras Indígenas: infraestrutura, serviços e práticas (Censo 2022)
#'
#' @description As 14 tabelas do questionário de localidades indígenas do Censo 2022 por TI
#' (10603 a 10629): qualidade da água, segurança alimentar, espaços comunitários, energia e
#' água, telecomunicações, centros urbanos e transporte, escolas, atendimento de saúde e
#' práticas culturais. Uma consulta por pergunta, com as demais classificações no total;
#' a linha \code{resposta == "Total"} de cada pergunta é o número de localidades que
#' responderam (denominador do percentual). Algumas perguntas admitem mais de uma resposta.
#'
#' @inheritParams ibge_censo_pop_ti
#' @param tabelas Códigos das tabelas; padrão, as 14.
#'
#' @return \code{tibble}: \code{tabela}, \code{universo} (\code{"todas as localidades"} ou
#'   \code{"localidades com escola"}), \code{codigo_pergunta}, \code{pergunta},
#'   \code{codigo_localidade}, \code{localidade}, \code{codigo_resposta}, \code{resposta},
#'   \code{valor} (localidades) e \code{situacao}.
#'
#' @export
ibge_censo_localidades_ti <- function(nivel = "n1125", tabelas = names(.censo_localidades_perguntas()),
                                      max_tries = 5, verbose = TRUE) {
  def <- .censo_localidades_perguntas()
  tabelas <- as.character(tabelas)
  fora <- setdiff(tabelas, names(def))
  if (length(fora)) stop("Tabelas fora do questionário de localidades: ", paste(fora, collapse = ", "), call. = FALSE)
  dplyr::bind_rows(lapply(tabelas, function(tab) {
    m <- ibge_sidra_metadados(tab, max_tries, verbose)
    cats <- m$categorias
    total_de <- function(id) cats$categoria[cats$classificacao == id & cats$nome_categoria == "Total"][1]
    dplyr::bind_rows(lapply(def[[tab]]$perguntas, function(pergunta) {
      outras <- setdiff(unique(cats$classificacao), pergunta)
      cl <- c(stats::setNames(list("all"), pergunta),
              stats::setNames(lapply(outras, total_de), outras))
      d <- ibge_sidra(tab, nivel, variaveis = def[[tab]]$variavel, periodos = 2022, classificacoes = cl,
                      max_tries = max_tries, verbose = verbose)
      col <- .sidra_coluna_classificacao(d, cats$categoria[cats$classificacao == pergunta])
      tibble::tibble(
        tabela = tab,
        universo = if (def[[tab]]$variavel == "10724") "localidades com escola" else "todas as localidades",
        codigo_pergunta = pergunta,
        pergunta = trimws(gsub("\\s+", " ", unique(cats$nome_classificacao[cats$classificacao == pergunta]))),
        codigo_localidade = d$codigo_localidade, localidade = d$localidade,
        codigo_resposta = d[[col]], resposta = d[[sub("_codigo$", "", col)]],
        valor = d$valor, situacao = d$situacao
      )
    }))
  }))
}
