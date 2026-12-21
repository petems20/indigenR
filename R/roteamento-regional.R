# Grafo multimodal regional unificado (estrada + rio com correnteza + balsa), porta do método
# calibrado no levantamento da CR-BTPJAM (nov/2026) para o pacote. Método, calibração e
# armadilhas: dev/proposta-acessibilidade-regional.md e o tema `acessibilidade-multimodal` da
# base de conhecimento que o originou.

# ---------------------------------------------------------------------------
# Padrões calibrados (Baixo Amazonas, nov/2026) — recalibrar ao mudar de bacia
# ---------------------------------------------------------------------------

#' Perfis de embarcação calibrados por tempos publicados (cheia/vazante)
#'
#' `v`: velocidade em água parada em rio grande; `v_pequeno`: rabeta/voadeira em rio pequeno;
#' `c_principal`: correnteza do rio principal; `c_outros`: correnteza dos demais rios.
#' @keywords internal
#' @noRd
.regional_perfis_padrao <- function() {
  list(
    barco_cheia = list(v = 23.0, v_pequeno = 12.0, c_principal = 3.5, c_outros = 1.5),
    barco_vazante = list(v = 20.0, v_pequeno = 8.0, c_principal = 2.5, c_outros = 1.0),
    voadeira_cheia = list(v = 45.0, v_pequeno = 12.0, c_principal = 3.5, c_outros = 1.5),
    voadeira_vazante = list(v = 40.0, v_pequeno = 8.0, c_principal = 2.5, c_outros = 1.0)
  )
}

#' Velocidade de estrada por classe do OSM (km/h): pavimentada, não pavimentada/desconhecida
#' @keywords internal
#' @noRd
.regional_vel_estrada <- function() {
  data.frame(
    classe = c("motorway", "trunk", "primary", "secondary", "tertiary", "unclassified",
               "residential", "service", "living_street", "track"),
    v_pav = c(80, 70, 65, 55, 50, 40, 30, 20, 20, 25),
    v_nao_pav = c(50, 40, 40, 35, 30, 25, 20, 15, 15, 15),
    stringsAsFactors = FALSE
  )
}

#' Valor de `surface` do OSM que conta como pavimentado
#' @keywords internal
#' @noRd
.regional_pavimento <- function() {
  c("asphalt", "paved", "concrete", "concrete:plates", "paving_stones", "chipseal")
}

#' Nomes de rio com a correnteza do rio principal (Amazonas/Solimões no caso calibrado)
#' @keywords internal
#' @noRd
.regional_regex_principais <- function() {
  "Amazonas|Solim(o|õ)es"
}

#' Nomes de rio grande (barco/voadeira em vez de rabeta no canal sinuoso)
#' @keywords internal
#' @noRd
.regional_regex_grandes <- function() {
  "Amazonas|Tapaj|Trombetas|Hidrovia|Arapiuns|Nhamund|Andir|Mau(e|é)s"
}

#' Parâmetros geométricos do método (ver dev/proposta-acessibilidade-regional.md)
#' @keywords internal
#' @noRd
.regional_parametros <- function() {
  list(
    juncao_osm_bc250_m = 300,  # ligação entre as redes fluviais do OSM e do BC250
    transbordo_m = 300,        # porto/trapiche implícito: nó de estrada <-> nó de rio
    transbordo_h = 0.5,
    transbordo_largo_km = 5,   # cidade na margem de rio largo alcança a linha central
    travessia_kmh = 15,
    faixa_principal_km = 5,    # paranás sem nome junto ao leito do rio principal
    balsa_max_km = 30,         # rotas de barco longas do OSM ficam de fora
    espera_balsa_h = 0.5,
    ferry_liga_km = 1,         # nós de rota de balsa ligados à rede estrada/rio
    ferry_liga_h = 0.1,
    fator_estrada = 0.65,      # calibrado pelo ônibus Itaituba->Santarém
    ponta_kmh = 4.0,           # ponta de acesso (trilha/canoa) da localidade à rede
    ponta_max_km = 25
  )
}

# ---------------------------------------------------------------------------
# Helpers geométricos
# ---------------------------------------------------------------------------

#' Distância haversine (km) vetorizada
#' @keywords internal
#' @noRd
.regional_hav_km <- function(lon1, lat1, lon2, lat2) {
  lon1 <- lon1 * pi / 180; lat1 <- lat1 * pi / 180
  lon2 <- lon2 * pi / 180; lat2 <- lat2 * pi / 180
  a <- sin((lat2 - lat1) / 2)^2 + cos(lat1) * cos(lat2) * sin((lon2 - lon1) / 2)^2
  6371 * 2 * asin(pmin(sqrt(a), 1))
}

#' Projeção equirretangular local (km), mesma da implementação de referência
#' @keywords internal
#' @noRd
.regional_xy_km <- function(lon, lat, lat0) {
  cbind(lon * 111.32 * cos(lat0 * pi / 180), lat * 110.57)
}

#' Explode um sf de LINESTRINGs em arestas (data.table), vetorizado
#'
#' Cada par de vértices consecutivos da mesma linha vira uma aresta, com os atributos da linha
#' repetidos e `linha_idx` apontando a linha de origem. `prefixo`/`casas` controlam a chave de
#' nó: OSM usa 7 casas (precisão nativa dos nós), BC250 usa 6.
#' @keywords internal
#' @noRd
.regional_arestas_de_linhas <- function(sf_linhas, modo, prefixo, casas) {
  u_key <- v_key <- u_lon <- u_lat <- v_lon <- v_lat <- km <- linha_idx <- modo_col <- NULL
  vazio <- data.table::data.table(
    u_key = character(), u_lon = numeric(), u_lat = numeric(),
    v_key = character(), v_lon = numeric(), v_lat = numeric(),
    km = numeric(), modo = character(), linha_idx = integer()
  )
  if (nrow(sf_linhas) == 0) return(vazio)

  m <- sf::st_coordinates(sf::st_geometry(sf_linhas))
  if (ncol(m) < 3) {
    stop("Geometria inesperada (sem indice de linha) no modo: ", modo, call. = FALSE)
  }
  l <- m[, ncol(m)]
  n <- nrow(m)
  if (n < 2) return(vazio)

  idx <- which(l[-n] == l[-1])
  if (length(idx) == 0) return(vazio)

  fmt <- paste0(prefixo, "%.", casas, "f|%.", casas, "f")
  attrs <- data.table::as.data.table(sf::st_drop_geometry(sf_linhas))
  arestas <- data.table::data.table(
    u_key = sprintf(fmt, m[idx, 1], m[idx, 2]),
    u_lon = m[idx, 1], u_lat = m[idx, 2],
    v_key = sprintf(fmt, m[idx + 1, 1], m[idx + 1, 2]),
    v_lon = m[idx + 1, 1], v_lat = m[idx + 1, 2],
    km = .regional_hav_km(m[idx, 1], m[idx, 2], m[idx + 1, 1], m[idx + 1, 2]),
    modo = modo
  )
  arestas$linha_idx <- l[idx]
  cbind(arestas, attrs[arestas$linha_idx, ])
}

# ---------------------------------------------------------------------------
# Montagem do grafo
# ---------------------------------------------------------------------------

#' Grafo multimodal regional unificado (estrada + rio com correnteza + balsa)
#'
#' @description
#' Monta, para um recorte espacial, um grafo direcionado único com três modos de deslocamento
#' — estrada, rio e balsa — ligados por transbordos, e com o sentido do fluxo dos rios
#' inferido pela distância à foz. É a porta para o método de acessibilidade multimodal
#' calibrado no Baixo Amazonas (nov/2026): com ele, uma consulta pode achar tanto a rota
#' pura (só estrada, só rio) quanto a \strong{rota mista} (caminhão até o porto + barco até
#' a aldeia), e calcular tempos em lote para muitas origens e destinos de uma vez
#' (\code{\link{tempos_multimodal_regional}}).
#'
#' @details
#' \itemize{
#'   \item \strong{Insumos} (baixe antes; a função não baixa sozinha):
#'     \code{\link{bc250_baixa_base}} — o OSM não tem a linha central do Rio Amazonas, sem o
#'     BC250 o leito principal some da rede — e \code{\link{osm_multimodal_baixa_base}}
#'     (rios, estradas e balsas do extrato OSM da região).
#'   \item \strong{Sentido do fluxo}: distância de cada nó fluvial até a foz pela rede
#'     fluvial (Dijkstra); aresta que se aproxima da foz é a jusante. Com `ponto_foz = NULL`,
#'     usa-se o nó fluvial de maior longitude entre os rios que casam com
#'     `regex_principais` — adequado a bacias que drenam para leste dentro do recorte (o caso
#'     calibrado); para outro desenho, passe `c(lon, lat)` explícito.
#'   \item \strong{Rio pequeno} (nome fora de `regex_grandes`) anda a `v_pequeno` (rabeta/
#'     voadeira em canal sinuoso): é o que elimina o falso atalho pela cabeceira de rio
#'     pequeno. A correnteza do rio principal se estende a paranás/canais sem nome a até
#'     5 km do leito nomeado.
#'   \item \strong{Transbordos}: nó de estrada a até 300 m de nó de rio (porto/trapiche
#'     implícito, 30 min); a até 5 km de rio grande (travessia a 15 km/h); balsa = rota de
#'     barco do OSM de até 30 km (30 min de espera), com seus nós ligados à rede a 1 km.
#'   \item \strong{Estrada}: velocidade por classe e revestimento do OSM, multiplicada por
#'     `params$fator_estrada` (0,65, calibrado pelo ônibus).
#'   \item \strong{Perfis}: a calibração é regional (Baixo Amazonas). Recalibre os perfis ao
#'     usar em outra bacia — ver `dev/proposta-acessibilidade-regional.md` e
#'     `dev/validacao-regional.R`.
#' }
#'
#' @param bbox Recorte do grafo, `c(xmin, ymin, xmax, ymax)` em graus (EPSG:4326).
#' @param ponto_foz Ponto `c(lon, lat)` da foz (ou do limite de jusante do recorte) a partir
#'   do qual a rede fluvial é orientada. `NULL` = auto (ver `@details`).
#' @param perfis Lista nomeada de perfis de embarcação, cada um com `v`, `v_pequeno`,
#'   `c_principal` e `c_outros` (ver \code{\link{tempos_multimodal_regional}}). Os perfis só
#'   são usados no cálculo de tempos; aqui ficam guardados no objeto como padrão.
#' @param regex_principais Regex de nomes de rio com correnteza do rio principal
#'   (`c_principal`, estendida a 5 km do leito). Padrão calibrado: Amazonas/Solimões.
#' @param regex_grandes Regex de nomes de rio grande (velocidade `v` em vez de `v_pequeno`).
#'   Padrão calibrado para o Baixo Amazonas.
#' @param cache_dir Diretório de cache do pacote (onde estão as bases locais).
#' @param verbose Se `TRUE`, imprime mensagens de progresso da montagem.
#'
#' @return Objeto (lista com classe `indigenR_grafo_regional`) com o grafo `igraph`
#'   direcionado (`g`), a tabela de nós (`nos`: `idx`, `key`, `lon`, `lat`), os metadados das
#'   arestas dirigidas (`arestas_dir`, usados para ponderar por perfil), os índices da maior
#'   componente fortemente conexa (`principal_idx`), os perfis e os parâmetros. Passe-o a
#'   \code{\link{tempos_multimodal_regional}}.
#'
#' @seealso \code{\link{bc250_baixa_base}}, \code{\link{osm_multimodal_baixa_base}},
#'   \code{\link{tempos_multimodal_regional}}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' bc250_baixa_base()
#' osm_multimodal_baixa_base("north")
#' g <- grafo_multimodal_regional(c(-60.8, -8.0, -51.9, 1.9))
#' }
grafo_multimodal_regional <- function(bbox,
                                      ponto_foz = NULL,
                                      perfis = .regional_perfis_padrao(),
                                      regex_principais = .regional_regex_principais(),
                                      regex_grandes = .regional_regex_grandes(),
                                      cache_dir = tools::R_user_dir("indigenR", "cache"),
                                      verbose = TRUE) {
  stopifnot(length(bbox) == 4, all(is.finite(bbox)))
  params <- .regional_parametros()

  ## ---- insumos ------------------------------------------------------------

  if (verbose) message("Grafo regional — lendo bases locais (recorte do bbox)")
  rios_osm <- .osm_multimodal_le(bbox, "rios", cache_dir)
  estradas <- .osm_multimodal_le(bbox, "estradas", cache_dir)
  balsas <- .osm_multimodal_le(bbox, "balsas", cache_dir)
  rios_bc <- .bc250_le_rios(bbox, cache_dir)

  if (is.null(rios_osm)) {
    stop("Sem base OSM multimodal cobrindo a area. Rode indigenR::osm_multimodal_baixa_base(\"<regiao>\") antes.",
         call. = FALSE)
  }
  if (is.null(rios_bc)) {
    stop("Sem base do BC250 no cache. Rode indigenR::bc250_baixa_base() antes.",
         call. = FALSE)
  }
  if (is.null(estradas)) estradas <- rios_osm[0, ]
  if (is.null(balsas)) balsas <- rios_osm[0, ]

  ## ---- arestas de linhas ----------------------------------------------------

  if (verbose) message("Grafo regional — explodindo linhas em arestas")
  a_rio_osm <- .regional_arestas_de_linhas(rios_osm, "rio", "o:", 7)
  if (!"name" %in% names(a_rio_osm)) a_rio_osm$nome <- NA_character_
  else data.table::setnames(a_rio_osm, "name", "nome")
  a_est <- .regional_arestas_de_linhas(estradas, "estrada", "o:", 7)
  a_balsa <- .regional_arestas_de_linhas(balsas, "balsa", "o:", 7)
  if (!"name" %in% names(a_balsa)) a_balsa$nome <- NA_character_
  else data.table::setnames(a_balsa, "name", "nome")
  a_rio_bc <- .regional_arestas_de_linhas(rios_bc, "rio", "b:", 6)

  ## ---- nós --------------------------------------------------------------------

  if (verbose) message("Grafo regional — consolidando nós")
  nos <- data.table::rbindlist(list(
    a_rio_osm[, .(key = u_key, lon = u_lon, lat = u_lat)],
    a_rio_osm[, .(key = v_key, lon = v_lon, lat = v_lat)],
    a_est[, .(key = u_key, lon = u_lon, lat = u_lat)],
    a_est[, .(key = v_key, lon = v_lon, lat = v_lat)],
    a_balsa[, .(key = u_key, lon = u_lon, lat = u_lat)],
    a_balsa[, .(key = v_key, lon = v_lon, lat = v_lat)],
    a_rio_bc[, .(key = u_key, lon = u_lon, lat = u_lat)],
    a_rio_bc[, .(key = v_key, lon = v_lon, lat = v_lat)]
  ))
  nos <- unique(nos)
  data.table::setorder(nos, key)
  nos[, idx := .I]
  a_rio_osm[, from := match(u_key, nos$key)][, to := match(v_key, nos$key)]
  a_est[, from := match(u_key, nos$key)][, to := match(v_key, nos$key)]
  a_balsa[, from := match(u_key, nos$key)][, to := match(v_key, nos$key)]
  a_rio_bc[, from := match(u_key, nos$key)][, to := match(v_key, nos$key)]
  N <- nrow(nos)
  lat0 <- mean(nos$lat)
  xy <- .regional_xy_km(nos$lon, nos$lat, lat0)

  ## ---- junções OSM x BC250 ------------------------------------------------------

  if (verbose) message("Grafo regional — unindo as redes fluviais do OSM e do BC250")
  nos_rio_osm <- unique(c(a_rio_osm$from, a_rio_osm$to))
  nos_rio_bc <- unique(c(a_rio_bc$from, a_rio_bc$to))
  a_junc <- data.table::data.table(from = integer(), to = integer(),
                                   km = numeric(), nome = NA_character_)
  if (length(nos_rio_osm) > 0 && length(nos_rio_bc) > 0) {
    knn <- FNN::get.knnx(data = xy[nos_rio_bc, , drop = FALSE],
                         query = xy[nos_rio_osm, , drop = FALSE], k = 1)
    ok <- knn$nn.dist[, 1] * 1000 <= params$juncao_osm_bc250_m
    a_junc <- data.table::data.table(
      from = nos_rio_osm[ok],
      to = nos_rio_bc[knn$nn.index[ok, 1]],
      km = knn$nn.dist[ok, 1],
      nome = NA_character_
    )
    a_junc <- unique(a_junc[from != to], by = c("from", "to"))
  }

  a_rio <- data.table::rbindlist(list(
    a_rio_osm[, .(from, to, km, nome)],
    a_rio_bc[, .(from, to, km, nome)],
    a_junc[, .(from, to, km, nome)]
  ), use.names = TRUE)

  ## ---- sentido do fluxo: distância à foz ------------------------------------------

  if (verbose) message("Grafo regional — orientando o fluxo pela distancia a foz")
  if (nrow(a_rio) == 0) {
    stop("Nenhum trecho de rio no recorte pedido; o grafo regional precisa de rede fluvial.",
         call. = FALSE)
  }
  g_fluvial <- igraph::make_graph(
    as.integer(t(cbind(a_rio$from, a_rio$to))), n = N, directed = FALSE
  )
  igraph::E(g_fluvial)$weight <- a_rio$km

  nos_principais <- unique(c(
    a_rio$from[!is.na(a_rio$nome) & grepl(regex_principais, a_rio$nome)],
    a_rio$to[!is.na(a_rio$nome) & grepl(regex_principais, a_rio$nome)]
  ))
  if (!is.null(ponto_foz)) {
    stopifnot(length(ponto_foz) == 2)
    xy_foz <- .regional_xy_km(ponto_foz[1], ponto_foz[2], lat0)
    nos_fluviais <- unique(c(a_rio$from, a_rio$to))
    no_foz <- nos_fluviais[FNN::get.knnx(
      data = xy[nos_fluviais, , drop = FALSE], query = matrix(xy_foz, 1), k = 1
    )$nn.index[1]]
  } else {
    if (length(nos_principais) == 0) {
      stop(
        "Nenhum rio casa com regex_principais (\"", regex_principais, "\") no recorte; nao ",
        "e possivel detectar a foz automaticamente. Passe ponto_foz = c(lon, lat) explicito ",
        "ou ajuste o regex.", call. = FALSE
      )
    }
    no_foz <- nos_principais[which.max(nos$lon[nos_principais])]
    if (verbose) {
      message("Grafo regional — foz automatica: no fluvial de maior longitude entre os rios ",
              "que casam com regex_principais (confira, ou passe ponto_foz explicito).")
    }
  }
  d_foz <- as.numeric(igraph::distances(
    g_fluvial, v = no_foz, weights = igraph::E(g_fluvial)$weight
  ))

  ## ---- flags das arestas de rio ----------------------------------------------------

  du <- d_foz[a_rio$from]
  dv <- d_foz[a_rio$to]
  a_rio[, ligado := is.finite(du) & is.finite(dv)]
  a_rio[, jusante := dv < du]
  a_rio[, principal := !is.na(nome) & grepl(regex_principais, nome)]
  a_rio[, grande := !is.na(nome) & grepl(regex_grandes, nome)]

  # correnteza do rio principal estende a paranas/canais sem nome a ate 5 km do leito
  nos_princ <- unique(c(a_rio$from[a_rio$principal], a_rio$to[a_rio$principal]))
  if (length(nos_princ) > 0) {
    sem_nome <- which(is.na(a_rio$nome))
    if (length(sem_nome) > 0) {
      dd <- FNN::get.knnx(
        data = xy[nos_princ, , drop = FALSE],
        query = xy[a_rio$from[sem_nome], , drop = FALSE], k = 1
      )$nn.dist[, 1]
      a_rio$principal[sem_nome] <- dd <= params$faixa_principal_km
    }
  }
  a_rio[, grande := grande | principal]

  ## ---- balsas: só travessias curtas --------------------------------------------------

  if (nrow(a_balsa) > 0) {
    way_km <- a_balsa[, .(way_km = sum(km)), by = linha_idx]
    a_balsa <- a_balsa[linha_idx %in% way_km$linha_idx[way_km$way_km <= params$balsa_max_km]]
  }

  ## ---- transbordos --------------------------------------------------------------------

  if (verbose) message("Grafo regional — ligando estrada, rio e balsa por transbordos")
  nos_est <- unique(c(a_est$from, a_est$to))
  nos_rio <- unique(c(a_rio$from, a_rio$to))
  nos_grande <- unique(c(a_rio$from[a_rio$grande], a_rio$to[a_rio$grande]))
  nos_balsa <- unique(c(a_balsa$from, a_balsa$to))

  liga <- function(query_nos, data_nos, raio_km, h_fixo, travessia = FALSE) {
    if (length(query_nos) == 0 || length(data_nos) == 0) {
      return(data.table::data.table(from = integer(), to = integer(),
                                    d_km = numeric(), h = numeric()))
    }
    knn <- FNN::get.knnx(data = xy[data_nos, , drop = FALSE],
                         query = xy[query_nos, , drop = FALSE], k = 1)
    ok <- knn$nn.dist[, 1] <= raio_km
    if (!any(ok)) {
      return(data.table::data.table(from = integer(), to = integer(),
                                    d_km = numeric(), h = numeric()))
    }
    out <- data.table::data.table(
      from = query_nos[ok],
      to = data_nos[knn$nn.index[ok, 1]],
      d_km = knn$nn.dist[ok, 1]
    )
    out <- out[from != to]
    out[, h := if (travessia) params$transbordo_h + d_km / params$travessia_kmh else h_fixo]
    out[]
  }

  tb_pequeno <- liga(nos_est, nos_rio, params$transbordo_m / 1000, params$transbordo_h)
  tb_largo <- liga(setdiff(nos_est, tb_pequeno$from), nos_grande,
                   params$transbordo_largo_km, params$transbordo_h, travessia = TRUE)
  tb_balsa <- liga(nos_balsa, c(nos_est, nos_rio), params$ferry_liga_km, params$ferry_liga_h)
  tb <- data.table::rbindlist(list(tb_pequeno, tb_largo, tb_balsa))
  tb <- unique(tb, by = c("from", "to"))

  ## ---- arestas dirigidas ------------------------------------------------------------

  if (verbose) message("Grafo regional — montando arestas dirigidas")
  # velocidade de estrada por aresta (nao depende do perfil)
  vel_tbl <- .regional_vel_estrada()
  a_est[, classe := sub("_link$", "", highway)]
  a_est[, v_pav := vel_tbl$v_pav[match(classe, vel_tbl$classe)]]
  a_est[, v_nao_pav := vel_tbl$v_nao_pav[match(classe, vel_tbl$classe)]]
  a_est[is.na(v_pav), `:=`(v_pav = 20, v_nao_pav = 15)]
  a_est[, vel_estrada := data.table::fifelse(
    !is.na(surface) & surface %in% .regional_pavimento(), v_pav, v_nao_pav
  )]

  dir_da <- function(dt) {
    ida <- data.table::copy(dt)
    volta <- data.table::copy(dt)
    data.table::setnames(volta, c("from", "to"), c("to", "from"))
    if ("jusante" %in% names(volta)) volta[, jusante := !jusante]
    rbind(ida, volta)
  }

  e_est <- dir_da(a_est[, .(from, to, km, vel_estrada)])[, modo := "estrada"]
  e_rio <- dir_da(a_rio[, .(from, to, km, ligado, jusante, principal, grande)])[, modo := "rio"]
  e_balsa <- dir_da(a_balsa[, .(from, to, km)])[, modo := "balsa"]
  e_tb <- rbind(tb[, .(from, to, km = 0, h)],
                tb[, .(from = to, to = from, km = 0, h)])[, modo := "transbordo"]

  for (e in list(e_est, e_rio, e_balsa, e_tb)) {
    for (col in c("vel_estrada", "ligado", "jusante", "principal", "grande", "h", "km")) {
      if (!col %in% names(e)) data.table::set(e, j = col, value = NA)
    }
  }
  arestas_dir <- data.table::rbindlist(list(e_est, e_rio, e_balsa, e_tb), use.names = TRUE)
  arestas_dir[is.na(arestas_dir$h), h := 0]

  ## ---- igraph e componente principal --------------------------------------------------

  if (verbose) {
    message(sprintf(
      "Grafo regional — %d nos, %d arestas dirigidas (%s)",
      N, nrow(arestas_dir),
      paste(names(table(arestas_dir$modo)), as.integer(table(arestas_dir$modo)),
            sep = ":", collapse = " ")
    ))
  }
  g <- igraph::make_graph(
    as.integer(t(cbind(arestas_dir$from, arestas_dir$to))), n = N, directed = TRUE
  )

  if (verbose) message("Grafo regional — componente fortemente conexa principal")
  comp <- igraph::components(g, mode = "strong")
  principal_idx <- which(comp$membership == which.max(comp$csize))
  if (verbose) {
    message(sprintf("Grafo regional — componente principal: %d de %d nos",
                    length(principal_idx), N))
  }

  out <- list(
    g = g,
    nos = nos,
    arestas_dir = arestas_dir,
    principal_idx = principal_idx,
    no_foz = no_foz,
    bbox = as.numeric(bbox),
    perfis = perfis,
    params = params,
    lat0 = lat0,
    n_nos = N
  )
  class(out) <- "indigenR_grafo_regional"
  out
}

# ---------------------------------------------------------------------------
# Pesos por perfil e tempos em lote
# ---------------------------------------------------------------------------

#' Pesos (horas) de todas as arestas dirigidas para um perfil de embarcação
#' @keywords internal
#' @noRd
.regional_pesos <- function(grafo, perfil) {
  a <- grafo$arestas_dir
  p <- grafo$params
  w <- numeric(nrow(a))

  i <- a$modo == "transbordo"
  w[i] <- a$h[i]

  i <- a$modo == "balsa"
  w[i] <- a$km[i] / perfil$v + p$espera_balsa_h

  i <- a$modo == "estrada"
  w[i] <- a$km[i] / (a$vel_estrada[i] * p$fator_estrada)

  i <- a$modo == "rio"
  grande <- a$grande[i]
  vb <- ifelse(grande, perfil$v, perfil$v_pequeno)
  c <- ifelse(a$principal[i], perfil$c_principal,
              ifelse(!a$ligado[i], 0,
                     ifelse(grande, perfil$c_outros, min(perfil$c_outros, 1))))
  v_eff <- ifelse(a$jusante[i], vb + c, vb - c)
  w[i] <- a$km[i] / pmax(v_eff, 1e-6)

  pmax(w, 1e-6)
}

#' Tempos de deslocamento multimodal em lote, por perfil, ida e volta
#'
#' @description
#' Calcula, sobre o grafo de \code{\link{grafo_multimodal_regional}}, o tempo de deslocamento
#' entre cada origem e cada destino — para cada perfil de embarcação, nos dois sentidos
#' (\strong{ida}: origem -> destino; \strong{volta}: destino -> origem; diferem por causa da
#' correnteza). Todas as origens de uma consulta compartilham o mesmo Dijkstra multi-origem
#' por perfil: em vez de uma chamada por par (como \code{\link{rotear_multimodal}}), uma
#' bacia inteira com centenas de localidades sai em segundos.
#'
#' Cada ponto é encaixado (snap) no nó mais próximo da maior componente fortemente conexa da
#' rede; a ponta de acesso (trilha/canoa até a rede) entra no tempo a `ponta_kmh`, descartada
#' se exceder `ponta_max_km` (localidade isolada demais para o modelo — tempo `NA`).
#'
#' Os perfis padrão vêm calibrados para o Baixo Amazonas (barco de linha e voadeira, na cheia
#' e na vazante; ver `dev/proposta-acessibilidade-regional.md`). A saída costuma ser lida
#' como faixa: do perfil mais rápido (voadeira na cheia) ao mais lento (barco na vazante).
#' Ressalvas fixas ao citar: estimativa de deslocamento contínuo (sem espera de embarcação,
#' sem pernoite); cachoeiras e corredeiras não modeladas; na vazante extrema, localidades
#' que o modelo dá como acessíveis podem ficar isoladas.
#'
#' @param grafo Objeto de \code{\link{grafo_multimodal_regional}}.
#' @param origens,destinos Pontos: `sf`/`sfc` POINT, `matrix`/`data.frame` com 2 colunas
#'   (lon, lat) ou `c(lon, lat)` único (ver \code{\link{rotear_multimodal}}). Cada linha é
#'   uma origem/destino (a saída referencia pela ordem).
#' @param perfis Lista nomeada (elementos com `v`, `v_pequeno`, `c_principal`, `c_outros`).
#'   `NULL` = os perfis guardados no grafo.
#' @param ponta_kmh Velocidade (km/h) da ponta de acesso. `NULL` = padrão do método (4).
#' @param ponta_max_km Distância máxima (km) de ponta de acesso aceitável. `NULL` = 25.
#' @param verbose Se `TRUE`, imprime mensagens de progresso.
#'
#' @return Um tibble, uma linha por `origem` x `destino` x `perfil`, com `origem_id`,
#'   `destino_id` (ordem de entrada), `no_origem`, `no_destino` (nós da rede),
#'   `ponta_origem_km`, `ponta_destino_km`, `h_ida`, `h_volta` e `viavel` (`FALSE` quando
#'   alguma ponta excede o máximo ou não há caminho conectado; tempos `NA`).
#'
#' @seealso \code{\link{grafo_multimodal_regional}}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' g <- grafo_multimodal_regional(c(-60.8, -8.0, -51.9, 1.9))
#' tempos_multimodal_regional(
#'   g,
#'   origens = matrix(c(-55.98, -4.28, -60.02, -3.13), ncol = 2, byrow = TRUE),
#'   destinos = matrix(c(-54.71, -2.42), ncol = 2)
#' )
#' }
tempos_multimodal_regional <- function(grafo,
                                       origens,
                                       destinos,
                                       perfis = NULL,
                                       ponta_kmh = NULL,
                                       ponta_max_km = NULL,
                                       verbose = FALSE) {
  if (!inherits(grafo, "indigenR_grafo_regional")) {
    stop("`grafo` deve vir de indigenR::grafo_multimodal_regional().", call. = FALSE)
  }
  if (is.null(perfis)) perfis <- grafo$perfis
  if (is.null(names(perfis)) || all(names(perfis) == "")) {
    names(perfis) <- paste0("perfil_", seq_along(perfis))
  }
  if (is.null(ponta_kmh)) ponta_kmh <- grafo$params$ponta_kmh
  if (is.null(ponta_max_km)) ponta_max_km <- grafo$params$ponta_max_km

  o <- .padroniza_pontos(origens)
  d <- .padroniza_pontos(destinos)
  o_ll <- sf::st_coordinates(sf::st_transform(o, 4326))[, 1:2, drop = FALSE]
  d_ll <- sf::st_coordinates(sf::st_transform(d, 4326))[, 1:2, drop = FALSE]
  n_o <- nrow(o_ll)
  n_d <- nrow(d_ll)

  xy_princ <- .regional_xy_km(grafo$nos$lon[grafo$principal_idx],
                              grafo$nos$lat[grafo$principal_idx], grafo$lat0)
  snap <- function(ll) {
    xy_q <- .regional_xy_km(ll[, 1], ll[, 2], grafo$lat0)
    knn <- FNN::get.knnx(data = xy_princ, query = xy_q, k = 1)
    list(no = grafo$principal_idx[knn$nn.index[, 1]],
         ponta_km = knn$nn.dist[, 1])
  }
  so <- snap(o_ll)
  sd <- snap(d_ll)
  ponta_ok_o <- so$ponta_km <= ponta_max_km
  ponta_ok_d <- sd$ponta_km <= ponta_max_km

  grade <- expand.grid(origem_id = seq_len(n_o), destino_id = seq_len(n_d))
  m_par <- cbind(so$no[grade$origem_id], sd$no[grade$destino_id])
  ponta_h <- so$ponta_km[grade$origem_id] / ponta_kmh +
    sd$ponta_km[grade$destino_id] / ponta_kmh

  res <- vector("list", length(perfis))
  for (k in seq_along(perfis)) {
    nome_perfil <- names(perfis)[k]
    if (verbose) message("Tempos multimodal — perfil ", nome_perfil)
    igraph::E(grafo$g)$weight <- .regional_pesos(grafo, perfis[[k]])
    m_ida <- igraph::distances(grafo$g, v = unique(so$no), to = unique(sd$no), mode = "out")
    m_volta <- igraph::distances(grafo$g, v = unique(so$no), to = unique(sd$no), mode = "in")
    # mapa dos nos consultados de volta para as posicoes de origem/destino
    ki_o <- match(so$no, unique(so$no))
    ki_d <- match(sd$no, unique(sd$no))
    h_ida <- m_ida[cbind(ki_o[grade$origem_id], ki_d[grade$destino_id])] + ponta_h
    h_volta <- m_volta[cbind(ki_o[grade$origem_id], ki_d[grade$destino_id])] + ponta_h
    res[[k]] <- data.frame(
      grade, perfil = nome_perfil,
      no_origem = m_par[, 1], no_destino = m_par[, 2],
      h_ida = as.numeric(h_ida), h_volta = as.numeric(h_volta)
    )
  }

  out <- do.call(rbind, res)
  out$ponta_origem_km <- so$ponta_km[out$origem_id]
  out$ponta_destino_km <- sd$ponta_km[out$destino_id]
  out$viavel <- is.finite(out$h_ida) & is.finite(out$h_volta) &
    ponta_ok_o[out$origem_id] & ponta_ok_d[out$destino_id]
  out$h_ida[!out$viavel] <- NA_real_
  out$h_volta[!out$viavel] <- NA_real_
  tibble::as_tibble(out)
}

#' Rota ótima entre dois pontos na rede multimodal regional
#'
#' @description
#' Reconstrói, para um par de pontos e um perfil de embarcação, o caminho ótimo na rede
#' unificada de \code{\link{grafo_multimodal_regional}} — os trechos que o compõem, por modo
#' (acesso, estrada, rio, balsa, transbordo), com distância, tempo e geometria. É a versão
#' com mapa do tempo devolvido por \code{\link{tempos_multimodal_regional}}: use aquela
#' para consultas em lote e esta quando o caminho importa (desenhar, auditar, descrever o
#' trajeto).
#'
#' O caminho depende do perfil: barco e voadeira, na cheia e na vazante, podem escolher
#' rios e transbordos diferentes — passe o perfil da estação certa. As pontas de acesso
#' (trilha/canoa da localidade até a rede) e os transbordos entre redes (porto implícito,
#' junção OSM/BC250) entram como linha reta; estradas e rios seguem o traçado dos dados de
#' origem.
#'
#' @param grafo Objeto de \code{\link{grafo_multimodal_regional}}.
#' @param origem,destino Um ponto cada: `sf`/`sfc` POINT (1 feature) ou `c(lon, lat)`.
#' @param perfil Nome de um dos perfis do grafo (ex. `"barco_vazante"`) ou lista com `v`,
#'   `v_pequeno`, `c_principal`, `c_outros`. Padrão: o primeiro perfil do grafo.
#'
#' @return Lista com `resumo` (data.frame por trecho: `ordem`, `modal`, `distancia_km`,
#'   `tempo_h`, do acesso de origem ao acesso de destino), `rota` (sf, 1 linha por trecho
#'   com `ordem`, `modal` e MULTILINESTRING), `tempo_total_h`, `distancia_total_km`,
#'   `perfil`, `ponta_origem_km`, `ponta_destino_km`. `NULL` com aviso quando não há
#'   caminho conectado ou a ponta de acesso excede o máximo do método.
#'
#' @seealso \code{\link{grafo_multimodal_regional}}, \code{\link{tempos_multimodal_regional}}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' g <- grafo_multimodal_regional(c(-60.8, -8.0, -51.9, 1.9))
#' r <- rota_multimodal_regional(
#'   g, origem = c(-55.98, -4.28), destino = c(-54.71, -2.42),
#'   perfil = "voadeira_cheia"
#' )
#' r$resumo   # trechos por modo
#' plot(r$rota["modal"])  # espessura/cor por modo
#' }
rota_multimodal_regional <- function(grafo, origem, destino, perfil = NULL) {
  if (!inherits(grafo, "indigenR_grafo_regional")) {
    stop("`grafo` deve vir de indigenR::grafo_multimodal_regional().", call. = FALSE)
  }

  if (is.null(perfil)) {
    nome_perfil <- names(grafo$perfis)[1]
    pf <- grafo$perfis[[nome_perfil]]
  } else if (is.character(perfil)) {
    if (!perfil %in% names(grafo$perfis)) {
      stop("Perfil desconhecido: ", perfil, ". Perfis do grafo: ",
           paste(names(grafo$perfis), collapse = ", "), call. = FALSE)
    }
    nome_perfil <- perfil
    pf <- grafo$perfis[[nome_perfil]]
  } else if (is.list(perfil)) {
    nome_perfil <- "custom"
    pf <- perfil
  } else {
    stop("`perfil` deve ser o nome de um perfil do grafo ou uma lista {v, v_pequeno, c_principal, c_outros}.",
         call. = FALSE)
  }

  o <- .padroniza_ponto(origem)
  d <- .padroniza_ponto(destino)
  o_ll <- sf::st_coordinates(sf::st_transform(o, 4326))[1, 1:2]
  d_ll <- sf::st_coordinates(sf::st_transform(d, 4326))[1, 1:2]

  xy_princ <- .regional_xy_km(grafo$nos$lon[grafo$principal_idx],
                              grafo$nos$lat[grafo$principal_idx], grafo$lat0)
  knn <- FNN::get.knnx(
    data = xy_princ,
    query = .regional_xy_km(c(o_ll[1], d_ll[1]), c(o_ll[2], d_ll[2]), grafo$lat0),
    k = 1
  )
  no_o <- grafo$principal_idx[knn$nn.index[1, 1]]
  no_d <- grafo$principal_idx[knn$nn.index[2, 1]]
  ponta_o <- knn$nn.dist[1, 1]
  ponta_d <- knn$nn.dist[2, 1]

  if (ponta_o > grafo$params$ponta_max_km || ponta_d > grafo$params$ponta_max_km) {
    warning(
      "Ponta de acesso excede o maximo do metodo (origem ", round(ponta_o, 1), " km, destino ",
      round(ponta_d, 1), " km; limite ", grafo$params$ponta_max_km, " km) — localidade isolada ",
      "demais para o modelo.", call. = FALSE
    )
    return(NULL)
  }

  w <- .regional_pesos(grafo, pf)
  igraph::E(grafo$g)$weight <- w
  sp <- igraph::shortest_paths(
    grafo$g, from = no_o, to = no_d, weights = w, output = "epath", mode = "out"
  )
  ep <- as.integer(sp$epath[[1]])

  if (no_o == no_d) {
    warning("Origem e destino caem no mesmo no da rede.", call. = FALSE)
    return(NULL)
  }
  if (length(ep) == 0) {
    warning("Nao ha caminho conectado entre origem e destino na componente principal.", call. = FALSE)
    return(NULL)
  }

  seg <- grafo$arestas_dir[ep, .(from, to, modo)]

  # distancia geometrica por aresta (para o resumo; transbordo/juncao entram retos)
  seg_km <- .regional_hav_km(
    grafo$nos$lon[seg$from], grafo$nos$lat[seg$from],
    grafo$nos$lon[seg$to], grafo$nos$lat[seg$to]
  )
  seg_tempo <- w[ep]

  # trechos: agrupa arestas contiguas do mesmo modo (mudanca de modal = novo trecho)
  r <- rle(seg$modo)
  trecho <- rep(seq_along(r$values), r$lengths)

  resumo_meio <- data.frame(
    ordem = seq_along(r$values) + 1,
    modal = r$values,
    distancia_km = as.numeric(tapply(seg_km, trecho, sum)),
    tempo_h = as.numeric(tapply(seg_tempo, trecho, sum))
  )

  geoms <- lapply(seq_along(r$values), function(t) {
    i <- which(trecho == t)
    ls <- lapply(i, function(j) {
      sf::st_linestring(matrix(
        c(grafo$nos$lon[seg$from[j]], grafo$nos$lat[seg$from[j]],
          grafo$nos$lon[seg$to[j]], grafo$nos$lat[seg$to[j]]),
        ncol = 2, byrow = TRUE
      ))
    })
    sf::st_combine(sf::st_sfc(ls, crs = 4326))[[1]]
  })

  # pontas de acesso: linha reta do ponto ate o no da rede
  linha_ponta_o <- sf::st_linestring(matrix(
    c(o_ll[1], o_ll[2], grafo$nos$lon[no_o], grafo$nos$lat[no_o]), ncol = 2, byrow = TRUE
  ))
  linha_ponta_d <- sf::st_linestring(matrix(
    c(grafo$nos$lon[no_d], grafo$nos$lat[no_d], d_ll[1], d_ll[2]), ncol = 2, byrow = TRUE
  ))

  resumo <- rbind(
    data.frame(
      ordem = 1, modal = "acesso_origem",
      distancia_km = ponta_o, tempo_h = ponta_o / grafo$params$ponta_kmh
    ),
    resumo_meio,
    data.frame(
      ordem = nrow(resumo_meio) + 2, modal = "acesso_destino",
      distancia_km = ponta_d, tempo_h = ponta_d / grafo$params$ponta_kmh
    )
  )
  rownames(resumo) <- NULL

  rota <- sf::st_sf(
    ordem = resumo$ordem,
    modal = resumo$modal,
    geometry = sf::st_sfc(
      c(list(linha_ponta_o), geoms, list(linha_ponta_d)),
      crs = 4326
    )
  )

  list(
    resumo = resumo,
    rota = rota,
    tempo_total_h = sum(resumo$tempo_h),
    distancia_total_km = sum(resumo$distancia_km),
    perfil = nome_perfil,
    ponta_origem_km = ponta_o,
    ponta_destino_km = ponta_d
  )
}
