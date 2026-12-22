# Microdados do Censo Escolar da Educação Básica (INEP). Fonte pública, sem autenticação.
#
# adaptado de dados_funai/R/servicos.R (garante_censo_escolar) @ 6204434
#
# Formato dos arquivos por ano (conferido em 22/12/2026 nos zips do INEP):
#  - 2007 a 2024: um arquivo por escola, `microdados_ed_basica_AAAA.csv` (cadastro,
#    infraestrutura e contagens de matrículas, docentes e turmas na mesma linha), e, nos anos
#    recentes, `suplemento_cursos_tecnicos_AAAA.csv`;
#  - 2025 em diante: seis tabelas por escola (`Tabela_Escola`, `Tabela_Matricula`,
#    `Tabela_Turma`, `Tabela_Docente`, `Tabela_Gestor_Escolar`, `Tabela_Curso_Tecnico`).
# Desde 2021 o INEP não publica aluno nem docente individual (LGPD): tudo é contagem por escola.
# O zip de 2025 se chama `microdados_censo_escolar_2025_.zip` (com "_" no fim); os demais, sem.

.inep_url_censo_escolar <- function(ano) {
  base <- "https://download.inep.gov.br/dados_abertos/microdados_censo_escolar_"
  c(paste0(base, ano, ".zip"), paste0(base, ano, "_.zip"))
}

# Padrão do nome do arquivo de cada tabela dentro do zip
.inep_padroes_tabelas <- c(
  escola = "(Tabela_Escola|microdados_ed_basica)_[0-9]{4}.*\\.csv$",
  matricula = "Tabela_Matr.cula_[0-9]{4}.*\\.csv$",
  turma = "Tabela_Turma_[0-9]{4}.*\\.csv$",
  docente = "Tabela_Docente_[0-9]{4}.*\\.csv$",
  gestor = "Tabela_Gestor_Escolar_[0-9]{4}.*\\.csv$",
  curso_tecnico = "(Tabela_Curso_T.cnico|suplemento_cursos_tecnicos)_[0-9]{4}.*\\.csv$"
)

#' Baixa (ou reaproveita) o zip dos microdados de um ano
#' @keywords internal
#' @noRd
.inep_zip <- function(ano, arquivo_zip, url, max_tries, verbose) {
  if (!is.null(arquivo_zip) && file.exists(arquivo_zip)) return(arquivo_zip)
  destino <- if (is.null(arquivo_zip)) tempfile(fileext = ".zip") else arquivo_zip
  urls <- if (is.null(url)) .inep_url_censo_escolar(ano) else url
  for (u in urls) {
    h <- tryCatch(httr::HEAD(u, httr::timeout(60), httr::user_agent("Mozilla/5.0")), error = function(e) NULL)
    if (is.null(h) || httr::status_code(h) != 200) next
    if (verbose) message("Baixando ", u, " (", round(as.numeric(httr::headers(h)[["content-length"]]) / 1e6), " MB)...")
    dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
    for (tentativa in seq_len(max_tries)) {
      resp <- tryCatch(httr::GET(u, httr::write_disk(destino, overwrite = TRUE), httr::timeout(3600),
                                 httr::user_agent("Mozilla/5.0")), error = function(e) e)
      if (!inherits(resp, "error") && httr::status_code(resp) == 200) return(destino)
      if (tentativa < max_tries) {
        if (verbose) message("Falha no download. Nova tentativa em ", 2^(tentativa - 1) * 5, " s...")
        Sys.sleep(2^(tentativa - 1) * 5)
      }
    }
    unlink(destino)
    stop("Não foi possível baixar ", u, " após ", max_tries, " tentativas.", call. = FALSE)
  }
  stop("Microdados do Censo Escolar de ", ano, " não encontrados em: ", paste(urls, collapse = ", "), call. = FALSE)
}

#' Lê uma tabela de dentro do zip, com todas as colunas como texto ou tipadas pelo fread
#' @keywords internal
#' @noRd
.inep_le_tabela <- function(zip, membro, dir_tmp) {
  suppressWarnings(utils::unzip(zip, files = membro, exdir = dir_tmp, junkpaths = TRUE))
  arq <- file.path(dir_tmp, basename(membro))
  on.exit(unlink(arq), add = TRUE)
  d <- data.table::fread(arq, sep = ";", encoding = "Latin-1", showProgress = FALSE, na.strings = c("", "NA"))
  tibble::as_tibble(d)
}

#' Microdados do Censo Escolar (INEP) de um ano
#'
#' @description Baixa o zip dos microdados do Censo Escolar da Educação Básica de um ano e
#' devolve as tabelas pedidas, opcionalmente só para as escolas que passam num filtro. Todas
#' as tabelas têm uma linha por escola (\code{CO_ENTIDADE}): desde 2021 o INEP só publica
#' contagens por escola.
#'
#' O formato muda em 2025:
#' \itemize{
#'   \item 2007 a 2024: um arquivo único por escola (\code{microdados_ed_basica_AAAA.csv}),
#'     devolvido como \code{escola}, com cadastro, infraestrutura e as contagens de
#'     matrículas, docentes e turmas; e, quando existe, \code{curso_tecnico};
#'   \item 2025 em diante: \code{escola}, \code{matricula}, \code{turma}, \code{docente},
#'     \code{gestor} e \code{curso_tecnico}, em arquivos separados.
#' }
#' As variáveis de cada ano estão no dicionário do próprio zip
#' (\code{\link{inep_censo_escolar_dicionario}}); variáveis mudam de nome e de categorias
#' entre anos.
#'
#' O zip tem centenas de MB. Para ler mais de uma vez o mesmo ano (outras tabelas, o
#' dicionário), informe \code{arquivo_zip}: o arquivo fica guardado e é reaproveitado.
#'
#' @param ano Ano do censo (2007 em diante).
#' @param tabelas Tabelas a devolver: \code{"escola"}, \code{"matricula"}, \code{"turma"},
#'   \code{"docente"}, \code{"gestor"}, \code{"curso_tecnico"}. Até 2024 só existem
#'   \code{"escola"} e \code{"curso_tecnico"}; as demais são ignoradas com aviso.
#' @param filtro Função que recebe a tabela \code{escola} e devolve um vetor lógico das
#'   escolas a manter (ex.: \code{function(e) e$SG_UF == "AM"}); as demais tabelas são
#'   filtradas pelos mesmos \code{CO_ENTIDADE}. \code{NULL} (padrão) devolve tudo.
#' @param arquivo_zip Caminho para guardar e reaproveitar o zip. \code{NULL} (padrão) usa um
#'   arquivo temporário, apagado no fim.
#' @param url URL do zip, para quando o INEP mudar o nome do arquivo. \code{NULL} (padrão)
#'   tenta os nomes conhecidos.
#' @param max_tries Número de tentativas de download.
#' @param verbose Se \code{TRUE} (padrão), exibe mensagens de progresso.
#'
#' @return Lista nomeada de \code{tibble}s, uma por tabela encontrada. O ano fica em
#'   \code{attr(resultado, "ano")} e os arquivos lidos em \code{attr(resultado, "arquivos")}.
#'
#' @export
#' @examples
#' \dontrun{
#' ce <- inep_censo_escolar(2025, tabelas = c("escola", "docente"),
#'                          filtro = function(e) e$SG_UF == "RR",
#'                          arquivo_zip = "cache/censo_escolar_2025.zip")
#' }
inep_censo_escolar <- function(ano, tabelas = c("escola", "matricula"), filtro = NULL, arquivo_zip = NULL,
                               url = NULL, max_tries = 3, verbose = TRUE) {
  tabelas <- match.arg(tabelas, names(.inep_padroes_tabelas), several.ok = TRUE)
  if (!is.null(filtro) && !is.function(filtro)) stop("filtro deve ser uma função.", call. = FALSE)
  zip <- .inep_zip(ano, arquivo_zip, url, max_tries, verbose)
  if (is.null(arquivo_zip)) on.exit(unlink(zip), add = TRUE)

  membros <- suppressWarnings(utils::unzip(zip, list = TRUE)$Name)
  achados <- lapply(.inep_padroes_tabelas, function(p) membros[grepl(p, membros, ignore.case = TRUE, useBytes = TRUE)])
  ambiguos <- names(achados)[lengths(achados) > 1]
  if (length(ambiguos)) stop("Mais de um arquivo para: ", paste(ambiguos, collapse = ", "), call. = FALSE)
  if (!length(achados$escola)) stop("Tabela de escolas não encontrada no zip de ", ano, ".", call. = FALSE)
  faltam <- tabelas[lengths(achados[tabelas]) == 0]
  if (length(faltam)) warning("Não existem no Censo Escolar ", ano, ": ", paste(faltam, collapse = ", "),
                              if (ano < 2025) " (até 2024 as contagens estão na tabela escola)." else ".",
                              call. = FALSE)
  ler <- tabelas[lengths(achados[tabelas]) == 1]

  dir_tmp <- tempfile("inep_")
  dir.create(dir_tmp)
  on.exit(unlink(dir_tmp, recursive = TRUE), add = TRUE)

  ids <- NULL
  escola <- NULL
  if (!is.null(filtro)) {
    if (verbose) message("Lendo escola (para o filtro)...")
    escola <- .inep_le_tabela(zip, achados$escola, dir_tmp)
    manter <- filtro(escola)
    if (!is.logical(manter) || length(manter) != nrow(escola)) {
      stop("filtro deve devolver um vetor lógico com uma posição por escola.", call. = FALSE)
    }
    escola <- escola[manter %in% TRUE, ]
    ids <- escola$CO_ENTIDADE
  }
  out <- lapply(stats::setNames(ler, ler), function(t) {
    if (t == "escola" && !is.null(escola)) return(escola)
    if (verbose) message("Lendo ", t, "...")
    d <- .inep_le_tabela(zip, achados[[t]], dir_tmp)
    if (!is.null(ids)) d <- d[d$CO_ENTIDADE %in% ids, ]
    d
  })
  attr(out, "ano") <- as.integer(ano)
  attr(out, "arquivos") <- unlist(achados[ler])
  out
}

#' Escolas indígenas no Censo Escolar (INEP)
#'
#' @description Atalho de \code{\link{inep_censo_escolar}} com o recorte de educação
#' escolar indígena: escola indígena (\code{IN_EDUCACAO_INDIGENA = 1}) ou localizada em
#' Terra Indígena (\code{TP_LOCALIZACAO_DIFERENCIADA = 2}). Com
#' \code{incluir_matricula_indigena = TRUE}, entram também as escolas com matrícula de
#' estudante de cor/raça indígena (\code{QT_MAT_BAS_INDIGENA > 0}), que alcança as escolas
#' urbanas e de fora de TI que atendem indígenas. Esse critério é amplo: em 2025 são 3.780
#' escolas indígenas ou em TI e mais 20.733 só com matrícula indígena, muitas com poucos
#' estudantes; por isso vem desligado.
#'
#' A localização da escola em Terra Indígena é a declarada ao INEP, não um cruzamento
#' geográfico com os limites das TIs.
#'
#' @inheritParams inep_censo_escolar
#' @param incluir_matricula_indigena Inclui as escolas com matrícula indígena.
#' @param tabelas Tabelas a devolver; padrão, todas as do ano.
#'
#' @return Como em \code{\link{inep_censo_escolar}}; a tabela \code{escola} ganha a coluna
#'   \code{recorte_indigena} (\code{"escola indígena ou em TI"} ou
#'   \code{"só matrícula indígena"}).
#'
#' @export
#' @examples
#' \dontrun{
#' ce <- inep_censo_escolar_indigena(2025, arquivo_zip = "cache/censo_escolar_2025.zip")
#' }
inep_censo_escolar_indigena <- function(ano, incluir_matricula_indigena = FALSE, tabelas = names(.inep_padroes_tabelas),
                                        arquivo_zip = NULL, url = NULL, max_tries = 3, verbose = TRUE) {
  if (is.null(arquivo_zip)) {
    arquivo_zip <- tempfile(fileext = ".zip")
    on.exit(unlink(arquivo_zip), add = TRUE)
  }
  nucleo <- function(e) e$IN_EDUCACAO_INDIGENA %in% 1 | e$TP_LOCALIZACAO_DIFERENCIADA %in% 2
  ids_matricula <- NULL
  if (incluir_matricula_indigena) {
    # Até 2024 a matrícula por cor/raça está na própria tabela escola; de 2025 em diante,
    # na tabela matricula
    if (ano >= 2025) {
      m <- suppressWarnings(inep_censo_escolar(ano, "matricula", arquivo_zip = arquivo_zip, url = url,
                                               max_tries = max_tries, verbose = verbose))$matricula
      if (!is.null(m)) ids_matricula <- m$CO_ENTIDADE[m$QT_MAT_BAS_INDIGENA %in% seq_len(1e7)]
    }
  }
  filtro <- function(e) {
    mat <- if (!is.null(ids_matricula)) e$CO_ENTIDADE %in% ids_matricula
           else if (incluir_matricula_indigena && "QT_MAT_BAS_INDIGENA" %in% names(e)) e$QT_MAT_BAS_INDIGENA %in% seq_len(1e7)
           else FALSE
    nucleo(e) | mat
  }
  tabelas <- match.arg(tabelas, names(.inep_padroes_tabelas), several.ok = TRUE)
  if (ano < 2025) tabelas <- intersect(tabelas, c("escola", "curso_tecnico"))
  out <- inep_censo_escolar(ano, unique(c("escola", tabelas)), filtro = filtro, arquivo_zip = arquivo_zip,
                            url = url, max_tries = max_tries, verbose = verbose)
  out$escola$recorte_indigena <- ifelse(nucleo(out$escola), "escola indígena ou em TI", "só matrícula indígena")
  out
}

#' Dicionário de dados dos microdados do Censo Escolar (INEP)
#'
#' @description Lê o Anexo I (dicionário de dados) do zip de um ano e devolve uma linha por
#' variável de cada tabela, com descrição, tipo, tamanho e categorias. Útil para documentar
#' as colunas e para montar a correspondência de variáveis entre anos.
#'
#' @inheritParams inep_censo_escolar
#'
#' @return \code{tibble}: \code{tabela} (nome da aba do dicionário), \code{variavel},
#'   \code{descricao}, \code{tipo}, \code{tamanho}, \code{categorias}. O ano fica em
#'   \code{attr(resultado, "ano")}.
#'
#' @export
inep_censo_escolar_dicionario <- function(ano, arquivo_zip = NULL, url = NULL, max_tries = 3, verbose = TRUE) {
  zip <- .inep_zip(ano, arquivo_zip, url, max_tries, verbose)
  if (is.null(arquivo_zip)) on.exit(unlink(zip), add = TRUE)
  membros <- suppressWarnings(utils::unzip(zip, list = TRUE)$Name)
  dic <- membros[grepl("ANEXO I[^I].*\\.xlsx$", membros, useBytes = TRUE) & !grepl("~\\$", membros, useBytes = TRUE)]
  if (length(dic) != 1) stop("Dicionário não encontrado (ou ambíguo) no zip de ", ano, ".", call. = FALSE)
  dir_tmp <- tempfile("inep_dic_")
  dir.create(dir_tmp)
  on.exit(unlink(dir_tmp, recursive = TRUE), add = TRUE)
  # Nos zips antigos o nome do dicionário não está em UTF-8 (ex.: "Dicion\xa0rio", CP437) e o
  # unzip do R não consegue pedi-lo pelo nome; nesse caso extrai o zip inteiro e acha o xlsx
  ok <- tryCatch({
    suppressWarnings(utils::unzip(zip, files = dic, exdir = dir_tmp, junkpaths = TRUE))
    length(list.files(dir_tmp, pattern = "\\.xlsx$")) > 0
  }, error = function(e) FALSE)
  if (!ok) .zip_extrai_por_bytes(zip, "ANEXO I[^I].*\\.xlsx$", file.path(dir_tmp, "dicionario.xlsx"))
  arq <- list.files(dir_tmp, pattern = "\\.xlsx$", full.names = TRUE)
  arq <- arq[!startsWith(basename(arq), "~$")]
  arq <- arq[grepl("dicion", basename(arq), ignore.case = TRUE, useBytes = TRUE)][1]
  if (is.na(arq)) stop("Não foi possível extrair o dicionário do zip de ", ano, ".", call. = FALSE)
  pad <- "^[A-Z]{2,3}_[A-Z0-9_]+$"
  out <- dplyr::bind_rows(lapply(readxl::excel_sheets(arq), function(aba) {
    x <- as.data.frame(readxl::read_excel(arq, aba, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
    if (!ncol(x)) return(NULL)
    names(x) <- paste0("c", seq_along(x))
    col <- which.max(vapply(x, function(v) sum(grepl(pad, v)), numeric(1)))
    i <- grepl(pad, x[[col]])
    if (!any(i)) return(NULL)
    pega <- function(k) if (col + k <= ncol(x)) gsub("\\s+", " ", x[[col + k]][i]) else NA_character_
    tibble::tibble(tabela = trimws(aba), variavel = x[[col]][i], descricao = pega(1), tipo = pega(2),
                   tamanho = pega(3), categorias = pega(4))
  }))
  attr(out, "ano") <- as.integer(ano)
  out
}

#' Extrai de um zip a entrada cujo nome casa com um padrão, lendo os bytes diretamente
#'
#' Para nomes que o unzip do R não aceita (bytes fora de UTF-8). Lê o diretório central,
#' localiza a entrada e descomprime o deflate embrulhando-o num gzip (cabeçalho mínimo +
#' dados + CRC32 + tamanho), que `memDecompress()` entende. Só para zips < 4 GB e entradas
#' sem criptografia.
#' @keywords internal
#' @noRd
.zip_extrai_por_bytes <- function(zip, padrao, destino) {
  con <- file(zip, "rb")
  on.exit(close(con), add = TRUE)
  tam <- file.size(zip)
  u32 <- function(r, i) sum(as.numeric(r[i:(i + 3)]) * 256^(0:3))
  u16 <- function(r, i) sum(as.numeric(r[i:(i + 1)]) * 256^(0:1))
  ini <- max(0, tam - 65557)
  seek(con, ini)
  cauda <- readBin(con, "raw", tam - ini)
  sig <- which(cauda[-(length(cauda) - 0:2)] == as.raw(0x50) & cauda[-c(1, length(cauda) - 0:1)] == as.raw(0x4b) &
                 cauda[-c(1:2, length(cauda))] == as.raw(0x05) & cauda[-(1:3)] == as.raw(0x06))
  if (!length(sig)) stop("Fim do diretório central do zip não encontrado.", call. = FALSE)
  e <- max(sig)
  cd_tam <- u32(cauda, e + 12)
  cd_off <- u32(cauda, e + 16)
  seek(con, cd_off)
  cd <- readBin(con, "raw", cd_tam)
  p <- 1
  while (p + 46 <= length(cd) && u32(cd, p) == 0x02014b50) {
    metodo <- u16(cd, p + 10); crc <- cd[(p + 16):(p + 19)]; ctam <- u32(cd, p + 20); utam <- cd[(p + 24):(p + 27)]
    nl <- u16(cd, p + 28); el <- u16(cd, p + 30); cl <- u16(cd, p + 32); off <- u32(cd, p + 42)
    nome <- rawToChar(cd[(p + 46):(p + 45 + nl)])
    if (grepl(padrao, nome, useBytes = TRUE) && !grepl("~\\$", nome, useBytes = TRUE)) {
      seek(con, off)
      lh <- readBin(con, "raw", 30)
      seek(con, off + 30 + u16(lh, 27) + u16(lh, 29))
      dados <- readBin(con, "raw", ctam)
      bruto <- if (metodo == 0) dados else if (metodo == 8) {
        gz <- c(as.raw(c(0x1f, 0x8b, 0x08, 0, 0, 0, 0, 0, 0, 0xff)), dados, crc, utam)
        memDecompress(gz, type = "gzip")
      } else stop("Método de compressão ", metodo, " não suportado.", call. = FALSE)
      writeBin(bruto, destino)
      return(invisible(destino))
    }
    p <- p + 46 + nl + el + cl
  }
  stop("Nenhuma entrada do zip casa com ", padrao, ".", call. = FALSE)
}
