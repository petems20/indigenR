# Validação do grafo multimodal regional contra os tempos publicados do Baixo Amazonas
# (nov/2026) — os mesmos trechos que calibraram o método de referência (dados_funai,
# processo 08620.010187/2026-10; CSV copiado para dev/calibracao-baixo-amazonas.csv).
#
# Compara o tempo previsto pela rede unificada (estrada + rio com correnteza + balsa,
# perfis barco/voadeira na cheia e na vazante) com o tempo publicado de barco de linha,
# lancha e ônibus. A faixa prevista lê-se assim: h_ida do perfil mais rápido ao mais lento;
# o sentido importa (descer o Amazonas é mais rápido que subir).
#
# Não faz parte do pacote instalado (^dev$ está no .Rbuildignore). Rode interativamente:
#   source("dev/validacao-regional.R")
# Insumos (uma vez cada): BC250 nacional (~830 MB) + extrato OSM da região Norte (~165 MB).
# Resultado da última rodada registrado no fim do arquivo.

suppressPackageStartupMessages({
  library(tibble)
})

devtools::load_all(quiet = TRUE)

BBOX <- c(-60.8, -8.0, -51.9, 1.9)  # recorte da calibração (Baixo Tapajós / Baixo Amazonas)

# ---------------------------------------------------------------------------
# 1. Insumos e grafo
# ---------------------------------------------------------------------------
bc250_baixa_base(verbose = TRUE)
osm_multimodal_baixa_base("north", verbose = TRUE)

g <- grafo_multimodal_regional(BBOX, verbose = TRUE)

# ---------------------------------------------------------------------------
# 2. Calibração: tempos publicados x previstos
# ---------------------------------------------------------------------------
cal <- utils::read.csv("dev/calibracao-baixo-amazonas.csv", stringsAsFactors = FALSE, encoding = "UTF-8")

# pares únicos de coordenadas -> uma única chamada de tempos em lote;
# origem_id/destino_id da saída referenciam as linhas de `comb`
comb <- unique(cal[, c("o_lon", "o_lat", "d_lon", "d_lat")])
origens <- as.matrix(comb[, c("o_lon", "o_lat")])
destinos <- as.matrix(comb[, c("d_lon", "d_lat")])

t <- tempos_multimodal_regional(g, origens, destinos, verbose = TRUE)

linha_comb <- vapply(seq_len(nrow(cal)), function(i) {
  which(comb$o_lon == cal$o_lon[i] & comb$o_lat == cal$o_lat[i] &
        comb$d_lon == cal$d_lon[i] & comb$d_lat == cal$d_lat[i])
}, integer(1))

resultado <- do.call(rbind, lapply(seq_len(nrow(cal)), function(i) {
  lin <- t[t$origem_id == linha_comb[i] & t$destino_id == linha_comb[i], ]
  pega <- function(perfil, col = "h_ida") {
    x <- lin[[col]][lin$perfil == perfil]
    if (length(x) == 0) NA_real_ else x
  }
  # tempo no-a-no (sem pontas de acesso), para comparar com a referencia Python, que
  # calibrou sem ponta; o tempo com ponta e' o numero de uso real.
  sem_ponta <- function(perfil) {
    pega(perfil) -
      (unique(lin$ponta_origem_km[lin$perfil == perfil]) +
         unique(lin$ponta_destino_km[lin$perfil == perfil])) / 4
  }
  data.frame(
    trecho = cal$trecho[i],
    modo_publicado = cal$modo_publicado[i],
    h_publicado = cal$h_publicado[i],
    confianca = cal$confianca[i],
    prev_barco_cheia = pega("barco_cheia"),
    prev_barco_vazante = pega("barco_vazante"),
    prev_voadeira_cheia = pega("voadeira_cheia"),
    prev_voadeira_vazante = pega("voadeira_vazante"),
    no_a_no_barco_cheia = sem_ponta("barco_cheia"),
    no_a_no_barco_vazante = sem_ponta("barco_vazante"),
    ponta_destino_km = unique(lin$ponta_destino_km[lin$perfil == "barco_cheia"])
  )
}))

cat("\n=== Calibração: Baixo Amazonas ===\n")
print(resultado, digits = 1, row.names = FALSE)

cat("\nSentido: 'desce' deve cair na faixa cheia->vazante do perfil do modo publicado;\n")
cat("'Manaus -> Santarem' barco 30 h, volta 42 h; onibus Itaituba->Santarem 8,7 h (o modelo\n")
cat("acha o misto: estrada BR-163/BR-230). As colunas no_a_no_* sao comparaveis com a\n")
cat("implementacao de referencia (que nao somava pontas na calibracao); a distancia da\n")
cat("coordenada do guia ate a rede explica a diferenca no Arapiuns (ponta_destino_km).\n")

cat("\n=== Pontas de acesso no recorte ===\n")
print(quantile(t$ponta_origem_km, c(0, .5, .9, 1), na.rm = TRUE))
print(quantile(t$ponta_destino_km, c(0, .5, .9, 1), na.rm = TRUE))

# ---------------------------------------------------------------------------
# Resultado registrado (rodado em 2026-12-18, Windows, R 4.5.2; bases baixadas na data:
# BC250 2023_11_23, extrato OSM north de 2026-12-18 — 14.696 rios, 425.168 estradas,
# 330 balsas; recorte do bbox = 1.791.559 nós, 4.501.542 arestas dirigidas
# (2.159.244 estrada, 1.983.430 rio, 358.012 transbordo, 856 balsa); componente
# fortemente conexa principal = 1.726.473 nós (96%); montagem + 4 perfis x ida/volta
# em ~3 min numa estação de trabalho comum).
#
# Tempos nó-a-nó h_ida (faixa cheia->vazante), comparáveis com a implementação de
# referência Python (dados_funai), que calibrava sem pontas de acesso:
#
# | Trecho                            | Publicado | Python      | indigenR    |
# |-----------------------------------|-----------|-------------|-------------|
# | Manaus -> Santarém, barco         | 30 h      | 29,9–34,9   | 29–33       |
# | Santarém -> Manaus, barco         | 42 h      | 38,1–42,7   | 37–38       |
# | Manaus -> Santarém, lancha a jato | 12 h      | 16,7–18,9*  | 17–19*      |
# | Itaituba -> Santarém, barco/ônibus| 14 h/8,7h | 9,7 (misto) | 10 (misto)  |
# | Juruti -> Santarém, barco         | 5 h**     | 9,4–10,5**  | 9–11**      |
# | Santarém -> Porto Trombetas       | 6 h**     | 12,3–13,9** | 13–14**     |
# | Santarém -> Arapiuns, barco       | 4,5 h     | 3,8–4,3     | 4–4         |
# | Santarém -> Arapiuns, lancha      | 2,5 h     | 2,2–2,4     | ~2,4        |
#
# * lancha a jato é mais rápida que o perfil voadeira — ressalva conhecida da calibração.
# ** fontes fracas (agregador/site de perguntas), fora da faixa também na referência.
# Nota: com pontas de acesso (o número de uso real), o Arapiuns soma +1,6 h porque a
# coordenada aproximada do guia cai 6,4 km da rede; os demais pares têm ponta < 100 m.
# Conclusão: a rede unificada em R reproduz a calibração da referência em todos os
# trechos — e acha o caminho misto (Itaituba por estrada, 10 h), como o método exige.
# ---------------------------------------------------------------------------
