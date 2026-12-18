# Acessibilidade regional: rede multimodal unificada (estrada + rio com correnteza + balsa)

Proposta de desenvolvimento do módulo regional de roteamento do `indigenR`. Substitui a versão
anterior (perdida, nunca commitada) e registra as decisões tomadas na implementação.

## Problema

`rotear_multimodal()` e `rotear_multimodal_lote()` roteiam par a par com duas candidatas
separadas (rodovia via OSRM × hidrovia + caminhada). Isso resolve consultas pontuais, mas:

1. **não acha rota mista** (caminhão até o porto + barco até a aldeia é a rota real na Amazônia);
2. **não escala** para centenas de origens × várias sedes (constrói uma rede por grupo de pares);
3. **não tem calibração**: velocidades fixas, sem correnteza, sem cheia/vazante, sem transbordo.

O método de referência foi desenvolvido e calibrado no levantamento da CR-BTPJAM
(processo 08620.010187/2026-10, nov/2026): grafo offline estrada + rio com sentido do fluxo +
rotas de barco, com perfis calibrados por tempos publicados. Implementação de referência em
`dados_funai/consultas/08620010187202610/analise_btpjam/acessibilidade/` (`grafo.py`, `rota.py`,
`resumo.py`, `calibracao.csv`); método, calibração e armadilhas estão registrados em
`dados_funai/conhecimento/temas/acessibilidade-multimodal.md`.

## Não-objetivos

- Substituir o OSRM no roteamento rodoviário puro — a validação contra a REGIC 2018
  (`dev/validacao-regic.R`) mostra que ele já é bom (erro médio de tempo 12%).
- Modelar acesso aéreo (táxi aéreo/pista de pouso), cachoeiras/corredeiras e sazonalidade
  extrema (vazante que isola aldeias) — ficam como ressalvas fixas.
- Geometria do caminho na rede unificada (fase futura; o par a par já devolve geometria).

## Decisões

| # | Decisão | Motivo |
|---|---------|--------|
| 1 | **Rede unificada** estrada + rio + balsa + transbordo num só grafo direcionado | Rotas mistas; é o desenho da implementação de referência |
| 2 | Grafo **regional offline** montado uma vez por recorte (bbox), Dijkstra**multi-origem** em lote | 1,8 milhão de nós; 9 sedes × 4 perfis em ~40 s na referência Python |
| 3 | Insumos: extrato OSM (`.osm.pbf` do OpenStreetMap France, já usado por `hidrovias_baixa_base`) **+ BC250** (IBGE) | O OSM não tem a linha central do Amazonas (só margem/área); sem BC250 o leito principal some |
| 4 | Sentido do fluxo por **distância à foz** (Dijkstra fluvial a partir do ponto de foz) | Funciona sem MDE e sem depender da ordem de digitalização do OSM (`ways` invertidos existem) |
| 5 | Perfis calibrados como **padrão** (barco 23/20 km/h; voadeira 45/40; correnteza do rio principal 3,5/2,5; demais 1,5/1,0; rio pequeno 12/8) | Calibração de nov/2026 contra tempos publicados (Baixo Amazonas); aceita override |
| 6 | Rio pequeno (fora da lista de rios grandes) anda a rabeta/voadeira lenta | Mata o atalho pela cabeceira (Itaituba→Parintins saía pelo Mamuru) |
| 7 | Transbordos: estrada↔rio a 300 m (30 min); rio grande a até 5 km (travessia a 15 km/h); balsa = rota OSM de até 30 km (espera 30 min); nós de balsa ligados à rede a 1 km | Portos/trapiches são implícitos na malha |
| 8 | Arestas dirigidas com multi-arestas no igraph (sem dedupe por peso) | O `igraph` já considera a menor nas multi-arestas; o dedupe por perfil do SciPy (que soma duplicatas) não é necessário |
| 9 | Snapping por **kd-tree (`FNN`)**; pontos só se ligam à **maior componente fortemente conexa** | Ponta isolada em fragmento desconexo dá tempo infinito (armadilha vista na referência) |
| 10 | BC250 lido direto do GeoPackage com GDAL (`sf`), sem a extensão spatial do DuckDB | `extensions.duckdb.org` respondeu 403 no ambiente da Funai (ver `dev/benchmark-grafo-hidroviario.R`) |

## API proposta

```r
# 1. Insumos locais (uma vez por região; cache do pacote)
bc250_baixa_base()                                  # rios do BC250 (IBGE)
osm_multimodal_baixa_base("north")                  # rios + estradas + balsas do OSM

# 2. Grafo regional (uma vez por recorte)
g <- grafo_multimodal_regional(
  bbox = c(-60.8, -8.0, -51.9, 1.9),   # Baixo Tapajós / Baixo Amazonas (calibração)
  ponto_foz = NULL                      # NULL = nó fluvial de maior longitude (ver ressalva)
)

# 3. Tempos em lote, por perfil, ida e volta
tempos_multimodal_regional(
  g,
  origens  = matrix(c(-55.98, -4.28), ncol = 2),    # Itaituba
  destinos = matrix(c(-54.71, -2.42), ncol = 2)     # Santarém
)
#> # A tibble: origem_id × destino_id × perfil × (h_ida, h_volta, ponta_km...)
```

- Perfil default: `barco_cheia`, `barco_vazante`, `voadeira_cheia`, `voadeira_vazante`.
- `ponto_foz = NULL` usa o nó fluvial de maior longitude dentro do recorte — adequado para
  bacias que drenam para leste dentro do bbox (o caso calibrado); para outro desenho, passe
  `c(lon, lat)` explícito. Recalibrar ao mudar de bacia.

## Calibração e validação

Fontes de tempos/durações publicadas, em ordem de preferência:

1. **Tempos publicados de barco/ônibus** — guias, reportagens, blogs de viagem, sites de
   passagens (o que calibrou o Baixo Amazonas: `calibracao.csv`; 5 trechos na faixa, Juruti e
   Porto Trombetas fora por fonte fraca — agregador e site de perguntas).
2. **Planos diretores municipais** — trazem tempos/distâncias de acesso declarados
   (ex.: Porto de Moz: "30 min de carro até Vitória do Xingu + 3 h de lancha").
3. **Portais especializados de passagens** — rodoviários (buson etc.) e, onde houver, barcas/
   lanchas regionais tabeladas.
4. **SCDP (Portal da Transparência)** — viagens oficiais: origem/destino, meio de transporte e
   datas + diárias. Sem duração de trecho, mas viagens de 1 diária num mesmo trecho aquaviário
   limitam superiormente o tempo total ida+volta; o quantil inferior de várias viagens no mesmo
   par aproxima o percurso real. Calibração fraca, porém independente e gratuita — útil fora
   do Baixo Amazonas.
5. **REGIC 2018** (rotas 2021 do IBGE) — valida distância fluvial, conectividade e escolha de
   modal (tempos hidroviários modelados a 20 km/h fixos — não valida velocidade).

Protocolo: `dev/validacao-regional.R` replica a calibração do Baixo Amazonas contra o CSV de
referência (`dev/calibracao-baixo-amazonas.csv`); a REGIC fica no `dev/validacao-regic.R` já
existente. **Resultado da primeira rodada (18/12/2026)**: a rede unificada em R reproduz a
calibração da referência Python em todos os trechos (Manaus→Santarém 29–33 h vs 30 h
publicado; Itaituba→Santarém acha o caminho misto por estrada, 10 h vs 9,7 h da referência;
Arapiuns 4–4 h vs 4,5 h publicado) — 1,79 M de nós, 96% na componente fortemente conexa
principal, montagem + 4 perfis em ~3 min. Ressalvas fixas ao citar: estimativa de
deslocamento contínuo (sem espera, sem pernoite); cachoeiras/corredeiras não modeladas;
vazante extrema pode isolar aldeias.

## Fases futuras (fora do escopo agora)

- Geometria do caminho ótimo na rede unificada (por par, a partir do grafo regional).
- Transbordo com penalidade por número de trocas; espera de embarcação de linha.
- Acesso aéreo (pistas da ANAC/MapBiomas) como pseudo-nós com tempo de voo.
- Recalibração sistemática por bacia a partir do SCDP (ferramenta `indigenR` de extração).
