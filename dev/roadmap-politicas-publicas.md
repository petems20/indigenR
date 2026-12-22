# Roadmap: funcionalidades para planejamento, monitoramento e avaliação de políticas públicas para povos indígenas

> Funcionalidades (funções novas) de eventual construção, apoiadas no que o pacote já tem:
> roteamento multimodal regional calibrado (`grafo_multimodal_regional`,
> `tempos_multimodal_regional`, `rota_multimodal_regional`), bases Funai (TIs, aldeias,
> CRs, CTLs), saúde (CNES indígena), meio ambiente (INPE: focos/DETER/PRODES), mineração
> (ANM) e estrutura/contratos federais (`puxa_api_*`, SIORG).
>
> Eixo: políticas públicas para povos indígenas — planejamento (onde investir e atender),
> monitoramento (pressão e resposta) e avaliação (efeito de intervenções).

## Ordem natural de construção

1. Imports de apoio (Censo aldeias, cidades-polo, SCDP) — destravam qualquer ponderação
   por população e a validação/avaliação.
2. `acessibilidade_aldeias()` — matriz básica de tempos; barato, pois embala o que existe.
3. Produtos de planejamento: `cota_acessibilidade()`, `mapa_sazonal()`.
4. `jusante_de()` — barato também (filtro "rio a jusante" no Dijkstra existente) e é o
   diferencial único do pacote.
5. `simular_intervencao()` e `localizar_facilidade()` — os desenhos mais ricos.
6. `valida_scdp()`, `delta_acessibilidade()` — avaliação e vigilância da calibração.
7. `painel_acessibilidade()` — o entregável consolidado.

## Imports de apoio (dados que faltam)

| Função | Insumo → produto | Base |
|---|---|---|
| `ibge_censo_aldeias()` | bbox/extensão → sf de aldeias/aglomerados com população | Censo 2022 (IBGE): localidades e população indígena |
| `cidades_polo(pop_min)` | bbox do grafo → sf de municípios-polo (sede + população), com snap ao nó mais próximo | IBGE (municípios + estimativa/Censo) |
| `puxa_api_scdp()` | órgão/período → tabela de diárias (origem, destino, data) | SCDP / Portal da Transparência, padrão `puxa_api_*` |

## PLANEJAMENTO

- **`acessibilidade_aldeias()`** — sf de aldeias/TIs × destinos (cidades-polo, CASAI,
  unidades CNES) × perfil → matriz de tempos ida/volta com viabilidade. O insumo bruto de
  tudo; embala `tempos_multimodal_regional()`.
- **`cota_acessibilidade()`** — por aldeia: tempo mínimo a {cidade-polo, saúde de
  referência, sede municipal}, classificação de isolamento e ranking. É a "cota de
  acessibilidade" aplicada a povos indígenas — o indicador central de equidade territorial.
- **`localizar_facilidade()`** — candidatas (cidades/bases) + demanda populacional →
  escolhe k locais maximizando cobertura em X horas (p-mediana/cobertura), lista
  não-atendidos. Uso: CASAI, barcos-itinerantes (saúde/justiça), bases de fiscalização.
- **`simular_intervencao()`** — ações sobre o grafo (remover/inserir arestas, pavimentar
  trecho, nova ponte/balsa, ramal) → Δtempo por aldeia e Δhoras×população, por estação
  (cheia/vazante) → curva custo-benefício de investimentos (SISMOB/MI): priorização
  objetiva por "horas-pessoa recuperadas".
- **`mapa_sazonal()`** — mesmo par aldeia↔destino nos perfis de cheia e vazante → quem
  perde acesso ou dobra o tempo na seca → planejamento logístico sazonal (estoque,
  calendário de barcos, planejamento de viagens volante).

## MONITORAMENTO

- **`pressao_acessivel()`** — eventos DETER/PRODES/focos (`inpe_*`) e processos ANM
  (`anm_processos_minerarios`) sobre TIs (`funai_importa_terras_indigenas`), com o tempo do
  evento à cidade-base: pressão "alcançável" (a poucas horas do fluxo operacional) é
  prioridade de fiscalização — o resto mapeia zonas de difícil governança.
- **`tempo_resposta()`** — sf de bases (CRs/CTLs de `funai_importa_coordenacoes_*` ou
  bases próprias) × eventos → tempo mínimo de resposta e base apta por evento → indicador
  contínuo de capacidade de fiscalização/proteção por região.
- **`jusante_de()`** — ponto (processo ANM, garimpo, empreendimento) → aldeias e TIs a
  JUSANTE na rede fluvial dirigida (o grafo já anda no sentido do fluxo), com km acumulado
  e tempo de deslocamento → hierarquia de risco de contaminação (mercúrio etc.) e onde
  monitorar água primeiro. Diferencial único: nenhuma ferramenta pública faz isso.
- **`diff_rede_osm()`** — dois extratos de datas distintas (`osm_multimodal_baixa_base`
  já carrega data) → arestas de estrada novas no entorno de TIs → alerta precoce de ramais
  clandestinos e estradas de garimpo.

## AVALIAÇÃO

- **`valida_scdp()`** — diárias (`puxa_api_scdp`) × tempos previstos (estação inferida
  pela data) → erro previsto/observado por bacia e perfil → calibração vigiada no tempo e
  upgrade contínuo dos perfis.
- **`delta_acessibilidade()`** — mesmo conjunto de pares em dois grafos (antes/depois de
  intervenção real: ponte, pavimentação, balsa) → Δtempo por comunidade → regressor pronto
  para DiD/event-study (efeito sobre desmatamento, saúde, preços), com controles pareados
  por acessibilidade inicial.
- **`painel_acessibilidade()`** — relatório Quarto parametrizado por região: ranking de
  isolamento, mapa sazonal, pressão e resposta, jusante de garimpos → nota técnica/painel
  com dado público agregado (TIs e agregados são públicos; aldeias individuais só em
  produto restrito, conforme a política de dados).

## Notas

- Toda ponderação por população depende do Censo 2022 por aldeia (`ibge_censo_aldeias`) —
  degrau 1 por reason de valor.
- Os produtos públicos só trazão dados agregados; localização de aldeias isoladas e
  coordenadas sensíveis não expostas (mesma regra do formulário/sigilo já praticada).
- Cada função nova deve nascer com um exemplo real no `dev/` (o padrão que a validação
  regional estabeleceu: funciona = rodado e registrado).
