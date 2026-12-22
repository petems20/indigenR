# Roadmap: funcionalidades para planejamento, monitoramento e avaliação de políticas públicas para povos indígenas

> Funcionalidades (funções novas) de eventual construção, apoiadas no que o pacote já tem:
> roteamento multimodal regional calibrado (`grafo_multimodal_regional`,
> `tempos_multimodal_regional`, `rota_multimodal_regional`), bases Funai (TIs, aldeias,
> CRs, CTLs), **Censo 2022 por TI (IBGE/SIDRA)**, **Censo Escolar (INEP)**, saúde (CNES
> indígena), meio ambiente (INPE), mineração (ANM) e estrutura/contratos federais
> (`puxa_api_*`, SIORG).
>
> Atualizado em 22/12/2026, após o commit 5428e25 (Censo IBGE + Censo Escolar).

## Já saiu do roadmap (implementado)

- **Censo 2022 por TI** (`R/ibge-sidra.R`): `ibge_sidra()` (cliente genérico da API de
  valores: lotes, retentativa, símbolos decodificados), `ibge_sidra_metadados()`,
  `ibge_censo_tabelas_indigenas()` (catálogo das 189 tabelas com níveis conferidos) e os
  atalhos `ibge_censo_pop_ti()`, `ibge_censo_etnia_ti()` (mantém linhas com sigilo `X`),
  `ibge_censo_lingua_ti()`, `ibge_censo_localidades_ti()` — conferidos valor a valor
  contra o `dados_funai`. **A ponderação por população já é possível por TI hoje.**
- **Censo Escolar INEP** (`R/inep-censo-escolar.R`): `inep_censo_escolar()` (2007–2025,
  seis tabelas a partir de 2025, filtro por escola, zip reaproveitável),
  `inep_censo_escolar_indigena()` (3.780 escolas em 2025) e
  `inep_censo_escolar_dicionario()`. Série histórica por escola = **painel pronto para
  avaliação** (abertura/fechamento, matrículas, língua de ensino, transporte).

## Ordem natural de construção (recalibrada)

1. `acessibilidade_aldeias()` — matriz básica de tempos; **viável hoje** usando
   centroides/polígonos das TIs (`funai_importa_terras_indigenas`) ponderados pela
   população do Censo (`ibge_censo_pop_ti`); melhora quando houver pontos das localidades
   (`ibge_censo_aldeias`, abaixo).
2. `ibge_censo_aldeias()` — fecha a lacuna geográfica (pontos com população).
3. `cidades_polo()` e `inep_catalogo_escolas()` — destinos urbanos e escolares; ambos
   baratos com a infra do `ibge_sidra()` (n6 = município).
4. `cota_acessibilidade()` e `mapa_sazonal()` — os primeiros produtos de planejamento.
5. **Pipeline de assets via GitHub Actions** em paralelo (ver seção própria): começa pelo
   CI de validação-guardã + matriz de acessibilidade publicada.
6. `prioridade_ti()` **v0** (4/5 dimensões hoje computáveis; ver
   `dev/spec-prioridade-ti.md`) — `isolamento` entra depois de 4.
7. `fator_custo_regional()` (FCLR) — independe de roteamento: cesta CATMAT sobre o
   histórico de compras/empenhos; primeiro indicador do bloco de transferências
   (`dev/spec-indicadores-transferencia.md`).
8. `jusante_de()` — barato (filtro "rio a jusante" no Dijkstra existente) e é o
   diferencial único do pacote.
9. `acessibilidade_escolar()` — a frente de educação, com o Censo Escolar pronto.
10. `simular_intervencao()` e `localizar_facilidade()` — os desenhos mais ricos;
    com eles, `pessoa_horas_acesso()` e `execucao_isolamento()` completam o bloco de
    transferências.
11. `puxa_api_scdp()` → `valida_scdp()`, e `delta_acessibilidade()` — avaliação e
    vigilância da calibração.
12. `painel_acessibilidade()` — o entregável consolidado.

## Imports de apoio (o que falta)

| Função | Insumo → produto | Base / observação |
|---|---|---|
| `ibge_censo_aldeias()` | pontos das localidades indígenas + setores indígenas, com população | FTP de geociências do IBGE (pontos) e agregados por setor; desenho já levantado em `dev/inventario-censo-ibge-inep.md` |
| `cidades_polo(pop_min)` | sf de sedes municipais com população no bbox, com snap ao grafo | população via `ibge_sidra()` (n6); sedes da malha/localidades do IBGE |
| `inep_catalogo_escolas()` | georreferenciamento das escolas (o Censo Escolar NÃO traz lat/lon) | Catálogo de Escolas do INEP — verificar API/download direto (hoje é insumo manual no `dados_funai`) |
| `puxa_api_scdp()` | tabela de diárias (origem, destino, data) | SCDP / Portal da Transparência, padrão `puxa_api_*` |

## PLANEJAMENTO

- **`acessibilidade_aldeias()`** — origens × destinos × perfil → matriz de tempos
  ida/volta com viabilidade. Origens: localidades (quando `ibge_censo_aldeias` existir;
  interino: centróides de TI com população do Censo); destinos: cidades-polo, CASAI,
  unidades CNES, escolas.
- **`cota_acessibilidade()`** — por TI (agregável a etnia via `ibge_censo_etnia_ti`):
  tempo mínimo a {cidade-polo, saúde de referência, sede municipal, escola com ensino
  médio}, ponderado pela população; classificação de isolamento e ranking — o indicador
  central de equidade territorial.
- **`localizar_facilidade()`** — candidatas + demanda populacional (Censo por TI) →
  escolhe k locais maximizando cobertura em X horas (p-mediana/cobertura) → planejamento
  de CASAI, barcos-itinerantes (saúde/justiça), bases de fiscalização.
- **`simular_intervencao()`** — ações sobre o grafo (remover/inserir arestas, pavimentar,
  ponte, balsa) → Δtempo por TI e Δhoras×população (Censo), por estação → curva
  custo-benefício de investimentos (SISMOB/MI): "horas-pessoa recuperadas por R$".
- **`mapa_sazonal()`** — mesmo par origem↔destino nos perfis de cheia/vazante → quem
  perde acesso ou dobra o tempo na seca → planejamento logístico sazonal (estoque,
  calendário de barcos, viagens volantes).
- **`acessibilidade_escolar()`** (frente de educação, nova) — tempo das localidades/TIs
  às escolas que atendem indígenas (indígenas e urbanas com matrícula indígena), por
  etapa oferecida (infantil/fundamental/médio); diagnóstico de oferta (médio em TI,
  `inep_censo_escolar`) e do transporte (`QT_TRANSP_*` = realidade observada, vs. o que
  o modelo diz) → priorização de transporte escolar indígena e de nova oferta.

## ANÁLISE DE REDE (propostas de 22/12/2026)

- **`isochronas()`** — polígono do que se alcança em X horas de uma cidade/base, por
  perfil e estação (rio e estrada saem com formas diferentes); insumo visual de
  planejamento.
- **`friccao_rede()`** — tempo real × distância euclidiana: mapeia "atolas logísticas"
  (onde a viagem custa muito mais do que a distância sugere) → onde estrada/ramal rende
  mais.
- **`atendimento_itinerante()`** — além de localizar a base, desenhar a **rota ótima do
  barco/equipe itinerante**: sequência de visitação que cumpre prazo máximo de revisita
  (saúde, assistência, justiça itinerante).
- **`tempo_evacuacao()`** — aldeia → primeiro leito/hospital que atende indígena (CNES +
  competências): plano de contingência DSEI (malária, emergências).
- **`tempo_por_cr()`** — dado um ponto/evento, qual CR/CTL chega primeiro e em quanto
  tempo; insumo para a discussão de áreas de atuação.

## SÍNTESE

- **`prioridade_ti()`** — índice de priorização por TI: pressão, isolamento,
  infraestrutura, demografia e serviços, com pesos explícitos, sensibilidade obrigatória
  e componentes sempre à mostra. Espec completa em `dev/spec-prioridade-ti.md`.
  **v0 computável hoje** (4/5 dimensões com dados públicos já importáveis).

## ORÇAMENTO E TRANSFERÊNCIAS (propostas de 22/12/2026)

Cesta completa com fórmulas, fontes e requisitos de robustez em
`dev/spec-indicadores-transferencia.md`. Funções-assinatura:

- **`fator_custo_regional()`** (FCLR) — fator de custo de insumos por UASG/base a partir
  dos **preços reais praticados pela Funai** na cesta CATMAT (combustível, gêneros,
  locação de embarcações): mediana regional ÷ nacional. **Computável hoje** com
  `analisar_item_material()`/`consultar_precos()` + `puxa_api_contratos_empenhos()`.
- **`pessoa_horas_acesso()`** (CAP) — Σ localidades população × horas à referência:
  pessoa-hora de isolamento, o numerador natural de fundos ("R$ por pessoa-hora").
  Depende de `cota_acessibilidade()`.
- **`execucao_isolamento()`** (E×I) — gasto per capita por UASG/CR contra a cota de
  isolamento: o diagnóstico de alocação histórica vs. custo real de atender, antes de
  qualquer transferência vinculada.
- **Esqueleto de transferência**: `T_i = fixa + k·[pop^α · CAP^β · FCLR^γ · (1+pressão)^δ]`
  com pesos explícitos, sensibilidade, revisão bienal, teto/piso.

## MONITORAMENTO

- **`pressao_acessivel()`** — eventos DETER/PRODES/focos (`inpe_*`) e processos ANM
  (`anm_processos_minerarios`) sobre TIs, com o tempo do evento à cidade-base: pressão
  "alcançável" é prioridade de fiscalização; o resto mapeia zonas de difícil governança.
- **`tempo_resposta()`** — sf de bases (CRs/CTLs de `funai_importa_coordenacoes_*`) ×
  eventos → tempo mínimo de resposta e base apta por evento → indicador contínuo de
  capacidade de fiscalização/proteção.
- **`jusante_de()`** — ponto (processo ANM, garimpo, empreendimento) → TIs e localidades
  a JUSANTE na rede fluvial dirigida (o grafo já anda no sentido do fluxo), com km
  acumulado e população exposta (Censo por TI) → hierarquia de risco de contaminação
  (mercúrio etc.) e onde monitorar água primeiro. Diferencial único.
- **`diff_rede_osm()`** — dois extratos de datas distintas (`osm_multimodal_baixa_base`
  já carrega data) → arestas de estrada novas no entorno de TIs → alerta precoce de
  ramais clandestinos e estradas de garimpo.
- **Série escolar como monitoramento** (sem função nova): evolução de matrículas,
  fechamento de escolas e ensino em língua indígena por TI/CR ao longo de 2007–2025,
  via `inep_censo_escolar()`.

## AVALIAÇÃO

- **`delta_acessibilidade()`** — mesmo par em dois grafos (antes/depois de intervenção
  real: ponte, pavimentação, balsa) → Δtempo por TI → regressor pronto para
  DiD/event-study. **Desfechos agora mensuráveis por TI:** painel do Censo Escolar
  (2007–2025: matrículas, oferta de médio), Censo 2022 (saneamento, óbitos, lideranças —
  as 24 tabelas por TI ainda não usadas, já acessíveis via `ibge_sidra()`).
- **`valida_scdp()`** — diárias (`puxa_api_scdp`) × tempos previstos (estação inferida
  pela data) → erro previsto/observado por bacia e perfil → calibração vigiada no tempo.
- **Equidade dos investimentos** — quem ganha as horas recuperadas? Distribuição dos
  ganhos por população indígena/etnia (Censo) → Gini de acessibilidade antes/depois.

## PRODUTO

- **`painel_acessibilidade()`** — relatório Quarto parametrizado por região: ranking de
  isolamento (ponderado por população), mapa sazonal, pressão e resposta, jusante de
  garimpos, retrato escolar e de saneamento → nota técnica/painel com dado público
  agregado (TIs e agregados são públicos; localizações individuais só em produto
  restrito, conforme a política de dados).
- **`acessibilidade_publica(regiao)`** — lê a matriz de acessibilidade publicada como
  asset (abaixo) sem montar grafo: quem consome a nota técnica não precisa de R pesado.

## ASSETS PRÉ-PROCESSADOS (GitHub Actions)

Pipeline em paralelo ao código: CI gera e publica insumos prontos; os `*_baixa_base()`
passam a **preferir asset e cair para processamento local** quando não houver.

| Asset | O que resolve | Gatilho |
|---|---|---|
| Extratos OSM regionais (`gpkg` por região) | dispensa PBF (~167 MB) + ~90 s de processamento por sessão | push em `R/roteamento-osm-local.R` |
| Grafo serializado por região (`rds`) | elimina montagem (~2–3 min) e downloads; `indigenr_baixar_asset()` instala no cache | push no motor; **tag de formato** a cada breaking change |
| Matriz TI × cidades-polo × perfis (CSV/parquet) | consumível sem R; alimenta `acessibilidade_publica()` e o painel | push com validação verde |
| Relatório de validação (Baixo Amazonas + REGIC) | CI como **guardião da calibração**: desvio > tolerância dos tempos publicados falha o job | push no motor |
| `diff_rede_osm` mensal | novas estradas perto de TIs vira serviço contínuo de alerta | cron mensal |

Funções consumidoras: `indigenr_baixar_asset()`, `acessibilidade_publica()`.

Restrições práticas: runner GitHub (7 GB RAM, 2 núcleos) aguenta a região Norte (grafo
1,8 M nós ≈ 8–12 min no runner); releases/assets contam no armazenamento do repo
privado (grafo ~300–500 MB/região). Segurança: **só dado público-agregado** em asset
(OSM ODbL, BC250, IBGE agregado por TI); nada RESTRITO, nada de localização sensível.
Recomendação de sequência: começar pela **matriz publicada + validação-guardã** (menor
risco, maior valor); extratos e grafo serial depois.

## Notas

- Peso populacional **já disponível por TI**; aldeias individuais dependem do
  `ibge_censo_aldeias()` (degrau 2).
- **Não usar o nível `n1124` (CR) do SIDRA para números por CR**: a vinculação TI→CR do
  IBGE vem do SII da Funai e pode estar desatualizada; agregar TIs com crosswalk próprio
  (regra do inventário, 22/12/2026). O crosswalk TI IBGE × Funai fica fora do pacote.
- O recorte "tem matrícula indígena" do Censo Escolar (+20.733 escolas, quase todas
  urbanas) vem DESLIGADO por padrão — ligar quando o assunto for atendimento urbano.
- Microdados escolares não têm coordenadas: qualquer mapa escolar depende do
  `inep_catalogo_escolas()`.
- Cada função nova nasce com exemplo real rodado e registrado em `dev/` (o padrão que a
  validação regional e o inventário do Censo estabeleceram).
