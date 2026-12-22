# Spec: indicadores para transferência de recursos vinculados e cruzamento orçamentário

> Cesta de indicadores que tangenciam a ação da Funai, interessantes por si sós e
> desenhados para compor critério de transferência de recursos vinculados (rateio entre
> unidades, fundos, transferências a entes que atendem povos indígenas). Especificação de
> 22/12/2026; ver também `dev/spec-prioridade-ti.md` (a mesma regra vale: **componentes
> sempre à mostra**, pesos explícitos, sensibilidade obrigatória).

## Princípios para qualquer critério de transferência

1. **Objetivo, público e auditável** — cada fator tem fonte oficial e reprodutível.
2. **Difícil de manipular** — população decenal (Censo) não se infla de um ano para o
   outro; pessoa-hora vem de rede geométrica reproducible; fator de custo vem de
   licitações registradas.
3. **Pesos explícitos + sensibilidade** — nenhuma publicação sem a análise de
   estabilidade do ranking sob pesos alternativos.
4. **Atualização previsível** — Censo Escolar (anual), Censo (decenal + projeção),
   DETER/focos (contínuo); regra bienal de revisão de parâmetros.
5. **Teto, piso e parcela fixa** — evitar prêmio a tamanho e abandono do mínimo.

## A. Demanda (o "para quem") — roda hoje

| # | Indicador | Fonte no pacote |
|---|---|---|
| 1 | População indígena por TI e por município | `ibge_censo_pop_ti()`, `ibge_sidra(n6)` |
| 2 | Nº de localidades e dispersão | `ibge_censo_localidades_ti()` |
| 3 | Diversidade etnico-linguística (nº de etnias/línguas por TI, tab. 10413) | `ibge_censo_lingua_ti()` + `ibge_sidra()` |
| 4 | Matrículas; escolas indígenas sem ensino médio em TI | `inep_censo_escolar_indigena()` |
| 5 | População por DSEI; leitos/CASAI de referência | `cnes_importa_saude_indigena()` |

## B. Custo logístico (o diferencial do pacote)

| # | Indicador | Fonte | Estado |
|---|---|---|---|
| 6 | **CAP — pessoa-hora de acesso** ⭐ | `pessoa_horas_acesso()` (nova) = Σ_localidades pop × horas à referência; `cota_acessibilidade()` × Censo | espera cota |
| 7 | Sazonalidade: % da população que perde acesso/dobra o tempo na vazante | `mapa_sazonal()` | espera cota |
| 8 | **FCLR — fator de custo regional** ⭐ | `fator_custo_regional()` (nova) = mediana de preço praticado por UASG/base numa cesta CATMAT padronizada ÷ mediana nacional | **roda hoje** |
| 9 | Custo logístico observado por atendimento (diárias+locação+combustível ÷ atendimentos); validação contra tempo modelado | `puxa_api_scdp()` (gap) + `puxa_api_contratos_empenhos()` + `valida_scdp()` | espera SCDP |

**Definições das funções-assinatura:**

- `pessoa_horas_acesso(tis, referencias = c("cidade_polo", "saude"), perfil)`:
  `CAP_i = Σ_l pop_l · h_l(ref)`, com `l` = localidades (quando `ibge_censo_aldeias()`
  existir; interino: população da TI × hora do centróide). Unidade física auditável:
  **pessoa-hora de isolamento** — numerador natural de fundos ("R$ por pessoa-hora").
- `fator_custo_regional(cesta_catmat, janela = 3 anos, min_compras = 5)`:
  para cada item da cesta (combustível, gêneros alimentícios, locação de embarcações,
  combustível de aviação — itens definidos no ato), mediana do preço unitário por UASG
  regional ÷ mediana nacional do período. Robustez: só itens com nº mínimo de compras;
  divulgado por item e agregado. É o "fator de isolamento" das políticas de saúde —
  aqui derivado dos **preços reais que o próprio Estado pagou**.
- `execucao_isolamento(ano, nivel = "CR")` (E×I ⭐): dispersão do gasto per capita
  (empenhos por UASG: `puxa_api_contratos_empenhos()`) contra a cota de isolamento;
  saída em quadrantes — gastam além/abaixo do que o custo real de atender sugere — o
  diagnóstico de alocação histórica que antecede qualquer proposta de transferência.

## C. Pressão e complexidade (multiplicadores)

| # | Indicador | Fonte | Estado |
|---|---|---|---|
| 10 | Índice de pressão (DETER + focos 12m + ANM por TI, normalizado) | `inpe_*`, `anm_processos_minerarios` | roda hoje |
| 11 | Exposição a montante de garimpo (população a jusante) | `jusante_de()` | roadmap |
| 12 | Novos ramais no entorno (variação da rede OSM) | `diff_rede_osm()` | roadmap |
| 13 | Sobreposição TI × UC (gestão compartilhada) | limites oficiais | roda hoje |

## D. Orçamento × território (o diagnóstico antes do rateio)

| # | Indicador | Fonte |
|---|---|---|
| 14 | **E×I: execução × isolamento** ⭐ | `execucao_isolamento()` (acima) |
| 15 | Convergência estrutura × demanda (gaps de capacidade) | `funai_importa_siape()`, `sagi_importa_equipamentos()`, CTLs |
| 16 | Custo-benefício de intervenções (R$ por pessoa-hora recuperada) | `simular_intervencao()` Δhoras×pop ÷ custo da obra |

## E. Esqueleto de transferência vinculada

```
T_i = parcela_fixa + k · [ pop_i^α · CAP_i^β · FCLR_i^γ · (1 + pressão_i)^δ ]
```

- Cada fator objetivo/auditável (princípios acima); pesos default iguais entre blocos
  (demanda vs. custo vs. pressão) e discutidos dentro dos blocos.
- Publicação: índice **e** todos os componentes; sensibilidade min/max por bloco.
- Complemento: fundo de infraestrutura alocado pelo custo-benefício (#16), não pelo
  índice — obras têm lógica própria de seleção.

## Estado geral

- **Roda hoje**: 1–5, 8 (FCLR), 10, 13, 15 (parcial), 16 (com `simular_intervencao`),
  14 parcial (empenhos por UASG já importáveis; cota pendente).
- **Espera `cota_acessibilidade()`**: 6 (CAP), 7, 14 completo.
- **Espera imports**: 9 (`puxa_api_scdp`), 11–12 (`jusante_de`, `diff_rede_osm`).
