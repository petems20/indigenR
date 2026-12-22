# Spec: `prioridade_ti()` — índice de priorização por Terra Indígena

> Síntese que transforma as importações do pacote em apoio à alocação de políticas
> (proteção, obras, equipes itinerantes). Especificação de 22/12/2026, sobre o roadmap
> `dev/roadmap-politicas-publicas.md`.

## Posicionamento

- Índice composto é **apoio à decisão, não juízo de mérito** nem classificação das
  populações. Os componentes permanecem à mostra em qualquer produto, mesmo quando alguém
  citar só o número final.
- Tudo com dado **público-agregado** (IBGE/SIDRA, INPE, ANM, INEP, CNES, LIMITES Funai);
  nada RESTRITO; sigilo do Censo (`X`) tratado como dado faltante **informado**, sem
  imputação.

## Assinatura

```r
prioridade_ti(
  tis = NULL,              # sf ou IDs; NULL = todas as TIs oficiais
  dims = c("pressao", "isolamento", "infraestrutura", "demografia", "servicos"),
  pesos = NULL,            # NULL = iguais; aceita nomeados p/ reponderar
  ano_prodes = 2025, ano_escolar = 2025,
  sensibilidade = TRUE     # ranking sob pesos alternativos (min/max por dimensão)
)
```

## Retorno

Lista:
- `ranking`: tibble TI × componentes (valores brutos + indicadores 0–1) × índice;
- `mapa`: sf para cartograma;
- `componentes`: dicionário de cada indicador (fórmula, ponto de corte, fonte, ano);
- `sensibilidade`: estabilidade do ranking quando os pesos variam (o antídoto ao
  índice-caixa-preta).

## Dimensões, fontes e estado

| Dimensão | Componentes | Fonte | Estado |
|---|---|---|---|
| `pressao` | desmatamento recente (DETER), consolidado (PRODES, `ano_prodes`), focos de calor 12 meses, processos da ANM na TI (e a jusante quando `jusante_de()` existir) | `inpe_*`, `anm_processos_minerarios`, `funai_importa_terras_indigenas` | **roda hoje** |
| `isolamento` | tempo mín./ponderado à cidade-polo e à saúde de referência; perda de acesso na vazante | `cota_acessibilidade()` + `mapa_sazonal()` (roadmap) | espera o degrau de acessibilidade |
| `infraestrutura` | água, esgoto, lixo, energia das localidades; escola na localidade | `ibge_censo_localidades_ti()` + saneamento por TI (9722, 9851, 9853, 9855) via `ibge_sidra()` | **roda hoje** |
| `demografia` | população; envelhecimento/razão de dependência (9766); óbitos no domicílio (9968, 9969) | `ibge_censo_pop_ti()` + `ibge_sidra()` | **roda hoje** |
| `servicos` | escola indígena em atividade, ensino médio em TI, docentes com formação específica, unidade de saúde indígena | `inep_censo_escolar_indigena()`, CNES | **roda hoje** |

## Normalização, pesos e cortes

- Cada componente vira indicador 0–1 com **ponto de corte documentado**: referência
  normativa quando existe (ex.: binário "sem água encanada"), percentil entre TIs quando
  não existe — nunca normalização escondida.
- Índice = média ponderada com **pesos explícitos** (default iguais). A análise de
  sensibilidade (ranking sob mín./máx. de cada dimensão) acompanha a primeira publicação
  como padrão.
- Os cortes exatos de cada indicador ficam definidos na primeira implementação com os
  dados reais na mesa — registrados em `componentes` no retorno e nesta spec após.

## Caminho de construção

1. **v0** computável hoje: `pressao` + `infraestrutura` + `demografia` + `servicos`
   (4/5 dimensões).
2. `isolamento` entra com `cota_acessibilidade()` (degraus 1–4 do roadmap) — onde o
   índice ganha o diferencial único do pacote (isolamento por TI ninguém tem).
3. `jusante_de()` acrescenta exposição a montante à dimensão `pressao`.

## Validação

Casos conhecidos como sanity check na estreia: pressão máxima (Yanomami — garimpo/mercurio
e desmatamento) e isolamento extremo (Vale do Javari); comparação com priorizações
oficiais existentes (ex.: TIs em "prioridade de proteção" da Funai, quando pública) para
discutir convergências e divergências — divergir delas também é resultado.
