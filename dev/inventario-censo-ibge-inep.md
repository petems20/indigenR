# Inventário: Censo Demográfico 2022 (IBGE) e Censo Escolar (INEP) para importação no pacote

Levantamento de 22/12/2026 para trazer ao pacote as importações que hoje vivem no `dados_funai`
e para ampliar o uso do Censo Escolar. Atende ao item `ibge_censo_aldeias()` do
`roadmap-politicas-publicas.md`.

Arquivos de apoio, nesta pasta:

- `censo2022_tabelas_indigenas.csv`: as 189 tabelas do SIDRA do Censo 2022 sobre indígenas ou com
  recorte por Terra Indígena, com tema, níveis territoriais, se o `dados_funai` já usa e as
  classificações. O tema foi atribuído por palavra-chave no título: conferir antes de usar.
- `censo_escolar_variaveis_2025.csv`: as 1.178 variáveis das 6 tabelas dos microdados do Censo
  Escolar 2025, extraídas do dicionário oficial (Anexo I do zip).

## 1. Censo 2022 no SIDRA

O catálogo da API de agregados (`servicodados.ibge.gov.br/api/v3/agregados`) traz 513 tabelas do
Censo Demográfico com período 2022. Destas, 189 tratam de indígenas ou saem por TI.

### Níveis territoriais

| Código na API de valores (`apisidra`) | Nível | Tabelas |
|---|---|---|
| `n1125` | Terra Indígena | 45 |
| `n125` | Terra Indígena por UF (porção estadual) | as mesmas 45 |
| `n1124` | Coordenação Regional da Funai | 50 (as 45 e mais 5) |
| `n6` | Município | 120 |
| `n1`, `n2`, `n3` | Brasil, Grande Região, UF | quase todas |
| `n131`, `n134` | Amazônia Legal (total e por UF) | quase todas |
| `n1126` | Unidade de Conservação por UF | 7 com indígenas |

Armadilhas encontradas:

- **O metadado não bate com a API de valores.** O metadado da tabela lista `N125` para TI, mas a
  consulta de valores por TI é `n1125`; `n125` devolve a porção estadual. O nível `n1124` (CR da
  Funai) **não aparece no metadado** e só foi achado por sondagem.
- **Cinco tabelas por etnia ou língua dentro das TIs só saem por CR** (`n1124`): 10396, 10399,
  10401, 10406 e 10409. O metadado delas vem sem nível algum.
- **Não usar o nível `n1124` para números por CR.** A vinculação TI→CR que o IBGE aplica vem do
  SII da Funai e pode estar desatualizada (orientação do usuário, 22/12/2026). Por CR, agregar a
  partir da TI com o crosswalk do usuário. A função do pacote pode até aceitar `n1124`, mas deve
  avisar disso na documentação.

### Por tema

| Tema | Tabelas | Por TI | Por município | Já usadas no `dados_funai` |
|---|---|---|---|---|
| Localidades indígenas (infraestrutura, lideranças) | 34 | 17 | 17 | 14 |
| Etnia e língua | 25 | 6 | 4 | 2 |
| Saneamento e domicílio | 24 | 6 | 24 | 1 |
| População e domicílios | 21 | 8 | 21 | 3 |
| Educação (alfabetização, frequência, instrução) | 18 | 3 | 17 | 1 |
| Rendimento | 14 | 0 | 8 | 0 |
| Trabalho | 12 | 0 | 12 | 0 |
| Deficiência e autismo | 9 | 0 | 9 | 0 |
| Família e estado conjugal | 7 | 2 | 5 | 0 |
| Fecundidade e óbitos | 7 | 2 | 7 | 0 |
| Unidades de Conservação | 7 | 0 | 0 | 0 |
| Registro de nascimento | 5 | 1 | 5 | 1 |
| Favelas e Pesquisa Urbanística | 4 | 0 | 4 | 0 |
| Religião | 2 | 0 | 2 | 0 |

O `dados_funai` usa hoje 22 tabelas: 9425, 9718, 9721, 9844, 9849, 9954, 10397, 10402 e as 14
de localidades em TI (10603 a 10629, ímpares). Usa ainda o 9718 por município e as tabelas
complementares 18, 25 e 26 (xlsx do FTP: etnia, TI por UF e língua por município).

### Tabelas por TI ainda não usadas (24)

- **População:** 9719 (quesito de declaração), 9764 (idade e sexo), 9766 (envelhecimento, idade
  mediana, razão de sexo), 9846 (forma de declaração da idade), 9963 (média de moradores).
- **Domicílio e saneamento:** 9722, 9851, 9853, 9855 (água, banheiro, esgoto, lixo), 9861, 9961.
- **Família, fecundidade e óbitos:** 9964, 9966, 9968, 9969 (óbitos no domicílio).
- **Educação:** 9842 (taxa de alfabetização), 9859 (alfabetização dos moradores).
- **Etnia e língua:** 10393 (status de declaração de etnia), 10407 (alfabetização por etnia),
  10410 (alfabetização por uso de língua indígena), 10413 (número de etnias e de línguas por TI).
- **Localidades:** 10599 e 10601 (lideranças políticas: sexo, idade, tempo de existência da
  localidade), 10976 (localidades por tempo de existência).

Rendimento, trabalho, deficiência e religião dos indígenas só saem até município. Rendimento
domiciliar per capita (10311, 10312) só sai para o Brasil.

### Fora do SIDRA, também do Censo 2022

- Agregados por setor censitário, com a malha dos setores indígenas (gpkg). O `dados_funai` já
  baixa, em `aldeias.R`.
- Localidades indígenas (pontos) do FTP de geociências. Também já baixado.
- Tabelas complementares em xlsx da publicação "Etnias e Línguas". Usamos 3 de cerca de 30; vale
  listar as demais.
- Microdados da amostra: conferir se o IBGE já publicou e se trazem a variável de etnia.

### Desenho proposto para o pacote

1. `ibge_sidra()`: cliente genérico da API de valores, com nível, períodos, variáveis e
   classificações como parâmetros. Faz lotes de localidades (o SIDRA corta em cerca de 50 mil
   valores por consulta; o `dados_funai` já divide etnia e língua em lotes de 60 a 80 TIs),
   repete a tentativa quando falha e devolve tibble tipado (`..`, `-` e `X` como `NA` com motivo).
   Substitui `get_sidra_api()`.
2. `ibge_censo_tabelas()`: o catálogo acima como dado do pacote, com os níveis já corrigidos
   (`n1125`, `n125`, `n1124`), para a escolha não depender do metadado.
3. Atalhos para as consultas recorrentes: `ibge_censo_pop_ti()`, `ibge_censo_etnia_ti()`,
   `ibge_censo_lingua_ti()`, `ibge_censo_localidades_ti()` (as 14 de infraestrutura, com o
   "Total" de cada pergunta resolvido pelo metadado, como faz `baixa_sidra_localidades_ti()`).
4. `ibge_censo_aldeias()` (roadmap): pontos das localidades e setores indígenas, com população.

O crosswalk TI do IBGE × TI da Funai e as correções manuais ficam no `dados_funai`, porque são
decisão de quem usa o dado.

## 2. Censo Escolar (INEP), microdados

**O formato muda em 2025.** De 2007 a 2024 o zip traz um arquivo único por escola
(`microdados_ed_basica_AAAA.csv`, 145 a 218 MB, com cadastro, infraestrutura e as contagens de
matrículas, docentes e turmas na mesma linha) e, nos anos recentes,
`suplemento_cursos_tecnicos_AAAA.csv`. Os códigos que definem o recorte indígena são os mesmos
nos dicionários de 2010, 2024 e 2025 (`TP_LOCALIZACAO_DIFERENCIADA` 2 = Terra Indígena;
`IN_EDUCACAO_INDIGENA`; `QT_MAT_BAS_INDIGENA`). Em 2025 o arquivo foi dividido.

Zip de 2025 (`microdados_censo_escolar_2025_.zip`, 537 MB, publicado em 31/07/2026): 6 tabelas, todas
**uma linha por escola** (`CO_ENTIDADE`). Desde 2021 o INEP não publica aluno nem docente
individual, por causa da LGPD; as tabelas trazem contagens por escola.

| Tabela | Tamanho | Variáveis | Conteúdo | Uso hoje no `dados_funai` |
|---|---|---|---|---|
| Escola | 141 MB | 368 | cadastro, localização, infraestrutura (água, energia, esgoto, lixo, internet, salas, equipamentos), material específico, língua de ensino, gestão | 15 colunas |
| Matrícula | 123 MB | 267 | matrículas por etapa, modalidade, cor/raça, transporte escolar, zona | 9 colunas |
| Turma | 100 MB | 220 | turmas por etapa e disciplina, inclusive língua indígena e português como segunda língua | não usa |
| Docente | 88 MB | 186 | docentes por etapa, formação, vínculo, cor/raça indígena, disciplina (língua indígena), formação continuada em educação indígena | não usa |
| Gestor | 53 MB | 88 | gestores por formação, cor/raça indígena, formação em educação indígena | não usa |
| Curso técnico | 8 MB | 49 | cursos técnicos e matrículas por área | não usa |

Variáveis de recorte indígena (lista completa no CSV):

- **Escola:** `IN_EDUCACAO_INDIGENA`, `TP_LOCALIZACAO_DIFERENCIADA` (2 = terra indígena),
  `TP_INDIGENA_LINGUA`, `CO_LINGUA_INDIGENA_1` a `3`, `IN_MATERIAL_PED_INDIGENA`,
  `IN_MATERIAL_ESP_INDIGENA`, `IN_RESERVA_PPI`.
- **Matrícula:** `QT_MAT_BAS_INDIGENA` (cor/raça), transporte escolar público (`QT_TRANSP_*`).
- **Turma:** `QT_TUR_BAS_DISC_LINGUA_INDIG`, `QT_TUR_BAS_DISC_PORT_SEG_LINGUA`.
- **Docente:** `QT_DOC_BAS_INDIGENA`, `QT_DOC_BAS_ESPEC_ED_INDIGENA`, `QT_DOC_BAS_DISC_LINGUA_INDIG`.
- **Gestor:** `QT_GEST_BAS_INDIGENA`, `QT_GEST_BAS_ESPEC_ED_INDIGENA`.

### O que dá para ter na base

- **As 6 tabelas inteiras para o recorte indígena.** Escola indígena ou em TI, mais escolas com
  matrícula indígena (`QT_MAT_BAS_INDIGENA > 0`), que pega as escolas urbanas que atendem
  indígenas fora de TI. Com todas as colunas, porque o recorte é pequeno (3.780 escolas em
  atividade no bronze atual, das quais 3.712 indígenas e 3.713 em TI) e a escolha do que usar fica para a silver.
- **Série histórica.** Os zips de 2007 a 2024 estão no mesmo endereço e no mesmo formato por
  escola (anos anteriores a 2007 não foram conferidos). Permite ver abertura e fechamento de escolas indígenas,
  evolução das matrículas e da língua de ensino. O dicionário de cada ano marca as variáveis
  novas, renomeadas e descontinuadas, o que permite montar o mapeamento entre anos.
- **Indicadores por TI e por CR** (pela TI da escola, com o crosswalk daqui):
  - infraestrutura das escolas indígenas;
  - docentes indígenas e com formação específica;
  - oferta de ensino médio em TI;
  - ensino em língua indígena;
  - dependência administrativa (estadual ou municipal).

  Cruzam com as tabelas 10617 a 10621 do Censo 2022, que contam as escolas das localidades
  indígenas pela visão da comunidade.

### Riscos e pontos a resolver

- **Coordenadas.** Os microdados não trazem latitude e longitude. A localização vem do Catálogo
  de Escolas (`catalogo_escolas.csv`, insumo manual no `dados_funai`). Vale ver se o catálogo tem
  API ou download direto, para tirar o passo manual.
- **O bronze não guarda o ano.** O `garante_censo_escolar()` só baixa se o parquet não existir, e
  o nome do arquivo não tem o ano; trocar a safra em `config.R` não baixa de novo. O bronze atual
  é de 21/08/2026, semeado do app. No pacote, a função deve receber o ano; no `dados_funai`, o
  bronze deve ficar por ano.
- **Nome do zip muda.** O de 2025 tem sufixo `_v2` dentro e `_` no fim do nome; a função deve achar
  as tabelas por padrão de nome (como já faz) e aceitar a URL como parâmetro.
- **Tamanho.** O zip tem 537 MB. Mantém a regra: baixar em `tempdir()`, guardar só o recorte.
  O servidor do INEP aceita `Range`; dá para extrair só as tabelas e o dicionário sem baixar o
  zip inteiro, mas na prática as 4 maiores somam quase tudo.

### Desenho proposto para o pacote (implementado em 22/12/2026, ver seção 4)

1. `inep_censo_escolar(ano, tabelas = c("escola", "matricula", "turma", "docente", "gestor",
   "curso_tecnico"), filtro = NULL)`: baixa o zip do ano, lê as tabelas pedidas e aplica um filtro
   por escola antes de devolver. Sem filtro devolve tudo, para servir a outros recortes
   (quilombola, campo, município).
2. `inep_censo_escolar_indigena(ano)`: atalho com o filtro indígena acima.
3. `inep_censo_escolar_dicionario(ano)`: o Anexo I em tabela longa (tabela, variável,
   descrição, categorias), para o catálogo da silver e o mapeamento entre anos.

## 3. Ordem sugerida

1. `ibge_sidra()` e os atalhos de população, etnia e língua por TI. É troca direta do que existe,
   e o `dados_funai` passa a chamar o pacote.
2. `inep_censo_escolar()` com as 6 tabelas e o ano como parâmetro. No `dados_funai`: bronze por
   ano, silver por tabela, depois a série histórica.
3. Tabelas por TI ainda não usadas: saneamento, envelhecimento, lideranças, número de etnias e
   línguas.
4. `ibge_censo_aldeias()` e as tabelas por município (rendimento, trabalho), conforme a demanda.

## 4. Implementado em 22/12/2026

- `R/ibge-sidra.R`: `ibge_sidra()`, `ibge_sidra_metadados()`, `ibge_censo_tabelas_indigenas()`
  (catálogo em `inst/extdata/`), `ibge_censo_pop_ti()`, `ibge_censo_etnia_ti()`,
  `ibge_censo_lingua_ti()` e `ibge_censo_localidades_ti()`.
- `R/inep-censo-escolar.R`: `inep_censo_escolar()`, `inep_censo_escolar_indigena()` e
  `inep_censo_escolar_dicionario()`.

Conferência contra as funções de download do `dados_funai` @ 6204434, as duas rodadas no mesmo
dia: população total por TI, por sexo e idade, língua e localidades batem valor a valor (1.146,
24.066, 12.284 e 85.755 linhas). Etnia: os 2.799 valores com número batem; a função nova mantém
também as 10.200 combinações TI × etnia com sigilo (`X`), que o `dados_funai` descarta hoje.

Censo Escolar, conferido com os zips de 2025 e 2010:

- 2025: o recorte padrão de `inep_censo_escolar_indigena()` (escola indígena ou em TI) traz as
  mesmas 3.780 escolas do bronze atual do `dados_funai`, com `QT_MAT_BAS` igual em todas as 3.777
  que têm matrícula. As 6 tabelas vêm com 291, 263, 218, 184, 88 e 49 colunas. Nessas escolas há
  19.114 docentes de cor/raça indígena.
- O critério "tem matrícula indígena" (`incluir_matricula_indigena = TRUE`) acrescenta 20.733
  escolas, quase todas fora de TI e com poucos estudantes indígenas declarados; por isso vem
  desligado.
- 2010: arquivo único com 371 colunas, 3.032 escolas indígenas ou em TI; dicionário com 370
  variáveis. O nome do dicionário nos zips antigos não está em UTF-8 e o `unzip` do R não o
  extrai; a função lê a entrada direto dos bytes do zip.
