# Taxi NYC

Análise das viagens de táxi yellow e green de Nova York (NYC TLC), de 2020-01 a 2026-10.

## Linguagens

- **SQL (DuckDB)**: limpeza, junções e agregações direto nos parquets.
- **R**: análise, estatística, gráficos (`ggplot2`) e mapas (`sf`).
- **Quarto**: relatórios e dashboard.

## Estrutura

```
data/raw/{yellow,green}/   parquets originais da TLC (fora do git)
data/taxi.duckdb           banco gerado pelo pipeline (fora do git)
reference/                 dicionários, lookup e shapefile das zonas
sql/staging/               padroniza nomes e tipos de cada fonte
sql/intermediate/          une yellow + green, cruza zonas, remove outliers
sql/marts/                 tabelas agregadas prontas para análise
R/                         funções reaproveitáveis (conexão, tema, mapas)
run_pipeline.R             roda o SQL em ordem: raw -> taxi.duckdb
analysis/                  relatórios Quarto (.qmd)
analysis/legacy/           scripts antigos, a migrar
dashboard/                 dashboard Quarto
outputs/                   figuras e relatórios gerados (fora do git)
```

## Dados

Os parquets não são versionados. Baixe os arquivos em
<https://www.nyc.gov/site/tlc/about/tlc-trip-record-data.page> e salve em
`data/raw/yellow/` e `data/raw/green/`, mantendo os nomes originais
(`yellow_tripdata_AAAA-MM.parquet`).

## Como rodar

1. Abra `taxi.Rproj` no RStudio.
2. `renv::restore()` para instalar os pacotes.
3. `source("run_pipeline.R")` para gerar `data/taxi.duckdb`.
4. Renderize os relatórios com `quarto render`.
