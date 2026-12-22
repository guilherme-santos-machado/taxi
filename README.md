# Taxi NYC

Análise das viagens de táxi yellow e green de Nova York (NYC TLC), de 2019-01 a 2026-10 (94 meses de cada serviço).

## Linguagens

- **SQL (DuckDB)**: limpeza, junções e agregações direto nos parquets.
- **R**: análise, estatística, gráficos (`ggplot2`) e mapas (`sf`).
- **Quarto**: relatórios e dashboard.

## Estrutura

```
data/raw/{yellow,green}/   parquets originais da TLC (fora do git)
data/taxi.duckdb           banco gerado pelo pipeline (fora do git)
reference/                 dicionários, shapefile e lookup das zonas
reference/lookups/         códigos de vendor, tarifa, pagamento, tipo de viagem
reference/periods.csv      períodos da pandemia até o congestion pricing
sql/staging/               padroniza nomes e tipos de cada fonte
sql/intermediate/          une yellow + green, cruza zonas, marca outliers
sql/marts/                 tabelas agregadas prontas para análise
R/                         funções reaproveitáveis (conexão, tema, mapas)
run_pipeline.R             roda o SQL em ordem: raw -> taxi.duckdb
analysis/base/             análise aprofundada da base
analysis/estudos/          estudos comparativos
analysis/legacy/           scripts antigos, a migrar
dashboard/                 dashboard Quarto
outputs/                   figuras e relatórios gerados (fora do git)
```

## Análises

### Base (`analysis/base/`)

| Relatório | Pergunta |
|---|---|
| `01_qualidade.qmd` | Nulos, outliers, datas fora do mês, registros incompletos (payment_type 0) |
| `02_perfil_viagens.qmd` | Distância, duração, valor, horário, dia da semana, passageiros |
| `03_zonas.qmd` | Origens e destinos, aeroportos, mapas por zona |
| `04_vendors.qmd` | Participação e receita por vendor (migração do script legado) |

### Estudos (`analysis/estudos/`)

| Relatório | Pergunta | Recorte |
|---|---|---|
| `pandemia.qmd` | Como volume, distância, valor e geografia mudaram em cada fase? | `periods.csv`, fases 1 a 4; 2019 como linha de base, mesmo mês do ano |
| `recente.qmd` | Como está o dado mais recente comparado ao mesmo mês do ano anterior? Qual o efeito do congestion pricing? | últimos 12 meses vs. 12 anteriores, fase 6 |
| `yellow_vs_green.qmd` | Para a mesma viagem, quanto cada serviço cobra e por quê? | só pares de zona atendidos pelos dois serviços |

## Marts planejados (`sql/marts/`)

| Mart | Granularidade | Usado em |
|---|---|---|
| `daily_service.sql` | dia × serviço × período | pandemia, recente |
| `monthly_service_zone.sql` | mês × serviço × borough de origem | pandemia, recente, zonas |
| `fare_components.sql` | mês × serviço: tarifa, gorjeta, taxas, congestion | recente, yellow vs green |
| `comparable_trips.sql` | par de zonas × faixa de distância × hora × serviço | yellow vs green |
| `daily_revenue_vendor.sql` | dia × vendor | vendors |

A comparação yellow vs green usa só viagens comparáveis porque os serviços
atendem áreas diferentes: o green não pode pegar passageiros na rua em Manhattan
abaixo da W 110th St / E 96th St nem nos aeroportos. Comparar médias gerais mistura preço com geografia.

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
