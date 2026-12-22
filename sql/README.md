# SQL

Transformações executadas pelo `run_pipeline.R`, camada por camada, em ordem
alfabética dentro de cada pasta. O resultado fica em `data/taxi.duckdb`.

Os caminhos usam marcadores trocados por `R/db.R`:

| Marcador | Pasta |
|---|---|
| `{raw_dir}` | `data/raw` |
| `{reference_dir}` | `reference` |

## Staging

Views sobre os parquets (não copiam dados). Só padronizam nomes e tipos:
nenhuma linha é removida ou corrigida.

| View | Fonte | Linhas (2019-01 a 2026-10) |
|---|---|---|
| `stg_yellow` | `data/raw/yellow/*.parquet` | 346,0 milhões |
| `stg_green` | `data/raw/green/*.parquet` | 12,4 milhões |

As duas têm as mesmas colunas, na mesma ordem e com os mesmos tipos:

| Coluna | Tipo | Origem / regra |
|---|---|---|
| `service` | VARCHAR | `'yellow'` ou `'green'` |
| `source_month` | DATE | mês do nome do arquivo (`..._2024-03.parquet` → 2024-03-01) |
| `vendor_id` | INTEGER | `VendorID` → `reference/lookups/vendor.csv` |
| `pickup_datetime` | TIMESTAMP | `tpep_` / `lpep_pickup_datetime` |
| `dropoff_datetime` | TIMESTAMP | `tpep_` / `lpep_dropoff_datetime` |
| `trip_duration_min` | DOUBLE | dropoff − pickup, em minutos |
| `passenger_count` | INTEGER | |
| `trip_distance_mi` | DOUBLE | milhas, do taxímetro |
| `ratecode_id` | INTEGER | `RatecodeID` → `ratecode.csv` |
| `store_and_fwd` | BOOLEAN | `Y` → true, `N` → false |
| `pu_location_id` | INTEGER | `PULocationID` → `taxi_zone_lookup.csv` |
| `do_location_id` | INTEGER | `DOLocationID` → `taxi_zone_lookup.csv` |
| `payment_type_id` | INTEGER | `payment_type` → `payment_type.csv` |
| `trip_type_id` | INTEGER | só green; `trip_type` → `trip_type.csv` |
| `request_source` | VARCHAR | a partir de 2026-06 (CC, A, HVxxxx, EHxxxx) |
| `fare_amount` … `improvement_surcharge` | DOUBLE | como no bruto |
| `congestion_surcharge` | DOUBLE | |
| `airport_fee` | DOUBLE | só yellow; com valores a partir de 2021 |
| `cbd_congestion_fee` | DOUBLE | a partir de 2025-01 |
| `ehail_fee` | DOUBLE | só green; quase toda nula |
| `total_amount` | DOUBLE | |

### Mudanças de esquema absorvidas

| Coluna | Até 2023-01 | A partir de 2023-02 |
|---|---|---|
| `VendorID`, `PULocationID`, `DOLocationID` | BIGINT | INTEGER |
| `passenger_count`, `RatecodeID` | DOUBLE | BIGINT |
| `payment_type`, `trip_type` (green) | DOUBLE | BIGINT |
| `airport_fee` (yellow) | `airport_fee` | `Airport_fee` |

Conferido: nenhum valor DOUBLE tinha parte decimal antes da conversão para INTEGER.

### Validação (dez/2026)

- Linhas por arquivo iguais aos metadados dos 188 parquets (358.372.288 no total).
- Soma de `total_amount` igual entre bruto e staging nos dois serviços.
- `store_and_fwd_flag` só tem `Y`, `N` ou nulo no bruto.

### Problemas encontrados (tratar em `intermediate`)

| Regra | Yellow | Green |
|---|---|---|
| Pickup fora do mês do arquivo | 0,003% | 0,014% |
| Duração ≤ 0 | 0,36% | 0,19% |
| Duração > 6 h | 0,13% | 0,40% |
| Distância ≤ 0 | 1,81% | 3,45% |
| Distância > 100 mi | 0,004% | 0,036% |
| Total negativo | 0,81% | 0,29% |
| Registro incompleto (`payment_type` 0, sem ratecode/passageiros) | ver `reference/lookups/README.md` | — |
