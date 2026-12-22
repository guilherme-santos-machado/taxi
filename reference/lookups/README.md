# Lookups

Tabelas de códigos usadas para dar nome às colunas numéricas das viagens.

Fonte: dicionários em `reference/dictionaries/`
(yellow de 05/11/2026, green de 18/03/2025).

| Arquivo | Coluna nos dados | Serviço |
|---|---|---|
| `vendor.csv` | `VendorID` | yellow, green |
| `ratecode.csv` | `RatecodeID` | yellow, green |
| `payment_type.csv` | `payment_type` | yellow, green |
| `trip_type.csv` | `trip_type` | só green |

`*_name` é o texto original do dicionário; `*_pt` é a tradução usada nos gráficos.

## Observações sobre os dados

Contagens de 2020-01 a 2026-10, salvo indicação.

- **VendorID 4** só aparece em 2019 (267.080 viagens yellow) e não está no
  dicionário atual. Fica como `documented = false`.
- **VendorID 5** aparece nos dados (316 viagens yellow, 12 green; mais 276 e 9
  em 2019), mas não está no dicionário. Fica como `documented = false`.
- **VendorID 7 (Helix)** só aparece no dicionário do yellow.
- **payment_type 0** (30,9 milhões de viagens yellow) coincide com as linhas sem
  `RatecodeID`, `store_and_fwd_flag`, `passenger_count` e `congestion_surcharge`
  (as quatro nulas em 100% dessas linhas): são registros incompletos.
  Tratar no `sql/intermediate`.
- **payment_type 6** (Voided trip) não aparece em nenhum arquivo.
- **store_and_fwd_flag** (Y/N) não tem lookup: vira booleano no `sql/staging`.
