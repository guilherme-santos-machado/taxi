-- Staging: viagens yellow (TPEP), 2019-01 em diante.
--
-- Só padroniza nomes e tipos; nenhuma linha é removida ou corrigida aqui.
-- Regras de qualidade e outliers ficam em sql/intermediate.
--
-- Mudanças de esquema absorvidas (ver README de sql/):
--   * VendorID, PULocationID, DOLocationID: BIGINT até 2023-01, INTEGER depois
--   * passenger_count, RatecodeID: DOUBLE até 2023-01, BIGINT depois
--   * airport_fee vira Airport_fee em 2023-02 (union_by_name junta, sem diferenciar maiúsculas)
--   * cbd_congestion_fee existe a partir de 2025-01; request_source a partir de 2026-06

CREATE OR REPLACE VIEW stg_yellow AS
SELECT
    'yellow'                                                    AS service,
    strptime(regexp_extract(filename, '(\d{4}-\d{2})\.parquet$', 1), '%Y-%m')::DATE
                                                                AS source_month,

    CAST(VendorID AS INTEGER)                                   AS vendor_id,
    tpep_pickup_datetime                                        AS pickup_datetime,
    tpep_dropoff_datetime                                       AS dropoff_datetime,
    epoch(tpep_dropoff_datetime - tpep_pickup_datetime) / 60.0  AS trip_duration_min,

    CAST(passenger_count AS INTEGER)                            AS passenger_count,
    trip_distance                                               AS trip_distance_mi,
    CAST(RatecodeID AS INTEGER)                                 AS ratecode_id,
    CASE store_and_fwd_flag WHEN 'Y' THEN true WHEN 'N' THEN false END
                                                                AS store_and_fwd,
    CAST(PULocationID AS INTEGER)                               AS pu_location_id,
    CAST(DOLocationID AS INTEGER)                               AS do_location_id,
    CAST(payment_type AS INTEGER)                               AS payment_type_id,
    CAST(NULL AS INTEGER)                                       AS trip_type_id,   -- só green
    request_source,

    fare_amount,
    extra,
    mta_tax,
    tip_amount,
    tolls_amount,
    improvement_surcharge,
    congestion_surcharge,
    airport_fee,
    cbd_congestion_fee,
    CAST(NULL AS DOUBLE)                                        AS ehail_fee,      -- só green
    total_amount

FROM read_parquet('{raw_dir}/yellow/*.parquet', union_by_name = true, filename = true);
