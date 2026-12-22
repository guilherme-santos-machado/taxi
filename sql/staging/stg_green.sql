-- Staging: viagens green (LPEP / boro taxi), 2019-01 em diante.
--
-- Mesmas colunas, na mesma ordem, de stg_yellow: as duas views podem ser
-- unidas direto em sql/intermediate.
--
-- Mudanças de esquema absorvidas:
--   * VendorID, PULocationID, DOLocationID: BIGINT até 2023-01, INTEGER depois
--   * passenger_count, RatecodeID, payment_type, trip_type: DOUBLE até 2023-01, BIGINT depois
--   * ehail_fee: sem tipo (toda nula) em vários meses de 2019-09 a 2023-01
--   * cbd_congestion_fee existe a partir de 2025-01; request_source a partir de 2026-06
--   * green não tem airport_fee (não pode pegar passageiros nos aeroportos)

CREATE OR REPLACE VIEW stg_green AS
SELECT
    'green'                                                     AS service,
    strptime(regexp_extract(filename, '(\d{4}-\d{2})\.parquet$', 1), '%Y-%m')::DATE
                                                                AS source_month,

    CAST(VendorID AS INTEGER)                                   AS vendor_id,
    lpep_pickup_datetime                                        AS pickup_datetime,
    lpep_dropoff_datetime                                       AS dropoff_datetime,
    epoch(lpep_dropoff_datetime - lpep_pickup_datetime) / 60.0  AS trip_duration_min,

    CAST(passenger_count AS INTEGER)                            AS passenger_count,
    trip_distance                                               AS trip_distance_mi,
    CAST(RatecodeID AS INTEGER)                                 AS ratecode_id,
    CASE store_and_fwd_flag WHEN 'Y' THEN true WHEN 'N' THEN false END
                                                                AS store_and_fwd,
    CAST(PULocationID AS INTEGER)                               AS pu_location_id,
    CAST(DOLocationID AS INTEGER)                               AS do_location_id,
    CAST(payment_type AS INTEGER)                               AS payment_type_id,
    CAST(trip_type AS INTEGER)                                  AS trip_type_id,
    request_source,

    fare_amount,
    extra,
    mta_tax,
    tip_amount,
    tolls_amount,
    improvement_surcharge,
    congestion_surcharge,
    CAST(NULL AS DOUBLE)                                        AS airport_fee,    -- só yellow
    cbd_congestion_fee,
    CAST(ehail_fee AS DOUBLE)                                   AS ehail_fee,
    total_amount

FROM read_parquet('{raw_dir}/green/*.parquet', union_by_name = true, filename = true);
