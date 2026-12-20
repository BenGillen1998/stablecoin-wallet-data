DECLARE start_ts TIMESTAMP DEFAULT TIMESTAMP('2017-01-01 00:00:00+00');
DECLARE end_ts   TIMESTAMP DEFAULT TIMESTAMP('2025-01-01 00:00:00+00');

EXPORT DATA OPTIONS(
  uri='gs://{{GCS_BUCKET}}/eth/erc20/part-*.parquet',
  format='PARQUET',
  overwrite=true
) AS
SELECT
  t.block_timestamp,
  t.block_number,
  t.transaction_hash,
  t.token_address,
  tok.symbol,
  tok.name,
  tok.decimals,
  t.from_address AS erc20_from,
  t.to_address   AS erc20_to,
  t.value AS raw_value,
  CASE WHEN cf.address IS NOT NULL THEN 'smart_contract' ELSE 'eoa' END AS from_addr_type,
  CASE WHEN ct.address IS NOT NULL THEN 'smart_contract' ELSE 'eoa' END AS to_addr_type,
  SAFE_DIVIDE(CAST(t.value AS FLOAT64), POW(10, CAST(tok.decimals AS FLOAT64))) AS amount
FROM `bigquery-public-data.crypto_ethereum.token_transfers` AS t
LEFT JOIN `bigquery-public-data.crypto_ethereum.tokens` AS tok
  ON t.token_address = tok.address
LEFT JOIN `bigquery-public-data.crypto_ethereum.contracts` AS ct
  ON ct.address = t.to_address
LEFT JOIN `bigquery-public-data.crypto_ethereum.contracts` AS cf
  ON cf.address = t.from_address
WHERE t.block_timestamp BETWEEN start_ts AND end_ts;