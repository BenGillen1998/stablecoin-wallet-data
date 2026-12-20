DECLARE start_ts TIMESTAMP DEFAULT TIMESTAMP('2017-01-01 00:00:00+00');
DECLARE end_ts   TIMESTAMP DEFAULT TIMESTAMP('2025-01-01 00:00:00+00');

EXPORT DATA OPTIONS(
  uri='gs://{{GCS_BUCKET}}/eth/trace/part-*.parquet',
  format='PARQUET',
  overwrite=true
) AS
SELECT
  txn.block_timestamp,
  txn.block_number,
  txn.transaction_hash AS tx_hash,
  txn.transaction_index AS tx_index,
  txn.from_address,
  txn.to_address,
  txn.trace_address,
  txn.gas,
  txn.gas_used,
  txn.trace_type,
  txn.call_type,
  txn.reward_type,
  txn.value AS value_wei,
  txn.value / 1e18 AS value_eth,
  CASE WHEN cf.address IS NOT NULL THEN 'smart_contract' ELSE 'eoa' END AS from_addr_type,
  CASE WHEN ct.address IS NOT NULL THEN 'smart_contract' ELSE 'eoa' END AS to_addr_type,
FROM `bigquery-public-data.crypto_ethereum.traces` AS txn
LEFT JOIN `bigquery-public-data.crypto_ethereum.contracts` AS ct
  ON ct.address = txn.to_address
LEFT JOIN `bigquery-public-data.crypto_ethereum.contracts` AS cf
  ON cf.address = txn.from_address
WHERE txn.block_timestamp BETWEEN start_ts AND end_ts
  AND txn.status = 1;