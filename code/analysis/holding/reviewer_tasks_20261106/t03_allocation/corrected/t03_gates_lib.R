# t03_gates_lib.R -- the piece-level gates, shared by t03_gates.R and the negative controls in test_t03_e2e.R.
# piece_checks reads a rule's pieces and the chunk's block table, both from disk, so nothing here shares a number with the engine's own state.

# stock_df: wallet, symbol, stock. Returns per-pair sums and one row of block-level worst cases.
piece_checks <- function(con, pieces, blocks, stock_df, wstart, wend, rel_tol = 1e-12, older_tol = 1e-9) {
  q <- function(s) gsub("'", "''", s)
  duckdb_register(con, "stock_df", stock_df, overwrite = TRUE)
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE p AS SELECT * FROM read_parquet('%s')", q(pieces)))
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE b AS
    SELECT x.*, COALESCE(st.stock, 0) AS stock FROM read_parquet('%s') x LEFT JOIN stock_df st USING (wallet, symbol)", q(blocks)))
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE g AS SELECT wallet, symbol, SUM(r + s) + MAX(stock) AS flow FROM b GROUP BY 1, 2")
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE bk AS
    SELECT *, GREATEST(stock + COALESCE(SUM(r - s) OVER (PARTITION BY wallet, symbol ORDER BY t ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING), 0), 0) AS K FROM b")
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE po AS SELECT wallet, symbol, epoch(out_ts) AS t, SUM(amount) AS x FROM p
    WHERE class IN ('matched', 'anomalous_negative', 'unfunded_outflow') GROUP BY 1, 2, 3")
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE pi AS SELECT wallet, symbol, epoch(in_ts) AS t, SUM(amount) AS x FROM p
    WHERE NOT is_initial AND class IN ('matched', 'anomalous_negative', 'still_held') GROUP BY 1, 2, 3")
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE pz AS SELECT wallet, symbol, epoch(in_ts) AS t, SUM(amount) AS x FROM p
    WHERE NOT is_initial AND class = 'matched' AND same_block IS TRUE GROUP BY 1, 2, 3")
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE j AS
    SELECT COALESCE(k.wallet, o.wallet, n.wallet, z.wallet) AS wallet, COALESCE(k.symbol, o.symbol, n.symbol, z.symbol) AS symbol,
           COALESCE(k.t, o.t, n.t, z.t) AS t, COALESCE(k.r, 0) AS r, COALESCE(k.s, 0) AS s, COALESCE(k.mtx, 0) AS mtx,
           COALESCE(k.rrem, 0) AS rrem, COALESCE(k.srem, 0) AS srem, COALESCE(k.K, 0) AS K,
           COALESCE(o.x, 0) AS x_out, COALESCE(n.x, 0) AS x_in, COALESCE(z.x, 0) AS x_zero, k.t IS NULL AS no_block
    FROM bk k FULL OUTER JOIN po o ON k.wallet = o.wallet AND k.symbol = o.symbol AND k.t = o.t
    FULL OUTER JOIN pi n ON COALESCE(k.wallet, o.wallet) = n.wallet AND COALESCE(k.symbol, o.symbol) = n.symbol AND COALESCE(k.t, o.t) = n.t
    FULL OUTER JOIN pz z ON COALESCE(k.wallet, o.wallet, n.wallet) = z.wallet AND COALESCE(k.symbol, o.symbol, n.symbol) = z.symbol AND COALESCE(k.t, o.t, n.t) = z.t")
  blk <- dbGetQuery(con, sprintf("
    SELECT COUNT(*) AS n_blocks,
           SUM(CASE WHEN no_block THEN 1 ELSE 0 END) AS n_piece_block_without_a_block,
           SUM(CASE WHEN ABS(x_out - s) > %1$.17g * g.flow THEN 1 ELSE 0 END) AS n_out_viol,
           SUM(CASE WHEN ABS(x_in  - r) > %1$.17g * g.flow THEN 1 ELSE 0 END) AS n_in_viol,
           SUM(CASE WHEN x_zero > LEAST(r, s) + %1$.17g * g.flow THEN 1 ELSE 0 END) AS n_zero_over_min,
           SUM(CASE WHEN ABS(x_zero - LEAST(r, s)) > %2$.17g * g.flow THEN 1 ELSE 0 END) AS n_zero_ne_min,
           SUM(CASE WHEN ABS(x_zero - LEAST(r, GREATEST(s - K, 0))) > %2$.17g * g.flow THEN 1 ELSE 0 END) AS n_zero_ne_O,
           SUM(CASE WHEN ABS(x_zero - (mtx + LEAST(rrem, GREATEST(srem - K, 0)))) > %2$.17g * g.flow THEN 1 ELSE 0 END) AS n_zero_ne_Otx,
           MAX(ABS(x_out - s)) AS max_gap_out, MAX(ABS(x_in - r)) AS max_gap_in,
           MAX(ABS(x_out - s) / g.flow) AS max_rel_out, MAX(ABS(x_in - r) / g.flow) AS max_rel_in
    FROM j LEFT JOIN g USING (wallet, symbol)", rel_tol, older_tol))
  blk[is.na(blk)] <- 0
  # a pair with stock and no block has no row in g; it is checked through the per-pair table
  pair <- dbGetQuery(con, sprintf("
    WITH s AS (
      SELECT wallet, symbol,
        COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial), 0) AS matched,
        COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial AND same_block IS TRUE), 0) AS zero,
        COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial AND same_tx IS TRUE), 0) AS same_tx,
        COALESCE(SUM(amount) FILTER (WHERE class = 'anomalous_negative'), 0) AS anomalous,
        COALESCE(SUM(amount) FILTER (WHERE class = 'still_held' AND NOT is_initial), 0) AS held,
        COALESCE(SUM(amount) FILTER (WHERE class = 'unfunded_outflow'), 0) AS unfunded,
        COALESCE(SUM(amount) FILTER (WHERE is_initial AND class = 'matched'), 0) AS stock_matched,
        COALESCE(SUM(amount) FILTER (WHERE is_initial AND class = 'still_held'), 0) AS stock_held,
        COALESCE(SUM(amount) FILTER (WHERE is_initial AND class NOT IN ('matched', 'still_held')), 0) AS stock_other,
        MIN(amount) AS min_amount,
        COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND out_ts < in_ts), 0) AS future_matched,
        COALESCE(SUM(amount) FILTER (WHERE class = 'anomalous_negative' AND out_ts >= in_ts), 0) AS anom_not_future,
        COALESCE(SUM(amount * dwell_sec) FILTER (WHERE class IN ('matched', 'anomalous_negative')), 0)
          + COALESCE(SUM(amount * censored_sec) FILTER (WHERE class = 'still_held'), 0)
          - COALESCE(SUM(amount * (%1$.17g - epoch(out_ts))) FILTER (WHERE class = 'unfunded_outflow'), 0) AS expo_lhs
      FROM p GROUP BY 1, 2),
    f AS (SELECT wallet, symbol, SUM(r) AS inflow, SUM(s) AS outflow, SUM((r - s) * (%1$.17g - t)) AS expo_flow FROM b GROUP BY 1, 2)
    SELECT COALESCE(s.wallet, f.wallet) AS wallet, COALESCE(s.symbol, f.symbol) AS symbol,
           s.* EXCLUDE (wallet, symbol), COALESCE(f.inflow, 0) AS inflow, COALESCE(f.outflow, 0) AS outflow, COALESCE(f.expo_flow, 0) AS expo_flow
    FROM s FULL OUTER JOIN f ON s.wallet = f.wallet AND s.symbol = f.symbol", wend))
  num <- setdiff(names(pair), c("wallet", "symbol")); for (k in num) pair[[k]][is.na(pair[[k]])] <- 0
  st <- stock_df$stock[match(paste(pair$wallet, pair$symbol), paste(stock_df$wallet, stock_df$symbol))]; st[is.na(st)] <- 0
  pair$stock <- st
  pair$expo_rhs <- st * (wend - wstart) + pair$expo_flow
  pair$gross <- pair$inflow + pair$outflow + st
  for (t in c("p", "b", "g", "bk", "po", "pi", "pz", "j")) dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", t))
  duckdb_unregister(con, "stock_df")
  list(block = blk, pair = pair)
}

# The gates on one rule's piece_checks, as a named list of failures: an empty list is a pass. span = wend - wstart.
judge_pieces <- function(chk, code, span, pair_tol = 1e-9, expo_tol = 1e-9) {
  v <- list(); b <- chk$block; p <- chk$pair
  if (b$n_piece_block_without_a_block > 0) v$blocks <- sprintf("%d piece blocks have no block in the events", b$n_piece_block_without_a_block)
  if (b$n_out_viol > 0) v$conserve_out <- sprintf("%d blocks: pieces out != outflow (worst $%.6g)", b$n_out_viol, b$max_gap_out)
  if (b$n_in_viol > 0) v$conserve_in <- sprintf("%d blocks: pieces in != inflow (worst $%.6g)", b$n_in_viol, b$max_gap_in)
  if (b$n_zero_over_min > 0) v$zero_over_min <- sprintf("%d blocks: same-block dollars above min(r, s)", b$n_zero_over_min)
  if (code %in% c("FIFO_BASE", "LIFO_S1", "LIFO_S2") && b$n_zero_ne_min > 0) v$zero_fixed <- sprintf("%d blocks: same-block dollars != min(r, s)", b$n_zero_ne_min)
  if (code == "OLDER" && b$n_zero_ne_O > 0) v$zero_O <- sprintf("%d blocks: same-block dollars != the closed form O", b$n_zero_ne_O)
  if (code == "OLDER_TX" && b$n_zero_ne_Otx > 0) v$zero_Otx <- sprintf("%d blocks: same-block dollars != the closed form Otx", b$n_zero_ne_Otx)
  if (any(p$min_amount <= 0 & p$gross > 0, na.rm = TRUE)) v$negative <- sprintf("%d pairs hold a non-positive piece", sum(p$min_amount <= 0 & p$gross > 0, na.rm = TRUE))
  if (sum(p$future_matched) > 0) v$future <- sprintf("$%.6g of matched dollars left before their inflow", sum(p$future_matched))
  if (sum(p$anom_not_future) > 0) v$anom_class <- sprintf("$%.6g of anomalous dollars did not leave before their inflow", sum(p$anom_not_future))
  sg <- abs(p$stock_matched + p$stock_held - p$stock)
  if (any(sg > pair_tol * pmax(p$gross, 1))) v$stock_mass <- sprintf("%d pairs: the stock lot's dollars != the certified stock (worst $%.6g)", sum(sg > pair_tol * pmax(p$gross, 1)), max(sg))
  if (sum(p$stock_other) > 0) v$stock_class <- sprintf("$%.6g of stock in a class other than matched or held", sum(p$stock_other))
  eg <- abs(p$expo_lhs - p$expo_rhs); et <- expo_tol * pmax(p$gross, 1) * span
  if (any(eg > et)) v$exposure <- sprintf("%d pairs break the exposure identity (worst %.3g of gross flow x span)", sum(eg > et), max(eg / (pmax(p$gross, 1) * span)))
  v
}
