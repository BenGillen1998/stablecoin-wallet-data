#!/usr/bin/env Rscript
# t04_gfactor.R -- reviewer task 4, candidate cause A. The deduplication key has no log index, so genuine identical transfers inside one
# transaction collapsed into one row. A key's raw multiplicity is m = t(token) c(from) c(to) g: t and c are the export-join factors read off the data
# (dedup_factor_sample.R's factorisation), g the genuine copies. This job finds every roster leg with g > 1 and replays each pair's running balance
# with those copies restored. It writes nothing over certified outputs.
#   env: DEDUP_DIR EVENTS INIT ROSTER DEFICIT_PAIRS SHORTFALL_PAIRS OUT_DIR SCRATCH_DIR [DUCK_MEM DUCK_THREADS SLICES BUCKETS]
suppressMessages({ library(DBI); library(duckdb) })
source("rt_lib.R")
OUT <- env_req("OUT_DIR"); STG <- env_req("SCRATCH_DIR"); DD <- env_req("DEDUP_DIR"); EV <- env_req("EVENTS"); INIT <- env_req("INIT")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE); dir.create(STG, recursive = TRUE, showWarnings = FALSE)
R <- new_report(file.path(OUT, "t04_gfactor_report.txt"), "t04_gfactor.R -- reviewer task 4: restoring genuine repeats collapsed by the deduplication key")
K <- as.integer(Sys.getenv("BUCKETS", "16")); SLICES <- as.integer(Sys.getenv("SLICES", "8"))
WSTART <- "2020-01-01"; WEND <- "2025-01-01"; WETH <- "0xc02aaa39b223fe8d0a0e5c4f27ead9083c756cc2"
q <- function(s) gsub("'", "''", s)
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, sprintf("PRAGMA temp_directory='%s';", file.path(STG, "duck")))
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
if (nzchar(Sys.getenv("DUCK_THREADS"))) dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS"))))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")
SRC <- sprintf("read_parquet('%s', hive_partitioning = false)", q(file.path(DD, "ym=*", "part.parquet")))
SET <- sub(".*= ([0-9a-f]{32})$", "\\1", readLines(file.path(DD, "_MANIFEST.txt"), n = 1L))
gate(R, "the deduplicated copy is set md5 f35e7e69", identical(SET, "f35e7e69db96e8c7f5e018b2a8773bc0"), SET)
manifest(R, list(events = EV, init = INIT, roster = env_req("ROSTER"), deficit_pairs = env_req("DEFICIT_PAIRS"), shortfall_pairs = env_req("SHORTFALL_PAIRS"), script = "t04_gfactor.R", lib = "rt_lib.R"))
coins <- rbind(SC_COINS, data.frame(symbol = "WETH", token_address = WETH, decimals = 18))
duckdb_register(con, "coins", coins, overwrite = TRUE)
bi <- readRDS(env_req("ROSTER")); w <- tolower(as.character(bi$wallet)); w <- unique(w[!is.na(w) & grepl("^0x[0-9a-f]{40}$", w)])
gate(R, "the roster has 1,000 wallets", length(w) == 1000L, as.character(length(w)))
duckdb_register(con, "roster", data.frame(wallet = w), overwrite = TRUE)

# ---- the factors, as dedup_factor_sample.R reads them: t = the token's smallest multiplicity, c = an address's smallest residual
SK <- file.path(STG, "keys20.parquet")
if (!file.exists(SK)) { stamp("staging the 20 tokens' keys")
  dbExecute(con, sprintf("COPY (SELECT c.symbol AS tok, hash(e.erc20_from) AS fh, hash(e.erc20_to) AS th, e.multiplicity AS m FROM %s e JOIN coins c ON e.token_address = c.token_address) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", SRC, q(paste0(SK, ".tmp"))))
  file.rename(paste0(SK, ".tmp"), SK) }
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE tf AS SELECT tok, MIN(m) AS t FROM read_parquet('%s') GROUP BY tok", q(SK)))
tfv <- dbGetQuery(con, "SELECT tok, t FROM tf"); gate(R, "every token factor t is 1, as the certified factorisation found", all(as.numeric(tfv$t) == 1), paste(tfv$tok[as.numeric(tfv$t) != 1], collapse = ","))
SC2 <- file.path(STG, "cfac")
if (!file.exists(file.path(SC2, "_DONE"))) { unlink(SC2, recursive = TRUE); dir.create(SC2)
  for (b in 0:(K - 1)) { stamp(sprintf("address factors, bucket %d of %d", b + 1, K))
    dbExecute(con, sprintf("COPY (WITH k AS (SELECT s.fh, s.th, s.m // f.t AS r FROM read_parquet('%s') s JOIN tf f USING (tok))
      SELECT a, MIN(r) AS c FROM (SELECT fh AS a, r FROM k WHERE fh %% %d = %d UNION ALL SELECT th AS a, r FROM k WHERE th %% %d = %d) GROUP BY a) TO '%s' (FORMAT PARQUET)", q(SK), K, b, K, b, q(file.path(SC2, sprintf("b%02d.parquet", b)))))
  }
  writeLines("done", file.path(SC2, "_DONE")) }
CG <- sprintf("read_parquet('%s')", q(file.path(SC2, "b*.parquet")))
na2 <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS addresses, COUNT(*) FILTER (WHERE c > 1) AS dup, MAX(c) AS max_c FROM %s", CG))
gate(R, "the address factors reproduce the certified factorisation: 61,322,991 addresses, 24,564 with c > 1, largest 723", as.numeric(na2$addresses) == 61322991 && as.numeric(na2$dup) == 24564 && as.numeric(na2$max_c) == 723, sprintf("%s, %s, %s", na2$addresses, na2$dup, na2$max_c))

# ---- every roster leg above the prediction, all years: the same selection as the collector's scan
XP <- file.path(STG, "roster_above_prediction.parquet")
if (!file.exists(XP)) { stamp("finding the roster's keys above the prediction")
  dbExecute(con, sprintf("COPY (
    WITH e AS (SELECT e.transaction_hash AS tx, e.block_number AS block_num, CAST(e.block_timestamp AS TIMESTAMP) AS ts, c.symbol, e.token_address, lower(e.erc20_from) AS f, lower(e.erc20_to) AS t_addr, e.raw_value,
                      TRY_CAST(e.raw_value AS DOUBLE) / POWER(10.0, c.decimals) AS amount, e.multiplicity AS m, hash(e.erc20_from) AS fh, hash(e.erc20_to) AS th
               FROM %s e JOIN coins c ON e.token_address = c.token_address
               WHERE c.symbol <> 'WETH' AND e.multiplicity > 1 AND COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0 AND e.block_timestamp < TIMESTAMP '%s'
                 AND lower(e.erc20_from) <> lower(e.erc20_to)
                 AND (lower(e.erc20_from) IN (SELECT wallet FROM roster) OR lower(e.erc20_to) IN (SELECT wallet FROM roster)))
    SELECT e.* EXCLUDE (fh, th), cf.c AS c_from, ct.c AS c_to, cf.c * ct.c AS p
    FROM e JOIN %s cf ON cf.a = e.fh JOIN %s ct ON ct.a = e.th) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", SRC, WEND, CG, CG, q(paste0(XP, ".tmp"))))
  file.rename(paste0(XP, ".tmp"), XP) }
dbExecute(con, sprintf("CREATE OR REPLACE VIEW mk AS SELECT *, m / p AS g_real, m // p AS g_int, (m %% p = 0) AS divisible FROM read_parquet('%s')", q(XP)))
sm <- dbGetQuery(con, "SELECT COUNT(*) AS merged_keys, COUNT(*) FILTER (WHERE m = p) AS explained, COUNT(*) FILTER (WHERE m > p AND divisible) AS above, COUNT(*) FILTER (WHERE NOT divisible OR m < p) AS other,
    SUM(amount) FILTER (WHERE m > p AND divisible) AS usd_one_copy, SUM((g_int - 1) * amount) FILTER (WHERE m > p AND divisible) AS usd_extra FROM mk")
say(R, ""); say(R, "=== the roster's merged keys, all years ==="); say(R, "  merged keys %s | explained by the joins %s | above the prediction %s | neither %s | one copy of the above-prediction keys $%.6e | their extra copies $%.6e", sm$merged_keys, sm$explained, sm$above, sm$other, sm$usd_one_copy, sm$usd_extra)

# ---- signed extra legs per wallet: the copies the deduplicated events lack
dbExecute(con, "CREATE OR REPLACE TEMP TABLE extra AS
  WITH k AS (SELECT * FROM mk WHERE m > p AND divisible)
  SELECT t_addr AS wallet, symbol, ts, block_num, tx, (g_int - 1) * amount AS amount, 1 AS dir, g_int AS g, amount AS one, f AS counterparty, raw_value, m, p FROM k WHERE t_addr IN (SELECT wallet FROM roster)
  UNION ALL
  SELECT f AS wallet, symbol, ts, block_num, tx, (g_int - 1) * amount AS amount, -1 AS dir, g_int AS g, amount AS one, t_addr AS counterparty, raw_value, m, p FROM k WHERE f IN (SELECT wallet FROM roster)")
dbExecute(con, sprintf("COPY extra TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", q(file.path(OUT, "t04_extra_legs.parquet"))))

# ---- running balances per block, before and after, in slices. The certified deficit (ledger_deficits.R, TIE_RULE=netted) must come back first
dbExecute(con, sprintf("CREATE OR REPLACE VIEW ev AS SELECT lower(CAST(wallet AS VARCHAR)) AS wallet, symbol, ts, amount, dir, tx_hash, block_num FROM read_parquet('%s')", q(EV)))
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE init AS SELECT lower(CAST(wallet AS VARCHAR)) AS wallet, symbol, CAST(init_used_adopted AS DOUBLE) AS init0, CAST(deficit_added AS DOUBLE) AS deficit_added FROM read_csv_auto('%s', header = true)", q(INIT)))
replay <- function(k) { dbGetQuery(con, sprintf("
  WITH base AS (SELECT wallet, symbol, ts, SUM(dir * amount) AS net, SUM(amount) AS gross FROM ev WHERE ts >= TIMESTAMP '%1$s' AND hash(wallet) %% %2$d = %3$d GROUP BY 1, 2, 3),
       add1 AS (SELECT wallet, symbol, ts, SUM(dir * amount) AS net, SUM(amount) AS gross FROM extra WHERE ts >= TIMESTAMP '%1$s' AND hash(wallet) %% %2$d = %3$d GROUP BY 1, 2, 3),
       j AS (SELECT COALESCE(b.wallet, a.wallet) AS wallet, COALESCE(b.symbol, a.symbol) AS symbol, COALESCE(b.ts, a.ts) AS ts, COALESCE(b.net, 0) AS net0, COALESCE(b.net, 0) + COALESCE(a.net, 0) AS net1,
                    COALESCE(b.gross, 0) AS gross0, COALESCE(b.gross, 0) + COALESCE(a.gross, 0) AS gross1
             FROM base b FULL OUTER JOIN add1 a ON b.wallet = a.wallet AND b.symbol = a.symbol AND b.ts = a.ts),
       r AS (SELECT j.*, COALESCE(i.init0, 0) AS init0, SUM(net0) OVER w AS c0, SUM(net1) OVER w AS c1 FROM j LEFT JOIN init i ON i.wallet = j.wallet AND i.symbol = j.symbol WINDOW w AS (PARTITION BY j.wallet, j.symbol ORDER BY j.ts ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW))
  SELECT wallet, symbol, MIN(init0) AS init0, SUM(gross0) AS flow0, SUM(gross1) AS flow1, GREATEST(0, -MIN(init0 + c0)) AS deficit0, GREATEST(0, -MIN(init0 + c1)) AS deficit1,
         SUM(net0) AS net0, SUM(net1) AS net1, ARG_MIN(ts, init0 + c0) AS ts_min0 FROM r GROUP BY 1, 2", WSTART, SLICES, k)) }
P <- do.call(rbind, lapply(seq_len(SLICES) - 1L, function(k) { stamp(sprintf("replay slice %d of %d", k + 1L, SLICES)); replay(k) }))
ref <- read_doc(env_req("DEFICIT_PAIRS"), colClasses = c(wallet = "character"))
mt <- match(paste(P$wallet, P$symbol), paste(ref$wallet, ref$symbol)); tol <- 1e-9 * pmax(P$flow0, 1)
gapd <- abs(P$deficit0 - ifelse(is.na(mt), 0, ref$deficit[mt]))
gate(R, "the replay's baseline deficit is the certified ledger's, pair by pair (1e-9 of the pair's flow)", all(gapd <= tol | gapd < 1e-6), sprintf("%d pairs, %d over tolerance, largest gap %.3g", nrow(P), sum(gapd > tol & gapd >= 1e-6), max(gapd)))
n0 <- sum(P$deficit0 > tol); s0 <- sum(P$deficit0)
gate(R, "the baseline is 119 pairs above 1e-9 of flow and $980,373,479", n0 == 119L && abs(s0 - 980373478.53) < 1, sprintf("%d pairs, $%.2f", n0, s0))
n1 <- sum(P$deficit1 > 1e-9 * pmax(P$flow1, 1)); s1 <- sum(P$deficit1)
say(R, ""); say(R, "=== after restoring every key above the prediction ==="); say(R, "  pairs above 1e-9 of flow: %d -> %d | deficit $%.6e -> $%.6e (%.2f%% of it removed)", n0, n1, s0, s1, 100 * (1 - s1 / s0))
# pair-level extra dollars by side
X <- dbGetQuery(con, "SELECT wallet, symbol, SUM(amount) FILTER (WHERE dir = 1) AS extra_in, SUM(amount) FILTER (WHERE dir = -1) AS extra_out, COUNT(*) FILTER (WHERE dir = 1) AS keys_in, COUNT(*) FILTER (WHERE dir = -1) AS keys_out, MAX(g) AS max_g FROM extra GROUP BY 1, 2")
P <- merge(P, X, by = c("wallet", "symbol"), all.x = TRUE); for (k in c("extra_in", "extra_out", "keys_in", "keys_out", "max_g")) { P[[k]] <- as.numeric(P[[k]]); P[[k]][is.na(P[[k]])] <- 0 }
SP <- read_doc(env_req("SHORTFALL_PAIRS"), colClasses = c(wallet = "character")); P$unfunded <- SP$unfunded[match(paste(P$wallet, P$symbol), paste(SP$wallet, SP$symbol))]; P$unfunded[is.na(P$unfunded)] <- 0
P <- P[order(-P$deficit0), ]
write_csv_doc(P, file.path(OUT, "t04_pair_replay.csv"), c("t04: each wallet-token pair's in-window running balance per block, before (deficit0) and after (deficit1) restoring the genuine-repeat candidates. Dollars at par",
  "extra_in, extra_out: dollars of extra copies g - 1 restored on each side, keys_*: keys above the prediction. unfunded: the certified terminal shortfall (ledger_terminal_shortfall_pairs.csv). init0: recorded opening stock",
  "g is inferred from the export-join factorisation, not read from a log index; the receipt check tests it"))
say(R, ""); say(R, "=== the twenty largest pairs by baseline deficit ===")
for (i in seq_len(min(20L, nrow(P)))) with(P[i, ], say(R, "  %s %-6s deficit $%14.2f -> $%14.2f | unfunded $%14.2f | extra in $%14.2f, out $%14.2f, keys %d / %d, max g %d", wallet, symbol, deficit0, deficit1, unfunded, extra_in, extra_out, keys_in, keys_out, max_g))
top <- P[cumsum(P$deficit0) <= 0.995 * s0 | seq_len(nrow(P)) <= 40L, c("wallet", "symbol")]; duckdb_register(con, "toppairs", top, overwrite = TRUE)
gate(R, "the audited pairs cover at least 99% of the deficit", sum(P$deficit0[paste(P$wallet, P$symbol) %in% paste(top$wallet, top$symbol)]) >= 0.99 * s0, sprintf("%d pairs", nrow(top)), hard = FALSE)

# ---- checkpoints for the on-chain reconciliation: month-end blocks; all history in the extract, one copy per key and with copies restored
stamp("checkpoints")
dbExecute(con, "CREATE OR REPLACE TEMP TABLE cp AS SELECT strftime(ts, '%Y-%m') AS ym, MAX(block_num) AS block_num FROM ev GROUP BY 1")
CK <- dbGetQuery(con, "
  WITH e AS (SELECT e.wallet, e.symbol, strftime(e.ts, '%Y-%m') AS ym, SUM(e.dir * e.amount) AS net0, COUNT(*) AS legs FROM ev e JOIN toppairs t ON e.wallet = t.wallet AND e.symbol = t.symbol GROUP BY 1, 2, 3),
       a AS (SELECT x.wallet, x.symbol, strftime(x.ts, '%Y-%m') AS ym, SUM(x.dir * x.amount) AS add1 FROM extra x JOIN toppairs t ON x.wallet = t.wallet AND x.symbol = t.symbol GROUP BY 1, 2, 3),
       g AS (SELECT t.wallet, t.symbol, c.ym, c.block_num FROM toppairs t CROSS JOIN cp c),
       j AS (SELECT g.*, COALESCE(e.net0, 0) AS net0, COALESCE(a.add1, 0) AS add1, COALESCE(e.legs, 0) AS legs FROM g LEFT JOIN e USING (wallet, symbol, ym) LEFT JOIN a USING (wallet, symbol, ym))
  SELECT wallet, symbol, ym, block_num, legs, SUM(net0) OVER w AS cum0, SUM(net0 + add1) OVER w AS cum1 FROM j WINDOW w AS (PARTITION BY wallet, symbol ORDER BY ym ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) ORDER BY wallet, symbol, ym")
CK$block_num <- as.numeric(CK$block_num); CK$legs <- as.numeric(CK$legs)
write_csv_doc(CK, file.path(OUT, "t04_checkpoints.csv"), c("t04: reconstructed balance at month-end blocks for the audited pairs, all history in the extract. cum0: one copy per key. cum1: genuine-repeat candidates restored. In token units at par. To compare with balanceOf at block_num"))
# ---- first event per audited pair, and the receipt sample
FE <- dbGetQuery(con, "SELECT e.wallet, e.symbol, MIN(e.ts) AS first_ts, MIN(e.block_num) AS first_block, COUNT(*) AS legs FROM ev e JOIN toppairs t ON e.wallet = t.wallet AND e.symbol = t.symbol GROUP BY 1, 2"); FE$first_ts <- format(FE$first_ts, "%Y-%m-%d %H:%M:%S")
write_csv_doc(FE, file.path(OUT, "t04_pair_first_events.csv"), "t04: the first event of each audited pair in the extract")
dbExecute(con, "SELECT setseed(0.20261106)")
RS <- dbGetQuery(con, "
  WITH x AS (SELECT DISTINCT ON (tx, symbol, f, t_addr, raw_value) tx, block_num, symbol, token_address, f, t_addr, raw_value, amount, m, p, c_from, c_to, g_int FROM mk WHERE (f, symbol) IN (SELECT wallet, symbol FROM toppairs) OR (t_addr, symbol) IN (SELECT wallet, symbol FROM toppairs)),
       r AS (SELECT *, CASE WHEN m > p AND m % p = 0 THEN 'above_prediction' WHEN m = p THEN 'explained_by_joins' ELSE 'other' END AS stratum, hash(tx, symbol, f, t_addr, raw_value, 20261106) AS draw FROM x),
       v AS (SELECT *, ROW_NUMBER() OVER (PARTITION BY stratum ORDER BY draw) AS rk, ROW_NUMBER() OVER (PARTITION BY stratum ORDER BY amount DESC) AS rk_usd FROM r)
  SELECT tx, block_num, symbol, token_address, f AS erc20_from, t_addr AS erc20_to, raw_value, amount, m, p, c_from, c_to, g_int, stratum, rk, rk_usd FROM v WHERE rk <= 300 OR rk_usd <= 100 ORDER BY stratum, rk")
RS$block_num <- as.numeric(RS$block_num)
write_csv_doc(RS, file.path(OUT, "t04_receipt_sample.csv"), c("t04: merged keys of the audited pairs to check against receipts: a seeded random 300 per stratum (rk <= 300) plus the 100 largest by dollars (rk_usd <= 100). raw_value is the on-chain integer",
  "stratum: above_prediction (m > t c c, the genuine-repeat candidates), explained_by_joins (m = t c c, expected single logs), other"))
strata <- dbGetQuery(con, "SELECT CASE WHEN m > p AND m % p = 0 THEN 'above_prediction' WHEN m = p THEN 'explained_by_joins' ELSE 'other' END AS stratum, COUNT(*) AS keys, SUM(amount) AS usd_one_copy, SUM((g_int - 1) * amount) AS usd_extra FROM mk WHERE (f, symbol) IN (SELECT wallet, symbol FROM toppairs) OR (t_addr, symbol) IN (SELECT wallet, symbol FROM toppairs) GROUP BY 1")
write_csv_doc(strata, file.path(OUT, "t04_receipt_strata.csv"), "t04: population sizes of the receipt-sample strata, audited pairs' merged keys")
flush_report(R); cat("T04_GFACTOR_COMPLETE\n")
