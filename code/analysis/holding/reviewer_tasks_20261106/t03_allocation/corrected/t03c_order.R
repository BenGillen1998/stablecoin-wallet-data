#!/usr/bin/env Rscript
# t03c_order.R -- the corrected arm's order sample: the certified arm's draws, re-read on the corrected events. It draws nothing and calls no network.
#   each draw gets its unit's corrected legs, cross-tx and same-tx dollars and opening balance K; the frame's coverage of corrected dollars is computed exactly.
# Env: OUT_DIR (this arm) CERT_SAMPLE (certified order_sample dir) CERT_BLOCKS (certified block tables) SCRATCH_DIR (this arm) EVENTS CERT_EVENTS INIT DUCK_*
suppressMessages({ library(DBI); library(duckdb) })
source("rt_lib.R"); source("t03_plan.R"); source("t03_io_lib.R")
OUT <- file.path(env_req("OUT_DIR"), "order_sample"); SCR <- env_req("SCRATCH_DIR"); CS <- env_req("CERT_SAMPLE"); CB <- env_req("CERT_BLOCKS")
if (dir.exists(OUT) && length(list.files(OUT))) stop("the sample directory already holds files: ", OUT)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R <- new_report(file.path(OUT, "order_sample_report.txt"), "t03c_order.R: the certified draws on the corrected events")
for (f in c("t03c_order.R", "t03_plan.R", "t03_io_lib.R")) say(R, "script %-20s md5 %s", f, md5(f))
for (f in c("order_cross_units.csv", "order_tx_units.csv")) say(R, "draws  %-20s md5 %s", f, md5(file.path(CS, f)))
con <- open_duck(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, sprintf("CREATE VIEW ev AS SELECT * FROM read_parquet('%s') WHERE ts >= TIMESTAMP '2020-01-01'", env_req("EVENTS")))
dbExecute(con, sprintf("CREATE VIEW ev0 AS SELECT * FROM read_parquet('%s') WHERE ts >= TIMESTAMP '2020-01-01'", env_req("CERT_EVENTS")))
INI <- as.data.frame(read_stock(env_req("INIT"))); duckdb_register(con, "stock_df", INI)
dbExecute(con, sprintf("CREATE TEMP TABLE bk AS
  SELECT b.wallet, b.symbol, b.t, b.r, b.s, b.mtx, b.rrem, b.srem, b.n_tx, LEAST(b.rrem, b.srem) AS crossd,
         GREATEST(COALESCE(st.stock, 0) + COALESCE(SUM(b.r - b.s) OVER (PARTITION BY b.wallet, b.symbol ORDER BY b.t ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING), 0), 0) AS K
  FROM read_parquet('%s/blocks/chunk_*.parquet') b LEFT JOIN stock_df st ON b.wallet = st.wallet AND b.symbol = st.symbol", SCR))
dbExecute(con, sprintf("CREATE TEMP TABLE bk0 AS SELECT wallet, symbol, t, LEAST(rrem, srem) AS crossd, mtx FROM read_parquet('%s/chunk_*.parquet')", CB))
tot <- dbGetQuery(con, "SELECT SUM(crossd) AS cross_usd, SUM(mtx) AS tx_usd, COUNT(*) AS n FROM bk")
say(R, "corrected block table: %s blocks | cross-tx same-block $%.6f | same-tx $%.6f", format(tot$n, big.mark = ","), tot$cross_usd, tot$tx_usd)
# ---- the frame's coverage: corrected dollars in units the certified frame could draw -----------------------------------------------
cv <- dbGetQuery(con, "SELECT SUM(b.crossd) AS c, SUM(b.crossd) FILTER (WHERE a.crossd > 0) AS in_frame FROM bk b LEFT JOIN bk0 a ON b.wallet = a.wallet AND b.symbol = a.symbol AND b.t = a.t WHERE b.crossd > 0")
say(R, "cross-tx: the certified frame holds %.6f of the corrected cross-tx dollars ($%.6f of $%.6f)", cv$in_frame / cv$c, cv$in_frame, cv$c)
txq <- function(v) sprintf("(SELECT wallet, symbol, epoch(ts) AS t, tx_hash, SUM(CASE WHEN dir = 1 THEN amount ELSE 0 END) AS i, SUM(CASE WHEN dir = -1 THEN amount ELSE 0 END) AS o FROM %s GROUP BY 1, 2, 3, 4)", v)
dbExecute(con, sprintf("CREATE TEMP TABLE tx1 AS SELECT * FROM %s WHERE LEAST(i, o) > 0", txq("ev")))
dbExecute(con, sprintf("CREATE TEMP TABLE tx0 AS SELECT * FROM %s WHERE LEAST(i, o) > 0", txq("ev0")))
cv2 <- dbGetQuery(con, "SELECT SUM(LEAST(b.i, b.o)) AS c, SUM(LEAST(b.i, b.o)) FILTER (WHERE a.i IS NOT NULL) AS in_frame FROM tx1 b LEFT JOIN tx0 a ON b.wallet = a.wallet AND b.symbol = a.symbol AND b.tx_hash = a.tx_hash")
say(R, "same-tx: the certified frame holds %.6f of the corrected same-tx dollars ($%.6f of $%.6f)", cv2$in_frame / cv2$c, cv2$in_frame, cv2$c)
write_csv_doc(data.frame(layer = c("cross_tx", "same_tx"), corrected_usd = c(cv$c, cv2$c), in_certified_frame_usd = c(cv$in_frame, cv2$in_frame), share_in_frame = c(cv$in_frame / cv$c, cv2$in_frame / cv2$c)),
              file.path(OUT, "order_frame_coverage.csv"), c("the certified order sample's frame against the corrected events: dollars of each same-block layer, USD", "denominator of share_in_frame: the layer's corrected dollars. Dollars outside the frame could not be drawn."))
# ---- the cross-transaction draws ------------------------------------------------------------------------------------------------------
CU <- read_doc(file.path(CS, "order_cross_units.csv"), colClasses = c(wallet = "character", symbol = "character"))
keys <- unique(CU[, c("wallet", "symbol", "t")]); duckdb_register(con, "ck", keys)
B <- dbGetQuery(con, "SELECT b.wallet, b.symbol, b.t, b.r AS r_c, b.s AS s_c, b.mtx AS mtx_c, b.crossd AS crossd_c, b.K AS K_c, b.n_tx AS n_tx_c FROM bk b JOIN ck k ON b.wallet = k.wallet AND b.symbol = k.symbol AND b.t = k.t")
CC <- merge(CU, B, by = c("wallet", "symbol", "t"), all.x = TRUE); CC <- CC[order(CC$draw), ]
gate(R, "every cross-tx draw keeps its block in the corrected table", !anyNA(CC$crossd_c) && nrow(CC) == nrow(CU), sprintf("%d draws", nrow(CC)))
LG <- dbGetQuery(con, "
  SELECT e.wallet, e.symbol, epoch(e.ts) AS t, MIN(e.block_num) AS block_num, e.tx_hash,
         SUM(CASE WHEN dir = 1 THEN amount ELSE 0 END) AS i, SUM(CASE WHEN dir = -1 THEN amount ELSE 0 END) AS o
  FROM ev e JOIN ck k ON e.wallet = k.wallet AND e.symbol = k.symbol AND epoch(e.ts) = k.t GROUP BY 1, 2, 3, 5")
say(R, "cross-tx: draws whose unit's dollars moved by more than 1e-6: %d of %d", sum(abs(CC$crossd_c - CC$crossd) > 1e-6 * pmax(CC$crossd, 1)), nrow(CC))
write_csv_doc(CC, file.path(OUT, "order_cross_units.csv"), c("the certified PPS draws, with each unit's corrected dollars: *_c columns from the corrected events, plain columns certified", "units: USD; K_c = corrected balance before the block, positive part"))
write_csv_doc(LG, file.path(OUT, "order_cross_legs.csv"), c("the sampled blocks' corrected legs by transaction: i, o = the wallet's inflow and outflow of the token in that transaction", "units: USD"))
# ---- the same-transaction draws ---------------------------------------------------------------------------------------------------------
TU <- read_doc(file.path(CS, "order_tx_units.csv"), colClasses = c(wallet = "character", symbol = "character", tx_hash = "character"))
k2 <- unique(TU[, c("wallet", "symbol", "tx_hash")]); duckdb_register(con, "ck2", k2)
T1 <- dbGetQuery(con, sprintf("SELECT x.wallet, x.symbol, x.tx_hash, x.i AS i_c, x.o AS o_c FROM %s x JOIN ck2 k ON x.wallet = k.wallet AND x.symbol = k.symbol AND x.tx_hash = k.tx_hash", txq("ev")))
TC <- merge(TU, T1, by = c("wallet", "symbol", "tx_hash"), all.x = TRUE); TC <- TC[order(TC$draw), ]
gate(R, "every same-tx draw keeps its transaction in the corrected events", !anyNA(TC$i_c) && nrow(TC) == nrow(TU), sprintf("%d draws", nrow(TC)))
TC$m_c <- pmin(TC$i_c, TC$o_c)
K2 <- dbGetQuery(con, "SELECT DISTINCT b.wallet, b.symbol, b.t, b.K AS K_c, b.r AS r_c, b.s AS s_c FROM bk b JOIN (SELECT DISTINCT e.wallet, e.symbol, epoch(e.ts) AS t FROM ev e JOIN ck2 k ON e.wallet = k.wallet AND e.symbol = k.symbol AND e.tx_hash = k.tx_hash) q ON b.wallet = q.wallet AND b.symbol = q.symbol AND b.t = q.t")
TC <- merge(TC, K2, by = c("wallet", "symbol", "t"), all.x = TRUE); TC <- TC[order(TC$draw), ]
gate(R, "every same-tx draw has its block's corrected K", !anyNA(TC$K_c), "")
say(R, "same-tx: draws whose unit's dollars moved by more than 1e-6: %d of %d", sum(abs(TC$m_c - TC$m) > 1e-6 * pmax(TC$m, 1)), nrow(TC))
write_csv_doc(TC, file.path(OUT, "order_tx_units.csv"), c("the certified PPS draws, with each unit's corrected dollars: *_c columns from the corrected events, plain columns certified", "units: USD; K_c, r_c, s_c = the block's corrected opening balance (positive part), inflow, outflow"))
flush_report(R); cat("ORDER DONE\n")
