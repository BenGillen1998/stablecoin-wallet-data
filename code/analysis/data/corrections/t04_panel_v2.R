#!/usr/bin/env Rscript
# t04_panel_v2.R -- the corrected weekly panel, version 2, for the corrected bootstraps (Ben, 2026-11-07). Restores, at roster sides:
#   stablecoin copies above the join prediction (T4), legs at TUSD's and sUSD's second contract address, and WETH copies above the prediction (Ether streams include WETH).
# Every derived column is recomputed with the certified make_hierarchy() (hier_lib.R, 57ba8271) on the corrected streams, floor 0 as the dd build, and the certified balance rule
# (balanced iff M <= eps at $0 or at $1 on the P3 cells, or on the streams) is reapplied with the copies added to the cells. Rows are the certified panel's: a wallet-week outside a
# wallet's observation periods has no row and is reported, not added.
#   env: PANEL GFIX_PANEL CELLS EXTRAS LEGACY_LEGS DEDUP_DIR STAGE_DIR OUT_DIR [EPS]
suppressMessages({ library(DBI); library(duckdb) }); source("rt_lib.R"); source("hier_lib.R")
OUT <- env_req("OUT_DIR"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE); EPS <- as.numeric(Sys.getenv("EPS", "1e-6")); q <- function(s) gsub("'", "''", s)
R <- new_report(file.path(OUT, "t04_panel_v2_report.txt"), "t04_panel_v2.R -- the corrected weekly panel, version 2")
manifest(R, list(panel = env_req("PANEL"), cells = env_req("CELLS"), extras = env_req("EXTRAS"), legacy = env_req("LEGACY_LEGS"), hier_lib = "hier_lib.R", script = "t04_panel_v2.R"))
gate(R, "hier_lib.R is the certified copy", identical(md5("hier_lib.R"), "57ba827158bd7e589a926c8e97de7dd1"))
H <- readRDS(env_req("PANEL")); k <- function(a, w) paste(tolower(a), format(as.Date(w))); kh <- k(H$base, H$week)
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE); dbExecute(con, "PRAGMA memory_limit='40GB';")
bc <- dbGetQuery(con, sprintf("SELECT lower(CAST(address AS VARCHAR)) AS address, CAST(week AS DATE) AS week,
  SUM(CASE WHEN stream = 'sc_in' THEN CAST(v_ge_0 AS DOUBLE) ELSE 0 END) AS in0, SUM(CASE WHEN stream = 'sc_out' THEN CAST(v_ge_0 AS DOUBLE) ELSE 0 END) AS out0,
  SUM(CASE WHEN stream = 'sc_in' THEN CAST(v_ge_1 AS DOUBLE) ELSE 0 END) AS in1, SUM(CASE WHEN stream = 'sc_out' THEN CAST(v_ge_1 AS DOUBLE) ELSE 0 END) AS out1
  FROM read_csv_auto('%s', types = {'address': 'VARCHAR'}) WHERE stream IN ('sc_in', 'sc_out') GROUP BY 1, 2", q(env_req("CELLS"))))
j <- match(kh, k(bc$address, bc$week)); z0 <- function(v) { v[is.na(v)] <- 0; v }
c_in0 <- z0(bc$in0[j]); c_out0 <- z0(bc$out0[j]); c_in1 <- z0(bc$in1[j]); c_out1 <- z0(bc$out1[j])
# the certified streams in their build units: Ether in ETH, stablecoins in dollars at the panel floor
px <- H$price; e_in <- ifelse(px > 0, H$eth_in_usd / px, 0); e_out <- ifelse(px > 0, H$eth_out_usd / px, 0); s_in <- H$sc_in_usd; s_out <- H$sc_out_usd
build <- function(e_in, e_out, s_in, s_out, c_in0, c_out0, c_in1, c_out1) {
  U <- make_hierarchy(e_in, e_out, s_in, s_out, px, eps = EPS, floor_usd = 0); U <- as.data.frame(U)
  U$M_S_raw <- U$M_S; hs <- U$H_S == 1L; bal_stream <- hs & !is.na(U$M_S) & U$M_S <= EPS
  A0 <- c_in0 + c_out0; A1 <- c_in1 + c_out1; M0 <- ifelse(A0 > 0, abs(c_in0 - c_out0) / A0, NA_real_); M1 <- ifelse(A1 > 0, abs(c_in1 - c_out1) / A1, NA_real_)
  b0 <- hs & !is.na(M0) & M0 <= EPS; b1 <- hs & A1 > 0 & !is.na(M1) & M1 <= EPS; bal <- bal_stream | b0 | b1
  U$M_S[bal] <- 0; U$D_S[bal] <- NA_integer_; U$balanced_S <- as.integer(bal); U }
COLS <- c("eth_in_usd", "eth_out_usd", "sc_in_usd", "sc_out_usd", "A_E", "A_E_eth", "A_S", "H_E", "H_S", "Z", "B", "C", "I_E", "I_S", "M_E", "M_S", "D_E", "D_S", "M_S_raw", "balanced_S")
cmp <- function(U, V) vapply(COLS, function(c) { a <- U[[c]]; b <- V[[c]]; if (!identical(is.na(a), is.na(b))) return(Inf); w <- !is.na(a); if (!any(w)) return(0); max(abs(as.numeric(a[w]) - as.numeric(b[w])) / pmax(1, abs(as.numeric(b[w])))) }, 0)
U0 <- build(e_in, e_out, s_in, s_out, c_in0, c_out0, c_in1, c_out1)
g0 <- cmp(U0, H); gate(R, "with nothing restored, the rebuild reproduces every derived column of the certified panel", all(g0 < 1e-9), paste(sprintf("%s %.1g", names(g0)[g0 > 0], g0[g0 > 0]), collapse = "; "))
# ---- the restored legs by wallet-week
X <- dbGetQuery(con, sprintf("SELECT wallet, CAST(date_trunc('week', ts) AS DATE) AS week, SUM(amount) FILTER (WHERE dir = 1) AS xi0, SUM(amount) FILTER (WHERE dir = -1) AS xo0, SUM(amount) FILTER (WHERE dir = 1 AND one >= 1) AS xi1, SUM(amount) FILTER (WHERE dir = -1 AND one >= 1) AS xo1 FROM read_parquet(['%s', '%s'], union_by_name = true) WHERE ts >= TIMESTAMP '2020-01-06' AND ts < TIMESTAMP '2025-01-01' GROUP BY 1, 2", q(env_req("EXTRAS")), q(env_req("LEGACY_LEGS"))))
# WETH copies above the prediction, per key, from the same factor table, each copy valued at the panel's weekly price and kept if one copy reaches $1 (the panel's leg floor)
dbExecute(con, sprintf("PRAGMA temp_directory='%s';", file.path(env_req("STAGE_DIR"), "duck_v2"))); duckdb_register(con, "roster", data.frame(wallet = unique(tolower(H$base))))
pw <- unique(data.frame(week = as.Date(H$week), px = as.numeric(H$price))); gate(R, "the panel carries one price per week", !anyDuplicated(pw$week), sprintf("%d weeks", nrow(pw)))
duckdb_register(con, "px", pw)   # the panel's own weekly price, the one its Ether streams were valued at
CG <- sprintf("read_parquet('%s')", q(file.path(env_req("STAGE_DIR"), "cfac", "b*.parquet"))); SRC <- sprintf("read_parquet('%s', hive_partitioning = false)", q(file.path(env_req("DEDUP_DIR"), "ym=*", "part.parquet")))
W <- dbGetQuery(con, sprintf("WITH e AS (SELECT CAST(date_trunc('week', CAST(e.block_timestamp AS TIMESTAMP)) AS DATE) AS week, lower(e.erc20_from) AS f, lower(e.erc20_to) AS t, TRY_CAST(e.raw_value AS DOUBLE) / 1e18 AS eth, e.multiplicity AS m, hash(e.erc20_from) AS fh, hash(e.erc20_to) AS th
    FROM %s e WHERE e.token_address = '0xc02aaa39b223fe8d0a0e5c4f27ead9083c756cc2' AND e.multiplicity > 1 AND e.block_timestamp >= TIMESTAMP '2020-01-06' AND e.block_timestamp < TIMESTAMP '2025-01-01' AND COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0 AND lower(e.erc20_from) <> lower(e.erc20_to)
      AND (lower(e.erc20_from) IN (SELECT wallet FROM roster) OR lower(e.erc20_to) IN (SELECT wallet FROM roster))),
  x AS (SELECT e.*, (e.m // (cf.c * ct.c) - 1) AS extra_n, p.px FROM e JOIN %s cf ON cf.a = e.fh JOIN %s ct ON ct.a = e.th LEFT JOIN px p ON p.week = e.week WHERE e.m > cf.c * ct.c AND e.m %% (cf.c * ct.c) = 0)
  SELECT t AS wallet, week, 1 AS dir, SUM(extra_n * eth) AS eth_extra, SUM(extra_n * eth) FILTER (WHERE eth * px >= 1) AS eth_extra1, COUNT(*) AS keys, COUNT(*) FILTER (WHERE px IS NULL) AS no_price FROM x WHERE t IN (SELECT wallet FROM roster) GROUP BY 1, 2
  UNION ALL SELECT f, week, -1, SUM(extra_n * eth), SUM(extra_n * eth) FILTER (WHERE eth * px >= 1), COUNT(*), COUNT(*) FILTER (WHERE px IS NULL) FROM x WHERE f IN (SELECT wallet FROM roster) GROUP BY 1, 2", SRC, CG, CG))
W$keys <- as.numeric(W$keys); W$no_price <- as.numeric(W$no_price); W$eth_extra1[is.na(W$eth_extra1)] <- 0
out <- W$no_price > 0; gate(R, "WETH keys without a panel week fall after the panel's last week", all(as.Date(W$week[out]) > max(as.Date(H$week))), sprintf("%d keys in %d wallet-weeks, weeks %s", sum(W$no_price), sum(out), paste(unique(format(as.Date(W$week[out]))), collapse = ",")))
W <- W[!out, ]
say(R, "WETH copies above the prediction: %d keys, %.4e ETH in, %.4e ETH out; at the $1 leg floor %.4e in, %.4e out", sum(W$keys), sum(W$eth_extra[W$dir == 1]), sum(W$eth_extra[W$dir == -1]), sum(W$eth_extra1[W$dir == 1]), sum(W$eth_extra1[W$dir == -1]))
write_csv_doc(W, file.path(OUT, "t04_weth_restored_by_wallet_week.csv"), "t04 version 2: WETH copies restored, by roster wallet-week and direction, ETH units; eth_extra1 keeps copies whose one-copy value is at least $1 at the panel's weekly price")
kx <- k(X$wallet, X$week); kw <- k(W$wallet, W$week); mx <- match(kh, kx)
xi0 <- z0(X$xi0[mx]); xo0 <- z0(X$xo0[mx]); xi1 <- z0(X$xi1[mx]); xo1 <- z0(X$xo1[mx])
win <- tapply(W$eth_extra1[W$dir == 1], kw[W$dir == 1], sum); wout <- tapply(W$eth_extra1[W$dir == -1], kw[W$dir == -1], sum)
we_in <- z0(as.numeric(win[kh])); we_out <- z0(as.numeric(wout[kh]))
lost_s <- setdiff(unique(kx), kh); lost_w <- setdiff(unique(kw), kh)
say(R, "restored stablecoin and second-address wallet-weeks with no panel row (outside every observation period): %d, $%.4e at $0", length(lost_s), sum(X$xi0[kx %in% lost_s], X$xo0[kx %in% lost_s], na.rm = TRUE))
say(R, "restored WETH wallet-weeks with no panel row: %d, %.4e ETH", length(lost_w), sum(W$eth_extra[kw %in% lost_w]))
U1 <- build(e_in + we_in, e_out + we_out, s_in + xi1, s_out + xo1, c_in0 + xi0, c_out0 + xo0, c_in1 + xi1, c_out1 + xo1)
U1$eth_in_usd <- (e_in + we_in) * px; U1$eth_out_usd <- (e_out + we_out) * px; U1$sc_in_usd <- s_in + xi1; U1$sc_out_usd <- s_out + xo1
# the stablecoin side must agree with version 1 wherever version 1 is defined
G1 <- readRDS(env_req("GFIX_PANEL")); a1 <- H$H_S == 1L
gate(R, "on the certified stablecoin-active weeks, version 2's stablecoin I and F equal version 1's", max(abs(U1$M_S[a1] - G1$M_S[a1])) < 1e-9 && max(abs(U1$A_S[a1] - G1$A_S[a1]) / pmax(G1$A_S[a1], 1)) < 1e-9, sprintf("I %.2g, F %.2g", max(abs(U1$M_S[a1] - G1$M_S[a1])), max(abs(U1$A_S[a1] - G1$A_S[a1]) / pmax(G1$A_S[a1], 1))))
say(R, ""); say(R, "=== what version 2 changes ===")
for (c in COLS) { a <- H[[c]]; b <- U1[[c]]; d <- xor(is.na(a), is.na(b)) | (!is.na(a) & !is.na(b) & abs(as.numeric(a) - as.numeric(b)) > 1e-12 * pmax(1, abs(as.numeric(a)))); say(R, "  %-12s rows changed %6d", c, sum(d)) }
say(R, "  H_S 0 -> 1: %d | H_E 0 -> 1: %d | Z 0 -> 1: %d | B changed: %d | C changed: %d", sum(H$H_S == 0L & U1$H_S == 1L), sum(H$H_E == 0L & U1$H_E == 1L), sum(H$Z == 0L & U1$Z == 1L), sum(!identical(H$B, U1$B) & (xor(is.na(H$B), is.na(U1$B)) | (!is.na(H$B) & !is.na(U1$B) & H$B != U1$B))), sum(xor(is.na(H$C), is.na(U1$C)) | (!is.na(H$C) & !is.na(U1$C) & H$C != U1$C)))
say(R, "  stablecoin-active weeks %d -> %d | Ether-active %d -> %d | A_E total $%.6e -> $%.6e (%+.4f%%) | A_S total $%.6e -> $%.6e", sum(H$H_S), sum(U1$H_S), sum(H$H_E), sum(U1$H_E), sum(H$A_E[H$H_E == 1L]), sum(U1$A_E[U1$H_E == 1L]), 100 * (sum(U1$A_E[U1$H_E == 1L]) / sum(H$A_E[H$H_E == 1L]) - 1), sum(H$A_S[H$H_S == 1L]), sum(U1$A_S[U1$H_S == 1L]))
hs1 <- U1$H_S == 1L; say(R, "  stablecoin near-balance %.6f -> %.6f | I = 0 %.6f -> %.6f", mean(H$M_S[H$H_S == 1L] < 0.1), mean(U1$M_S[hs1] < 0.1), mean(H$M_S[H$H_S == 1L] == 0), mean(U1$M_S[hs1] == 0))
P <- H; for (c in COLS) P[[c]] <- U1[[c]]; for (a in c("eps", "floor_usd", "balance_rule", "balance_cells_md5")) attr(P, a) <- attr(H, a)
attr(P, "correction") <- "t04 version 2: stablecoin and WETH copies above the export-join prediction restored, TUSD and sUSD second-address legs added; reviewer task 4, 2026-11-07"
pf <- file.path(OUT, "hier_panel.rds"); if (file.exists(pf)) stop("refusing to overwrite ", pf); saveRDS(P, pf); say(R, "corrected panel version 2: %s md5 %s", pf, md5(pf))
flush_report(R); cat("PANEL_V2_COMPLETE\n")
