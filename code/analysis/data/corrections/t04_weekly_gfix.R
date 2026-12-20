#!/usr/bin/env Rscript
# t04_weekly_gfix.R -- reviewer task 4: what restoring the collapsed repeats does to the weekly panel. Rebuilds in and out at the $0 and $1 floors from the certified P3 cells, gates that against the certified panel with nothing
# restored, adds the extra copies (self-transfers on both sides, as the panel counts them), reapplies the certified balance rule and writes a corrected panel copy. Ether flows are untouched; WETH repeats are not assessed here.
#   env: PANEL CELLS DEDUP_DIR EXTRAS SCRATCH_DIR OUT_DIR
suppressMessages({ library(DBI); library(duckdb) }); source("rt_lib.R")
OUT <- env_req("OUT_DIR"); STG <- env_req("SCRATCH_DIR"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R <- new_report(file.path(OUT, "t04_weekly_gfix_report.txt"), "t04_weekly_gfix.R -- the weekly panel with collapsed repeats restored"); EPS <- 1e-6; q <- function(s) gsub("'", "''", s)
manifest(R, list(panel = env_req("PANEL"), cells = env_req("CELLS"), extras = env_req("EXTRAS"), script = "t04_weekly_gfix.R"))
H <- readRDS(env_req("PANEL")); con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE); dbExecute(con, sprintf("PRAGMA temp_directory='%s';", file.path(STG, "duck"))); dbExecute(con, "PRAGMA memory_limit='40GB';")
bc <- dbGetQuery(con, sprintf("SELECT lower(CAST(address AS VARCHAR)) AS address, CAST(week AS DATE) AS week,
  SUM(CASE WHEN stream = 'sc_in' THEN CAST(v_ge_0 AS DOUBLE) ELSE 0 END) AS in0, SUM(CASE WHEN stream = 'sc_out' THEN CAST(v_ge_0 AS DOUBLE) ELSE 0 END) AS out0,
  SUM(CASE WHEN stream = 'sc_in' THEN CAST(v_ge_1 AS DOUBLE) ELSE 0 END) AS in1, SUM(CASE WHEN stream = 'sc_out' THEN CAST(v_ge_1 AS DOUBLE) ELSE 0 END) AS out1
  FROM read_csv_auto('%s', types = {'address': 'VARCHAR'}) WHERE stream IN ('sc_in', 'sc_out') GROUP BY 1, 2", q(env_req("CELLS"))))
k <- function(a, w) paste(tolower(a), format(as.Date(w))); j <- match(k(H$base, H$week), k(bc$address, bc$week)); hs <- H$H_S == 1L
stopifnot(!anyNA(j[hs]))
rule <- function(i0, o0, i1, o1) { A0 <- i0 + o0; A1 <- i1 + o1; M0 <- ifelse(A0 > 0, abs(i0 - o0) / A0, NA_real_); M1 <- ifelse(A1 > 0, abs(i1 - o1) / A1, NA_real_); bal <- (!is.na(M0) & M0 <= EPS) | (!is.na(M1) & M1 <= EPS); list(A = A1, I = ifelse(bal, 0, M1), M1 = M1, bal = bal) }
b <- rule(bc$in0[j], bc$out0[j], bc$in1[j], bc$out1[j])
gate(R, "with nothing restored the rule reproduces the panel's I and F on all 49,617 active weeks", sum(hs) == 49617L && max(abs(b$I[hs] - H$M_S[hs])) < 1e-9 && max(abs(b$A[hs] - H$A_S[hs]) / pmax(H$A_S[hs], 1)) < 1e-9 && all(b$bal[hs] == (H$balanced_S[hs] == 1L)), sprintf("largest I gap %.2g, F relative gap %.2g, balance disagreements %d", max(abs(b$I[hs] - H$M_S[hs])), max(abs(b$A[hs] - H$A_S[hs]) / pmax(H$A_S[hs], 1)), sum(b$bal[hs] != (H$balanced_S[hs] == 1L))))
# extra copies by wallet-week at both floors. The factor table is the stage t04_gfactor.R left
ext <- dbGetQuery(con, sprintf("SELECT wallet AS address, CAST(date_trunc('week', ts) AS DATE) AS week, SUM(amount) FILTER (WHERE dir = 1) AS xi0, SUM(amount) FILTER (WHERE dir = -1) AS xo0,
  SUM(amount) FILTER (WHERE dir = 1 AND one >= 1) AS xi1, SUM(amount) FILTER (WHERE dir = -1 AND one >= 1) AS xo1, COUNT(*) AS keys FROM read_parquet(['%s', '%s'], union_by_name = true) WHERE ts >= TIMESTAMP '2020-01-06' GROUP BY 1, 2", q(env_req("EXTRAS")), q(env_req("LEGACY_LEGS"))))
newwk <- !(k(ext$address, ext$week) %in% k(H$base[hs], H$week[hs])); say(R, "extra-leg wallet-weeks outside the active panel: %d (a week with no recorded leg at the tracked address)", sum(newwk))
# self-transfers above the prediction, both sides
dbExecute(con, "CREATE TEMP TABLE coins AS SELECT * FROM (VALUES ('USDC','0xa0b86991c6218b36c1d19d4a2e9eb0ce3606eb48',6),('USDT','0xdac17f958d2ee523a2206206994597c13d831ec7',6),('DAI','0x6b175474e89094c44da98b954eedeac495271d0f',18),('BUSD','0x4fabb145d64652a948d72533023f6e7a623c7c53',18),('TUSD','0x0000000000085d4780b73119b644ae5ecd22b376',18),('GUSD','0x056fd409e1d7a124bd7017459dfea2f387b6d5cd',2),('FRAX','0x853d955acef822db058eb8505911ed77f175b99e',18),('USDP','0x8e870d67f660d95d5be530380d0ec0bd388289e1',18),('sUSD','0x57ab1ec28d129707052df4df418d58a2d46d5f51',18),('crvUSD','0xf939e0a03fb07f59a73314e73794be0e57ac1b4e',18),('USDe','0x4c9edd5852cd905f086c759e8383e09bff1e68b3',18),('LUSD','0x5f98805a4e8be255a32880fdec7f6728c6568ba0',18),('PYUSD','0x6c3ea9036406852006290770bedfcaba0e23a0e8',6),('MIM','0x99d8a9c45b2eca8864373a26d1459e3dff1e17f3',18),('DOLA','0x865377367054516e17014ccded1e7d814edc9ce4',18),('GHO','0x40d16fc0246ad3160ccc09b8d0d3a2cd28ae6c2f',18),('alUSD','0xbc6da0fe9ad5f3b0d58160288917aa56653660e9',18),('USDD','0x0c10bf8fcb7bf5412187a595ab97a3609160b5c6',18),('FDUSD','0xc5f0f7b66764f6ec8c8dff7ba683102295e16409',18)) AS t(symbol, token_address, decimals)")
duckdb_register(con, "roster", data.frame(wallet = unique(tolower(H$base))))
CG <- sprintf("read_parquet('%s')", q(file.path(STG, "cfac", "b*.parquet")))
slf <- dbGetQuery(con, sprintf("WITH e AS (SELECT lower(e.erc20_from) AS wallet, CAST(date_trunc('week', CAST(e.block_timestamp AS TIMESTAMP)) AS DATE) AS week, TRY_CAST(e.raw_value AS DOUBLE) / POWER(10.0, c.decimals) AS one, e.multiplicity AS m, hash(e.erc20_from) AS h
    FROM read_parquet('%s', hive_partitioning = false) e JOIN coins c ON e.token_address = c.token_address WHERE e.multiplicity > 1 AND lower(e.erc20_from) = lower(e.erc20_to) AND lower(e.erc20_from) IN (SELECT wallet FROM roster) AND e.block_timestamp >= TIMESTAMP '2020-01-06' AND e.block_timestamp < TIMESTAMP '2025-01-01' AND COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0),
  p AS (SELECT e.*, cf.c * cf.c AS p FROM e JOIN %s cf ON cf.a = e.h)
  SELECT wallet AS address, week, SUM((m // p - 1) * one) AS xs0, SUM((m // p - 1) * one) FILTER (WHERE one >= 1) AS xs1, COUNT(*) AS keys FROM p WHERE m > p AND m %% p = 0 GROUP BY 1, 2", q(file.path(env_req("DEDUP_DIR"), "ym=*", "part.parquet")), CG))
say(R, "self-transfer keys above the prediction: %d, on %d wallet-weeks, $%.0f at $0", sum(as.numeric(slf$keys)), nrow(slf), sum(slf$xs0, na.rm = TRUE))
add <- function(col, src, keyv) { v <- src[[col]][match(k(H$base, H$week), keyv)]; v <- as.numeric(v); v[is.na(v)] <- 0; v }
ke <- k(ext$address, ext$week); ks <- if (nrow(slf)) k(slf$address, slf$week) else character(0)
xi0 <- add("xi0", ext, ke); xo0 <- add("xo0", ext, ke); xi1 <- add("xi1", ext, ke); xo1 <- add("xo1", ext, ke); s0 <- if (nrow(slf)) add("xs0", slf, ks) else 0; s1 <- if (nrow(slf)) add("xs1", slf, ks) else 0
n <- rule(bc$in0[j] + xi0 + s0, bc$out0[j] + xo0 + s0, bc$in1[j] + xi1 + s1, bc$out1[j] + xo1 + s1)
ch <- hs & (xi0 + xo0 + s0 > 0); d <- H[hs, ]; I0 <- H$M_S[hs]; I1 <- n$I[hs]; F0 <- H$A_S[hs]; F1 <- n$A[hs]
stopifnot(all(is.finite(I1)), all(I1 >= 0), all(I1 <= 1))
say(R, ""); say(R, "=== consequences on the weekly panel ==="); say(R, "  active weeks touched: %d of %d (%.2f%%) | F restored at the $1 floor $%.6e of $%.6e (%.3f%%)", sum(ch), sum(hs), 100 * mean(ch[hs]), sum(F1 - F0), sum(F0), 100 * sum(F1 - F0) / sum(F0))
stat <- function(v, by) { f <- function(x) c(near = mean(x < 0.1), I0 = mean(x == 0), I1 = mean(x == 1), mean = mean(x), median = median(x)); t(vapply(split(v, by), f, numeric(5))) }
T0 <- rbind(All = stat(I0, rep("All", length(I0))), stat(I0, as.character(d$role))); T1 <- rbind(All = stat(I1, rep("All", length(I1))), stat(I1, as.character(d$role)))
SUM <- data.frame(category = rownames(T0), T0, T1, weeks = c(length(I0), as.numeric(table(as.character(d$role))[rownames(T0)[-1]])), row.names = NULL); names(SUM) <- c("category", paste0(colnames(T0), "_certified"), paste0(colnames(T1), "_corrected"), "weeks")
moved <- abs(I1 - I0) > 1e-12   # the cells and the panel agree only to rounding, so a change means more than that
SUM$weeks_changed <- c(sum(moved), vapply(rownames(T0)[-1], function(g) sum(moved[as.character(d$role) == g]), 0L)); SUM$near_change_pp <- 100 * (SUM$near_corrected - SUM$near_certified); SUM$I0_change_pp <- 100 * (SUM$I0_corrected - SUM$I0_certified)
say(R, "  weeks whose I moves by more than 1e-12: %d | newly I = 0: %d | no longer I = 0: %d", sum(moved), sum(I0 > 0 & I1 == 0), sum(I0 == 0 & I1 > 0))
write_csv_doc(SUM, file.path(OUT, "t04_weekly_effect.csv"), c("t04: observed weekly imbalance before and after restoring the collapsed repeats, all stablecoin-active weeks and by category. near = share with I < 0.1; I0, I1 = shares at the endpoints; mean, median of I. Denominator: active weeks, unchanged",
  "Corrected values come from the certified P3 cells plus the extra copies, under the certified balance rule; g is inferred from the export-join factorisation"))
for (i in seq_len(nrow(SUM))) with(SUM[i, ], say(R, "  %-22s near %.4f -> %.4f (%+.3f pp) | I=0 %.4f -> %.4f | I=1 %.4f -> %.4f | mean %.4f -> %.4f | weeks changed %d", category, near_certified, near_corrected, near_change_pp, I0_certified, I0_corrected, I1_certified, I1_corrected, mean_certified, mean_corrected, weeks_changed))
crossed <- sum((I0 < 0.1) != (I1 < 0.1)); say(R, "  weeks crossing I = 0.1: %d (from below to above %d, above to below %d) | largest |change in I| %.3f", crossed, sum(I0 < 0.1 & I1 >= 0.1), sum(I0 >= 0.1 & I1 < 0.1), max(abs(I1 - I0)))
W <- data.frame(base = d$base, week = format(d$week), role = as.character(d$role), F_certified = F0, F_corrected = F1, I_certified = I0, I_corrected = I1)[moved | abs(F1 - F0) > 1e-9 * pmax(F0, 1), ]; W <- W[order(-abs(W$I_corrected - W$I_certified)), ]
write_csv_doc(W, file.path(OUT, "t04_weekly_changed.csv"), "t04: every active wallet-week whose F or I changes when the collapsed repeats are restored")
# the corrected panel copy: I, F, the balance flag and the signed quantities that follow from them
G <- H; G$A_S[hs] <- F1; G$M_S[hs] <- I1; G$balanced_S[hs] <- as.integer(n$bal[hs]); ii <- bc$in1[j] + xi1 + s1; oo <- bc$out1[j] + xo1 + s1; G$sc_in_usd[hs] <- ii[hs]; G$sc_out_usd[hs] <- oo[hs]; G$M_S_raw[hs] <- n$M1[hs]
G$I_S[hs] <- ifelse(F1 > 0, (ii[hs] - oo[hs]) / F1, NA_real_); G$D_S[hs] <- ifelse(I1 > EPS, as.integer(ii[hs] > oo[hs]), NA_integer_)
pf <- file.path(OUT, "hier_panel_gfix.rds"); if (file.exists(pf)) { old <- readRDS(pf); gate(R, "the corrected panel on disk agrees with this rerun", max(abs(old$M_S[hs] - G$M_S[hs])) < 1e-9 && max(abs(old$A_S[hs] - G$A_S[hs]) / pmax(G$A_S[hs], 1)) < 1e-9) } else saveRDS(G, pf)
say(R, "corrected panel md5 %s", md5(pf)); flush_report(R); cat("WEEKLY_GFIX_COMPLETE\n")
