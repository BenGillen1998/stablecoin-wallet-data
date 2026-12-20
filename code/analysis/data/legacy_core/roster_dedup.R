#!/usr/bin/env Rscript
# ============================================================
# roster_dedup.R -- THE ROSTERS UNDER THE DEDUPLICATED RANKING (Ben, 2026-10-06: deduplicate the traces and
# re-rank).
#
# P1's metric (p1_final_roster.R: trace rows with value > 0, call type not delegatecall, in [2020-01-01,
# 2025-01-01), counted once for the sender and once for the receiver; floored = value >= $1 at the weekly
# price) counted on the DEDUPLICATED traces, for the probe's addresses (trace_dup_rank_probe.R: the top 30,000
# of both P1 rankings; its raw counts reproduced wallet_activity_final.parquet address by address, and
# trace_dd_extract.R's gate proved its deduplicated counts are the copy's). Rankings: metric DESC, then
# address -- P1's tie-break, byte order as DuckDB sorts -- with the sentinels excluded (none is in the probe).
#
# THE CERTIFICATE, recomputed here from the full population rather than copied from the probe's report: a
# deduplicated count never exceeds its raw count, so if the deduplicated count at a cutoff exceeds the largest
# RAW count of every address outside the probe set, no outside address can reach the cutoff, and the probe's
# ranking down to the cutoff IS the full population's. Strictly greater: a tie at the cutoff would be broken by
# address. Not certified = stop.
#
#   PROBE_CSV RANK_PARQUET ROSTER_RDS ROSTER_UNF_RDS BAND_CSV BAND_NODC_CSV OUT_DIR_RO [TRACE_DD_REPORT]
#   [ROSTER_N=1000 BAND_HI=10000 DUCK_*] Rscript roster_dedup.R
#
# Out (OUT_DIR_RO, refused unless empty):
#   wallet_activity_dedup.parquet  the probe addresses; tx_total_nodc, tx_total_nodc_floor, wei_total_nodc_floor
#                                  DEDUPLICATED -- named as P1 names them, so rerank_panel_build.R ranks on them
#                                  with its usual RANK_METRIC -- and raw_* beside them
#   p1_roster_dedup.rds / .csv     the final roster: top ROSTER_N floored (rds: wallet, address, metric, rank)
#   rerank_dedup_basic_info.rds    the unfloored top ROSTER_N, the R5/R6 roster (same columns)
#   tail_band_floor_dedup.csv/.rds ranks ROSTER_N+1..BAND_HI floored (csv: wallet, rank, metric; rds as the rosters)
#   tail_band_nodc_dedup.csv/.rds  ranks ROSTER_N+1..BAND_HI unfloored
#   roster_dedup_moves.csv         every address that enters or leaves any of the four sets, with both ranks
#   roster_dedup_report.txt
# ============================================================
suppressMessages({ library(DBI); library(duckdb) })
e <- function(k) { v <- Sys.getenv(k); if (!nzchar(v)) stop(k, " is not set"); v }
`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
q <- function(s) gsub("'", "''", s)
md5 <- function(f) unname(tools::md5sum(f))
f0 <- function(x) formatC(as.numeric(x), format = "f", digits = 0, big.mark = ",")
OUT <- sub("/+$", "", e("OUT_DIR_RO"))
if (dir.exists(OUT) && length(list.files(OUT, all.files = TRUE, no.. = TRUE))) stop("REFUSING: ", OUT, " already holds files")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
RN <- as.integer(Sys.getenv("ROSTER_N") %||% "1000"); BH <- as.integer(Sys.getenv("BAND_HI") %||% "10000")
L <- character(0); say <- function(fmt, ...) { s <- sprintf(fmt, ...); cat(s, "\n"); L <<- c(L, s) }
fail <- function(fmt, ...) { say(paste("REFUSED:", fmt), ...); writeLines(L, file.path(OUT, "roster_dedup_report.txt"))
  for (f in setdiff(list.files(OUT, full.names = TRUE), file.path(OUT, "roster_dedup_report.txt"))) unlink(f); quit(save = "no", status = 1) }
say("roster_dedup.R | %s | slurm job %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), Sys.getenv("SLURM_JOB_ID", "n/a"))
if (file.exists("roster_dedup.R")) say("script : roster_dedup.R md5 %s", md5("roster_dedup.R"))
say("(the panel md5 64b3f5ee and the balance rule \"M <= 1e-6 at $0 OR $1\" do not enter: this ranks addresses.)")
TR <- Sys.getenv("TRACE_DD_REPORT")
if (nzchar(TR)) {
  if (!file.exists(TR) || !any(grepl("^GATE PASSED", readLines(TR, warn = FALSE)))) fail("%s does not record a passed gate", TR)
  say("traces : %s records GATE PASSED (the copy's deduplicated counts are the probe's)", TR)
}
SENT <- c("0x0000000000000000000000000000000000000000", "0x000000000000000000000000000000000000dead")

# ---- the probe ---------------------------------------------------------------------------------
PC <- e("PROBE_CSV")
W <- utils::read.csv(PC, stringsAsFactors = FALSE, colClasses = c(wallet = "character"))
need <- c("wallet", "raw_unf", "dd_unf", "raw_flo", "dd_flo", "wei_raw_flo", "wei_dd_flo")
if (!all(need %in% names(W))) fail("%s lacks %s", PC, paste(setdiff(need, names(W)), collapse = ", "))
W$wallet <- tolower(W$wallet)
if (anyDuplicated(W$wallet) || any(!grepl("^0x[0-9a-f]{40}$", W$wallet))) fail("%s has a repeated or malformed address", PC)
if (any(W$wallet %in% SENT)) fail("a sentinel is in the probe set")
if (any(W$dd_unf > W$raw_unf) || any(W$dd_flo > W$raw_flo)) fail("a deduplicated count exceeds its raw count")
say("probe  : %s md5 %s | %s addresses", PC, md5(PC), f0(nrow(W)))
# P1's order: metric DESC, then address in byte order (method = "radix" sorts in the C locale, as DuckDB does)
rank_by <- function(v) { o <- order(-v, W$wallet, method = "radix"); r <- integer(nrow(W)); r[o] <- seq_len(nrow(W)); r }
W$rank_dd_flo <- rank_by(W$dd_flo); W$rank_raw_flo <- rank_by(W$raw_flo)
W$rank_dd_unf <- rank_by(W$dd_unf); W$rank_raw_unf <- rank_by(W$raw_unf)

# ---- the certificate, from the full population --------------------------------------------------------
RP <- e("RANK_PARQUET")
say("ranking: %s md5 %s (the full population, raw)", RP, md5(RP))
con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
if (nzchar(Sys.getenv("DUCK_TMP"))) dbExecute(con, sprintf("PRAGMA temp_directory='%s';", q(Sys.getenv("DUCK_TMP"))))
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
duckdb_register(con, "probe_df", data.frame(wallet = c(W$wallet, SENT), stringsAsFactors = FALSE), overwrite = TRUE)
dbExecute(con, "CREATE OR REPLACE TEMP TABLE probe AS SELECT DISTINCT wallet FROM probe_df")
outside <- function(col) dbGetQuery(con, sprintf("SELECT COALESCE(MAX(%s), 0) AS m, COUNT(*) AS n FROM read_parquet('%s')
  WHERE lower(wallet) NOT IN (SELECT wallet FROM probe)", col, q(RP)))
of <- outside("tx_total_nodc_floor"); ou <- outside("tx_total_nodc")
say("         %s addresses outside the probe; their largest raw counts: floored %s, unfloored %s", f0(of$n), f0(of$m), f0(ou$m))
# the probe's raw counts are P1's: re-check on the addresses themselves (a stale probe would fail here)
duckdb_register(con, "pw", W[, c("wallet", "raw_unf", "raw_flo")], overwrite = TRUE)
x <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n, COUNT(*) FILTER (WHERE r.tx_total_nodc <> p.raw_unf OR r.tx_total_nodc_floor <> p.raw_flo) AS bad
  FROM pw p JOIN read_parquet('%s') r ON lower(r.wallet) = p.wallet", q(RP)))
if (x$n != nrow(W) || x$bad > 0) fail("the probe's raw counts are not the ranking file's (%s matched, %s differ)", f0(x$n), f0(x$bad))
say("         the probe's raw counts equal the ranking file's for all %s addresses", f0(x$n))
cert <- function(lbl, dd, rk, cut, out) {
  v <- dd[rk == cut]; ok <- isTRUE(v > out)
  say("  %-40s deduplicated count at rank %6s: %9s | largest raw outside: %7s -> %s", lbl, f0(cut), f0(v), f0(out),
      if (ok) "CERTIFIED (exact)" else "NOT CERTIFIED"); ok }
say(""); say("=== the certificate ===")
C <- c(cert("floored, final roster", W$dd_flo, W$rank_dd_flo, RN, of$m), cert("floored, band", W$dd_flo, W$rank_dd_flo, BH, of$m),
       cert("unfloored, R5/R6 roster", W$dd_unf, W$rank_dd_unf, RN, ou$m), cert("unfloored, band", W$dd_unf, W$rank_dd_unf, BH, ou$m))
if (!all(C)) fail("a cutoff is not certified: an address outside the probe could reach it")

# ---- the sets ------------------------------------------------------------------------------------
rd <- function(f) { x <- if (grepl("[.]rds$", f, ignore.case = TRUE)) readRDS(f) else utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
  if (is.list(x) && !is.data.frame(x) && !is.null(x$data)) x <- x$data
  cn <- intersect(c("wallet", "address", "id"), names(x))[1]; unique(tolower(as.character(x[[cn]]))) }
old <- list(final = e("ROSTER_RDS"), unf = e("ROSTER_UNF_RDS"), band_f = e("BAND_CSV"), band_u = e("BAND_NODC_CSV"))
O <- lapply(old, rd)
by <- function(r, lo, hi) W$wallet[r >= lo & r <= hi][order(r[r >= lo & r <= hi])]
N <- list(final = by(W$rank_dd_flo, 1, RN), unf = by(W$rank_dd_unf, 1, RN),
          band_f = by(W$rank_dd_flo, RN + 1, BH), band_u = by(W$rank_dd_unf, RN + 1, BH))
R0 <- list(final = by(W$rank_raw_flo, 1, RN), unf = by(W$rank_raw_unf, 1, RN),
           band_f = by(W$rank_raw_flo, RN + 1, BH), band_u = by(W$rank_raw_unf, RN + 1, BH))
say(""); say("=== the adopted sets are the RAW ranking's (a check on the probe and on the files) ===")
for (k in names(O)) {
  same <- setequal(O[[k]], R0[[k]])
  say("  %-7s %s md5 %s: %s addresses, %s the raw ranking's", k, basename(old[[k]]), md5(old[[k]]), f0(length(O[[k]])),
      if (same) "SET-IDENTICAL to" else "** NOT")
  if (!same) fail("%s is not the raw ranking's set (%d only in the file, %d only in the ranking)", basename(old[[k]]),
                  length(setdiff(O[[k]], R0[[k]])), length(setdiff(R0[[k]], O[[k]])))
}
say(""); say("=== the deduplicated sets ===")
for (k in names(N)) say("  %-7s %s addresses | kept %s | entering %s | leaving %s", k, f0(length(N[[k]])), f0(length(intersect(N[[k]], O[[k]]))),
                        f0(length(setdiff(N[[k]], O[[k]]))), f0(length(setdiff(O[[k]], N[[k]]))))
say("  union of the four deduplicated sets: %s addresses; of them in none of the adopted sets: %s",
    f0(length(unique(unlist(N)))), f0(length(setdiff(unique(unlist(N)), unique(unlist(O))))))

# ---- write ----------------------------------------------------------------------------------------
AP <- data.frame(wallet = W$wallet, tx_total_nodc = W$dd_unf, tx_total_nodc_floor = W$dd_flo, wei_total_nodc_floor = W$wei_dd_flo,
                 raw_tx_total_nodc = W$raw_unf, raw_tx_total_nodc_floor = W$raw_flo, raw_wei_total_nodc_floor = W$wei_raw_flo, stringsAsFactors = FALSE)
# the unfloored wei (trace_dd_extract.R's trace_dd_p1_wallets.csv carries it; the probe's file does not): the roles
# roster (p6_build_roles_roster.R) weights by wei_total_nodc
HAS_UNF_WEI <- all(c("wei_raw_unf", "wei_dd_unf") %in% names(W))
if (HAS_UNF_WEI) { AP$wei_total_nodc <- W$wei_dd_unf; AP$raw_wei_total_nodc <- W$wei_raw_unf }
say("ranking file: %s", if (HAS_UNF_WEI) "with the unfloored wei (wei_total_nodc), as the roles roster needs" else
    "WITHOUT the unfloored wei -- the input has none, so p6_build_roles_roster.R cannot read this file")
duckdb_register(con, "ap", AP, overwrite = TRUE)
dbExecute(con, sprintf("COPY (SELECT wallet, CAST(tx_total_nodc AS BIGINT) AS tx_total_nodc, CAST(tx_total_nodc_floor AS BIGINT) AS tx_total_nodc_floor,
  wei_total_nodc_floor, %s CAST(raw_tx_total_nodc AS BIGINT) AS raw_tx_total_nodc, CAST(raw_tx_total_nodc_floor AS BIGINT) AS raw_tx_total_nodc_floor,
  raw_wei_total_nodc_floor %s FROM ap ORDER BY tx_total_nodc_floor DESC, wallet) TO '%s' (FORMAT PARQUET)",
  if (HAS_UNF_WEI) "wei_total_nodc," else "", if (HAS_UNF_WEI) ", raw_wei_total_nodc" else "", q(file.path(OUT, "wallet_activity_dedup.parquet"))))
# the panel builder ranks this file itself; prove its query returns these sets before anyone relies on it
chk_q <- function(col, n, off) dbGetQuery(con, sprintf("SELECT lower(wallet) AS w FROM read_parquet('%s') WHERE %s IS NOT NULL
  ORDER BY %s DESC, lower(wallet) LIMIT %d OFFSET %d", q(file.path(OUT, "wallet_activity_dedup.parquet")), col, col, n, off))$w
if (!identical(chk_q("tx_total_nodc_floor", RN, 0), N$final) || !identical(chk_q("tx_total_nodc", RN, 0), N$unf) ||
    !identical(chk_q("tx_total_nodc_floor", BH - RN, RN), N$band_f) || !identical(chk_q("tx_total_nodc", BH - RN, RN), N$band_u))
  fail("rerank_panel_build.R's own ranking query on wallet_activity_dedup.parquet does not return these sets in this order")
say(""); say("  rerank_panel_build.R's ranking query on wallet_activity_dedup.parquet returns the four sets, in order")
ro <- function(set, metric_rank, metric) { i <- match(set, W$wallet)
  data.frame(wallet = set, address = set, metric = metric[i], rank = metric_rank[i], stringsAsFactors = FALSE) }
fr <- ro(N$final, W$rank_dd_flo, W$dd_flo); saveRDS(fr, file.path(OUT, "p1_roster_dedup.rds"))
utils::write.csv(fr[, c("rank", "address", "metric")], file.path(OUT, "p1_roster_dedup.csv"), row.names = FALSE)
saveRDS(ro(N$unf, W$rank_dd_unf, W$dd_unf), file.path(OUT, "rerank_dedup_basic_info.rds"))
b <- ro(N$band_f, W$rank_dd_flo, W$dd_flo); utils::write.csv(b[, c("wallet", "rank", "metric")], file.path(OUT, "tail_band_floor_dedup.csv"), row.names = FALSE)
saveRDS(b, file.path(OUT, "tail_band_floor_dedup.rds"))    # the rds twin: flow_decomposition.R and the roles roster read rds
b <- ro(N$band_u, W$rank_dd_unf, W$dd_unf); utils::write.csv(b[, c("wallet", "rank", "metric")], file.path(OUT, "tail_band_nodc_dedup.csv"), row.names = FALSE)
saveRDS(b, file.path(OUT, "tail_band_nodc_dedup.rds"))
mv <- unique(unlist(lapply(names(N), function(k) c(setdiff(N[[k]], O[[k]]), setdiff(O[[k]], N[[k]])))))
M <- W[W$wallet %in% mv, c("wallet", "raw_flo", "dd_flo", "rank_raw_flo", "rank_dd_flo", "raw_unf", "dd_unf", "rank_raw_unf", "rank_dd_unf")]
for (k in names(N)) { M[[paste0("old_", k)]] <- M$wallet %in% O[[k]]; M[[paste0("new_", k)]] <- M$wallet %in% N[[k]] }
M$dup_share_flo <- 1 - M$dd_flo / pmax(M$raw_flo, 1)
utils::write.csv(M[order(M$rank_dd_flo), ], file.path(OUT, "roster_dedup_moves.csv"), row.names = FALSE)
say(""); say("=== the final roster's moves (floored, ranks 1-%s) ===", f0(RN))
for (k in c("entering", "leaving")) {
  s <- if (k == "entering") setdiff(N$final, O$final) else setdiff(O$final, N$final)
  m <- W[match(s, W$wallet), ]
  say("  %s %d: raw rank %s-%s -> deduplicated rank %s-%s | share of legs that were copies: median %.1f%%, max %.1f%%", k, length(s),
      f0(min(m$rank_raw_flo)), f0(max(m$rank_raw_flo)), f0(min(m$rank_dd_flo)), f0(max(m$rank_dd_flo)),
      100 * stats::median(1 - m$dd_flo / m$raw_flo), 100 * max(1 - m$dd_flo / m$raw_flo))
}
say(""); say("=== provenance ===")
for (f in sort(list.files(OUT, full.names = TRUE))) if (!grepl("roster_dedup_report", f)) say("  %-32s %s", basename(f), md5(f))
writeLines(L, file.path(OUT, "roster_dedup_report.txt"))
