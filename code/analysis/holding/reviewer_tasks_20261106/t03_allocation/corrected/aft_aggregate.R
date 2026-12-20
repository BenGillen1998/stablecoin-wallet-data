#!/usr/bin/env Rscript
# ============================================================
# aft_aggregate.R -- TASK C (2026-09-21), stage 1: the FIFO pieces reduced to
# the sufficient statistics the holding-time AFT needs. One DuckDB pass; R never
# holds a piece.
#
#   FIFO_DIR=<collect>/sc_fifo_chunks ROLES_CSV=<roster_final/p6/wallet_roles.csv>
#   OUT_AGG=<out> [DUCK_MEM=48GB DUCK_TMP=... YBIN=0.02 CBIN=0.001 VAL_MAX=2000000]
#   Rscript aft_aggregate.R
#
# WHY SUFFICIENT STATISTICS. The 2026-09-09 attempt (dwell_aft.R) loaded every
# piece into an R data.frame and died at 192 GB. But a lognormal likelihood needs
# the exited pieces only through sum(w), sum(w y) and sum(w y^2) within each
# covariate cell (y = log hours; a cell = role x token x inflow week), so they
# are summed here EXACTLY -- nothing about an exit is approximated. Still-held
# pieces enter through the normal survivor function, which does not reduce; their
# censoring times are recorded to 0.1% (CBIN = 0.001 in log hours) and summed
# within those bins. Everything is kept PER WALLET, so the wallet bootstrap is a
# re-weighting of these rows, not a re-read of the pieces.
#
# WHICH PIECES (dwell_lib.R's rules, unchanged):
#   eligible = NOT is_initial AND class IN (matched, still_held)
#     is_initial        the synthetic opening balance; its "dwell" is where the
#                       window starts, not a holding time
#     anomalous_negative, unfunded_outflow   data gaps with no meaningful dwell
#                       (the observable-inventory conditioning; their mass is
#                       written out so the report can state it)
#   atomic   = eligible, matched, same_block TRUE -> the arrival-block exit mass
#              pi; NOT in the AFT (a zero, not a short holding time). A NULL
#              same_block is unknown and stays in the risk set.
#   fit      = eligible, not atomic, holding time > 0 -- exited (matched) or
#              right-censored at the window end (still_held, censored_sec)
#
# EMITS (all parquet unless stated):
#   agg_exit          wallet, symbol, week, W, S1, S2, n     exits, exact
#   agg_cens          wallet, symbol, week, cbin, V, n       censored, 0.1% bins
#   agg_binned        role, symbol, week, status, ybin, dollars, n
#                     every fit piece at YBIN (2%) resolution, for the Weibull and
#                     log-logistic fits, which have no sufficient statistics
#   agg_wallet_year   wallet, yr, eligible, atomic, same_tx, block_unknown,
#                     matched, still_held, anomalous, nonpos, n_*, num_<h> ...
#                     (num_<h> = matched non-initial dollars with dwell <= h,
#                     atomic included -- tab:dwell's numerator)
#   agg_accounting.csv  class x is_initial: pieces and dollars
#   val_pieces        the raw fit pieces of a hash-chosen wallet subsample, for
#                     the gate that the sufficient-statistic fit IS survreg
#   agg_manifest.txt  inputs and their md5s
# ============================================================
suppressMessages({ library(DBI); library(duckdb) })
env <- function(k, d) { v <- Sys.getenv(k); if (nzchar(v)) v else d }
FIFO  <- env("FIFO_DIR", "")
ROLES <- env("ROLES_CSV", "")
OUT   <- env("OUT_AGG", "aft_agg")
WEEK0 <- env("WEEK0", "2019-12-30")   # the collector's Monday week grid
YBIN  <- as.numeric(env("YBIN", "0.02"))
CBIN  <- as.numeric(env("CBIN", "0.001"))
VAL_MAX <- as.numeric(env("VAL_MAX", "2000000"))
if (!dir.exists(FIFO)) stop("FIFO_DIR is not a directory: '", FIFO, "'")
if (!file.exists(ROLES)) stop("ROLES_CSV not found: '", ROLES, "'")
fs <- sort(list.files(FIFO, "[.]parquet$", full.names = TRUE))
if (!length(fs)) stop("no parquet files in ", FIFO)
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
if (length(list.files(OUT, "^(agg_|val_)")))
  stop("OUT_AGG already holds agg_* files: ", OUT, " -- move them aside; nothing is overwritten")
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), m))

# the horizons every curve is drawn at, in seconds; tab:dwell's three are among them
H_SEC <- c(60, 300, 900, 1800, 3600, 7200, 10800, 21600, 43200, 86400, 172800, 259200,
           604800, 1209600, 2592000, 5184000, 7776000, 15552000, 31536000)

man <- c(sprintf("aft_aggregate.R run on %s", format(Sys.time())),
         sprintf("script   : aft_aggregate.R md5 %s", unname(tools::md5sum("aft_aggregate.R"))),
         sprintf("fifo dir : %s (%d chunk files)", FIFO, length(fs)),
         sprintf("  %s %s", unname(tools::md5sum(fs)), basename(fs)),
         sprintf("roles    : %s md5 %s", ROLES, unname(tools::md5sum(ROLES))),
         sprintf("week0 %s | YBIN %g | CBIN %g | VAL_MAX %g", WEEK0, YBIN, CBIN, VAL_MAX))

rl <- utils::read.csv(ROLES, colClasses = "character")
if (!all(c("wallet", "memo_group") %in% names(rl))) stop("ROLES_CSV needs columns wallet, memo_group")
rl <- data.frame(wallet = tolower(rl$wallet), role = rl$memo_group, stringsAsFactors = FALSE)
if (anyDuplicated(rl$wallet)) stop("ROLES_CSV lists a wallet twice")

con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("SET memory_limit='%s'", Sys.getenv("DUCK_MEM")))
if (nzchar(Sys.getenv("DUCK_TMP"))) dbExecute(con, sprintf("SET temp_directory='%s'", Sys.getenv("DUCK_TMP")))
dbExecute(con, "SET preserve_insertion_order=false")
dbWriteTable(con, "rl", rl)
q <- function(s) gsub("'", "''", s)
glob <- q(file.path(FIFO, "*.parquet"))
pq <- function(name) q(file.path(OUT, paste0(name, ".parquet")))

dbExecute(con, sprintf("CREATE VIEW p AS
  SELECT lower(wallet) AS wallet, symbol, amount, in_ts, is_initial, class, dwell_sec, censored_sec,
         same_tx, same_block
  FROM read_parquet('%s')", glob))
# every eligible piece, classified once
dbExecute(con, sprintf("CREATE VIEW f AS
  SELECT wallet, symbol, amount, class, same_tx, same_block, dwell_sec,
         CAST(floor(epoch(in_ts - TIMESTAMP '%s') / 604800) AS INTEGER) AS week,
         CAST(EXTRACT(year FROM in_ts) AS INTEGER) AS yr,
         (class = 'matched' AND same_block IS TRUE) AS atomic,
         (CASE WHEN class = 'matched' THEN dwell_sec ELSE censored_sec END) / 3600.0 AS t_h
  FROM p WHERE NOT is_initial AND class IN ('matched', 'still_held')", WEEK0))

stamp("accounting ...")
acc <- dbGetQuery(con, "SELECT class, is_initial, COUNT(*)::DOUBLE AS pieces, fsum(amount) AS dollars
                        FROM p GROUP BY ALL ORDER BY class, is_initial")
utils::write.csv(acc, file.path(OUT, "agg_accounting.csv"), row.names = FALSE)
print(acc)

stamp("exits (exact sufficient statistics) ...")
dbExecute(con, sprintf("COPY (
  SELECT wallet, symbol, week, fsum(amount) AS W, fsum(amount * ln(t_h)) AS S1,
         fsum(amount * ln(t_h) * ln(t_h)) AS S2, COUNT(*)::DOUBLE AS n
  FROM f WHERE class = 'matched' AND NOT atomic AND t_h > 0 GROUP BY ALL
) TO '%s' (FORMAT PARQUET)", pq("agg_exit")))

stamp("censored (0.1%% bins) ...")
dbExecute(con, sprintf("COPY (
  SELECT wallet, symbol, week, CAST(round(ln(t_h) / %.17g) AS INTEGER) AS cbin,
         fsum(amount) AS V, COUNT(*)::DOUBLE AS n
  FROM f WHERE class = 'still_held' AND t_h > 0 GROUP BY ALL
) TO '%s' (FORMAT PARQUET)", CBIN, pq("agg_cens")))

stamp("binned table for the Weibull and log-logistic fits ...")
dbExecute(con, sprintf("COPY (
  SELECT COALESCE(r.role, 'Unidentified') AS role, f.symbol, f.week,
         CAST(f.class = 'matched' AS INTEGER) AS status,
         CAST(round(ln(f.t_h) / %.17g) AS INTEGER) AS ybin,
         fsum(f.amount) AS dollars, COUNT(*)::DOUBLE AS n
  FROM f LEFT JOIN rl r USING (wallet)
  WHERE NOT f.atomic AND f.t_h > 0 GROUP BY ALL
) TO '%s' (FORMAT PARQUET)", YBIN, pq("agg_binned")))

stamp("per wallet x year: pi, atomicity, tab:dwell numerators ...")
num_cols <- paste(sprintf("fsum(amount) FILTER (WHERE class = 'matched' AND dwell_sec <= %d) AS num_%d",
                          H_SEC, H_SEC), collapse = ",\n         ")
dbExecute(con, sprintf("COPY (
  WITH e AS (
    SELECT wallet, yr,
         fsum(amount) AS eligible,
         fsum(amount) FILTER (WHERE atomic) AS atomic,
         fsum(amount) FILTER (WHERE class = 'matched' AND same_tx IS TRUE) AS same_tx,
         fsum(amount) FILTER (WHERE class = 'matched' AND same_block IS NULL) AS block_unknown,
         fsum(amount) FILTER (WHERE class = 'matched') AS matched,
         fsum(amount) FILTER (WHERE class = 'still_held') AS still_held,
         fsum(amount) FILTER (WHERE NOT atomic AND (t_h IS NULL OR t_h <= 0)) AS nonpos,
         COUNT(*)::DOUBLE AS n_eligible,
         (COUNT(*) FILTER (WHERE atomic))::DOUBLE AS n_atomic,
         (COUNT(*) FILTER (WHERE NOT atomic AND (t_h IS NULL OR t_h <= 0)))::DOUBLE AS n_nonpos,
         %s
    FROM f GROUP BY ALL),
  a AS (
    SELECT lower(wallet) AS wallet, CAST(EXTRACT(year FROM in_ts) AS INTEGER) AS yr,
           fsum(amount) AS anomalous
    FROM read_parquet('%s') WHERE NOT is_initial AND class = 'anomalous_negative' GROUP BY ALL)
  SELECT COALESCE(e.wallet, a.wallet) AS wallet, COALESCE(e.yr, a.yr) AS yr, e.* EXCLUDE (wallet, yr),
         COALESCE(a.anomalous, 0) AS anomalous
  FROM e FULL OUTER JOIN a ON e.wallet = a.wallet AND e.yr = a.yr
) TO '%s' (FORMAT PARQUET)", num_cols, glob, pq("agg_wallet_year")))

# the validation subsample: wallets in md5 order, greedily, while the raw fit
# pieces stay under VAL_MAX -- small enough for survreg on the raw rows
stamp("validation subsample ...")
pw <- dbGetQuery(con, sprintf("
  SELECT wallet, md5(wallet) AS h, SUM(n) AS n FROM (
    SELECT wallet, n FROM read_parquet('%s') UNION ALL SELECT wallet, n FROM read_parquet('%s'))
  GROUP BY wallet ORDER BY h", pq("agg_exit"), pq("agg_cens")))
take <- logical(nrow(pw)); used <- 0
for (i in seq_len(nrow(pw))) if (used + pw$n[i] <= VAL_MAX) { take[i] <- TRUE; used <- used + pw$n[i] }
valw <- data.frame(wallet = pw$wallet[take], stringsAsFactors = FALSE)
dbWriteTable(con, "valw", valw)
dbExecute(con, sprintf("COPY (
  SELECT f.wallet, f.symbol, f.week, CAST(f.class = 'matched' AS INTEGER) AS status, f.t_h, f.amount
  FROM f JOIN valw v USING (wallet) WHERE NOT f.atomic AND f.t_h > 0
) TO '%s' (FORMAT PARQUET)", pq("val_pieces")))
man <- c(man, sprintf("validation subsample: %d wallets, %.0f fit pieces (cap %g), chosen in md5(wallet) order",
                      nrow(valw), used, VAL_MAX))

cnt <- function(name) dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s')", pq(name)))$n
man <- c(man, "", "rows written:",
         sprintf("  %-16s %s", c("agg_exit", "agg_cens", "agg_binned", "agg_wallet_year", "val_pieces"),
                 vapply(c("agg_exit", "agg_cens", "agg_binned", "agg_wallet_year", "val_pieces"),
                        function(n) format(cnt(n), big.mark = ","), "")))
writeLines(man, file.path(OUT, "agg_manifest.txt"))
cat(man, sep = "\n")
stamp(sprintf("done -> %s", OUT))
