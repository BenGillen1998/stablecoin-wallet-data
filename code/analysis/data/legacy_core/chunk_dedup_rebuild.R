#!/usr/bin/env Rscript
# ============================================================
# chunk_dedup_rebuild.R -- the daily chunks for a set of rosters with BOTH the trace and the ERC-20 legs
# deduplicated (Ben, 2026-10-06: deduplicate the traces and re-rank). Successor of chunk_dedup_patch.R, which
# patched the ERC-20 columns alone onto a fixed roster.
#
#   WALLETS_FILES=<roster.rds,band.csv,...> ADOPTED_GLOBS=<.../chunks/active_wallet_kpis_chunk_*.parquet,...>
#   LEG_FLOOR_USD=0|1 EXCLUDE_DELEGATECALL=1 CONVENTIONS_CSV=<token_scale_conventions.csv>
#   ERC20_SOURCE=dedup DEDUP_DIR DEDUP_SET_MD5 TRACE_SOURCE=dedup TRACE_DD_DIR TRACE_DD_SET_MD5
#   PRICE_CSV [PRICE_LIB=price_lib.R] OUT_CHUNK_DIR [WALLETS_PER_FILE=250] [DUCK_*] Rscript chunk_dedup_rebuild.R
#
# WHAT A CHUNK ROW IS. collect_tokenfix_activity.R writes one row per (id, day), 13 columns:
#   tx_count, ctpy_count                    trace legs touching the wallet, both sides; distinct counterparties
#   wei_bought, wei_sold, wei_net           trace wei PLUS WETH transfers at units * 1e18
#   erc20_count, stable_count, weth_count   ERC-20 legs, both sides
#   stable_bought, stable_sold, stable_net  stablecoin units
# under the collector's filters: window [2020-01-01, 2025-01-01), value > 0, wallet membership, trace legs not
# delegatecall (EXCLUDE_DELEGATECALL=1) and, at LEG_FLOOR_USD=1, the per-leg $1 floor (trace and WETH legs at the
# weekly price from price_lib.R, stablecoins at the peg). Every expression below is the collector's.
#
# ONE SCAN OF EACH DEDUPLICATED COPY, TWO ANSWERS. Both copies keep one row per key with its `multiplicity` m.
#   weighted by m -- the RAW rows. For every wallet that an adopted chunk holds, this MUST reproduce every adopted
#                    row: tx_count, ctpy_count and the three ERC-20 counts exactly, the stablecoin and wei sums to
#                    1e-9 relative, with no adopted row missing from the scan and no scan row missing from the
#                    adopted chunks. A failure stops the run before anything is written.
#   unweighted    -- the deduplicated row. A column changes only where its own legs were duplicated; every other
#                    value is the adopted one, byte for byte. ctpy_count cannot change (copies are the same leg).
# A wallet that NO adopted chunk holds (a new roster's entrant from below every old band) is built from the same
# scan, unweighted, with no adopted row to check it against: the gate over the others vouches for the code.
#
# Out (OUT_CHUNK_DIR, refused unless empty): active_wallet_kpis_chunk_NNN.parquet (WALLETS_PER_FILE wallets each,
# (id, day) order, the adopted schema), .leg_floor, token_scale_conventions.csv, chunk_dedup_rebuild_report.txt,
# chunk_dedup_rebuild_wallets.csv (per wallet: old and new totals), _BUILD_MANIFEST.txt.
# ============================================================
suppressMessages({ library(DBI); library(duckdb) })
e <- function(k) { v <- Sys.getenv(k); if (!nzchar(v)) stop(k, " is not set"); v }
`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
stamp <- function(m) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), m))
q <- function(s) gsub("'", "''", s)
f0 <- function(x) formatC(as.numeric(x), format = "f", digits = 0, big.mark = ",")
OUT <- sub("/+$", "", e("OUT_CHUNK_DIR"))
ETH <- Sys.getenv("ETH_DIR") %||% file.path(Sys.getenv("DATA_ROOT"), "eth")
if (!identical(Sys.getenv("ERC20_SOURCE"), "dedup")) stop("ERC20_SOURCE must be 'dedup'")
if (!identical(Sys.getenv("TRACE_SOURCE"), "dedup")) stop("TRACE_SOURCE must be 'dedup'")
for (f in c("erc20_source.R", "trace_source.R", "price_lib.R")) if (!file.exists(f)) stop("missing ", f, " beside this script")
source("erc20_source.R"); source("trace_source.R")
PLIB <- Sys.getenv("PRICE_LIB") %||% "price_lib.R"; source(PLIB)
SE <- erc20_source(ETH); ST <- trace_source(ETH)
FLOOR <- suppressWarnings(as.numeric(e("LEG_FLOOR_USD")))
if (is.na(FLOOR) || !FLOOR %in% c(0, 1)) stop("LEG_FLOOR_USD must be 0 or 1")
DC <- e("EXCLUDE_DELEGATECALL"); if (!DC %in% c("0", "1")) stop("EXCLUDE_DELEGATECALL must be 0 or 1")
CONV <- e("CONVENTIONS_CSV"); if (!file.exists(CONV)) stop("no conventions table at ", CONV)
WPF <- as.integer(Sys.getenv("WALLETS_PER_FILE") %||% "250")
if (dir.exists(OUT) && length(list.files(OUT, all.files = TRUE, no.. = TRUE))) stop("REFUSING: ", OUT, " already holds files")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
WIN_LO <- "2020-01-01"; WIN_HI <- "2025-01-01"
REL <- 1e-9
L <- character(0)
say <- function(fmt, ...) { s <- sprintf(fmt, ...); cat(s, "\n"); L <<- c(L, s) }
fail <- function(fmt, ...) {
  say(paste("REFUSED:", fmt), ...)
  writeLines(L, file.path(OUT, "chunk_dedup_rebuild_report.txt"))
  for (f in Sys.glob(file.path(OUT, "active_wallet_kpis_chunk_*.parquet"))) unlink(f)
  quit(save = "no", status = 1)
}
md5 <- function(f) unname(tools::md5sum(f))
say("chunk_dedup_rebuild.R run on %s | slurm job %s", format(Sys.time()), Sys.getenv("SLURM_JOB_ID", "n/a"))
for (s in c("chunk_dedup_rebuild.R", "erc20_source.R", "trace_source.R", PLIB)) if (file.exists(s)) say("script : %-24s md5 %s", basename(s), md5(s))
say("erc20  : %s", SE$label)
say("traces : %s", ST$label)
say("floor  : $%s per leg | delegatecall excluded: %s", format(FLOOR), if (DC == "1") "yes" else "NO")
say("coins  : %s md5 %s", CONV, md5(CONV))
say("out    : %s", OUT)
say("(the panel md5 64b3f5ee and the balance rule \"M <= 1e-6 at $0 OR $1\" do not enter: this rebuilds the daily")
say(" chunks the panels are built from; WETH is deduplicated too, per Ben 2026-10-06)")

con <- dbConnect(duckdb::duckdb()); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
if (nzchar(Sys.getenv("DUCK_TMP"))) dbExecute(con, sprintf("PRAGMA temp_directory='%s';", q(Sys.getenv("DUCK_TMP"))))
if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
if (nzchar(Sys.getenv("DUCK_THREADS"))) dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS"))))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")

# ---- the wallets --------------------------------------------------------------------------------
rd_w <- function(f) {
  x <- if (grepl("[.]rds$", f, ignore.case = TRUE)) readRDS(f) else utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
  if (is.list(x) && !is.data.frame(x) && !is.null(x$data)) x <- x$data
  cn <- intersect(c("wallet", "address", "id"), names(x))[1]
  if (is.na(cn)) stop(f, " has no wallet/address/id column")
  unique(tolower(as.character(x[[cn]])))
}
WF <- trimws(strsplit(e("WALLETS_FILES"), ",", fixed = TRUE)[[1]])
W <- character(0)
for (f in WF) { w <- rd_w(f); say("roster : %s md5 %s | %s wallets", f, md5(f), f0(length(w))); W <- c(W, w) }
W <- sort(unique(W))
if (any(!grepl("^0x[0-9a-f]{40}$", W))) fail("roster entries that are not addresses, e.g. %s", W[!grepl("^0x[0-9a-f]{40}$", W)][1])
tryCatch(trace_scope_check(ST, W), error = function(err) fail("%s", conditionMessage(err)))
say("wallets: %s (union of the rosters; all inside the deduplicated traces' scope)", f0(length(W)))
duckdb_register(con, "w_df", data.frame(wallet = W, stringsAsFactors = FALSE), overwrite = TRUE)
dbExecute(con, "CREATE OR REPLACE TEMP TABLE wallets AS SELECT DISTINCT wallet FROM w_df")

# ---- the adopted chunks: which wallets they hold, their floor and schema --------------------------------
COLS <- c("id", "day", "tx_count", "ctpy_count", "wei_bought", "wei_sold", "wei_net", "erc20_count",
          "stable_count", "weth_count", "stable_bought", "stable_sold", "stable_net")
AG <- trimws(strsplit(e("ADOPTED_GLOBS"), ",", fixed = TRUE)[[1]])
A <- NULL; TYPE <- NULL
for (gi in seq_along(AG)) {
  fs <- sort(Sys.glob(AG[gi])); if (!length(fs)) fail("no adopted chunk files match %s", AG[gi])
  dirs <- unique(dirname(fs))
  for (d in dirs) {
    lf <- file.path(d, ".leg_floor"); fl <- if (file.exists(lf)) as.numeric(trimws(readLines(lf, warn = FALSE)[1])) else 0
    if (!isTRUE(fl == FLOOR)) fail("%s was built at $%s per leg (its .leg_floor), this run is $%s", d, format(fl), format(FLOOR))
    cv <- file.path(dirname(d), "token_scale_conventions.csv")
    if (file.exists(cv) && md5(cv) != md5(CONV)) fail("%s carries a different conventions table (md5 %s) from CONVENTIONS_CSV (%s)", dirname(d), md5(cv), md5(CONV))
  }
  for (f in fs) {
    s <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", q(f)))
    if (!identical(s$column_name, COLS)) fail("%s is not the collector's 13 columns: %s", f, paste(s$column_name, collapse = ", "))
    t <- stats::setNames(s$column_type, s$column_name)
    if (is.null(TYPE)) TYPE <- t else if (!identical(TYPE, t)) fail("%s does not share the first adopted file's column types", f)
  }
  ids <- dbGetQuery(con, sprintf("SELECT DISTINCT lower(id) AS wallet FROM read_parquet([%s])", paste(sprintf("'%s'", q(fs)), collapse = ", ")))$wallet
  A <- rbind(A, data.frame(glob = gi, wallet = ids, stringsAsFactors = FALSE))
  say("adopted: %s (%d files, %d dir(s)) -> %s wallets, %s of them in this run", AG[gi], length(fs), length(dirs), f0(length(ids)), f0(sum(ids %in% W)))
}
A <- A[A$wallet %in% W, ]
multi <- unique(A$wallet[duplicated(A$wallet)])
A1 <- A[!duplicated(A$wallet), ]                # each wallet's rows come from the FIRST adopted glob that holds it
FRESH <- setdiff(W, A1$wallet)
say("wallets with adopted rows: %s | in more than one adopted glob: %s | with none (built fresh): %s",
    f0(nrow(A1)), f0(length(multi)), f0(length(FRESH)))
duckdb_register(con, "a_src", A1, overwrite = TRUE)
sel_a <- paste(vapply(seq_along(AG), function(gi) sprintf(
  "SELECT a.* FROM read_parquet('%s') a JOIN a_src s ON lower(a.id) = s.wallet AND s.glob = %d", q(AG[gi]), gi), ""), collapse = " UNION ALL ")
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE adopted AS %s", sel_a))
dupk <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM (SELECT lower(id), day FROM adopted GROUP BY 1, 2 HAVING COUNT(*) > 1)")$n
if (dupk > 0) fail("%d (id, day) keys appear more than once in the adopted chunks", dupk)
if (length(multi)) {   # a wallet held twice must be held identically, or which copy is "adopted" is a choice
  duckdb_register(con, "m_df", data.frame(wallet = multi, stringsAsFactors = FALSE), overwrite = TRUE)
  alls <- paste(vapply(seq_along(AG), function(gi) sprintf(
    "SELECT %d AS g, lower(id) AS w, * EXCLUDE (id) FROM read_parquet('%s') WHERE lower(id) IN (SELECT wallet FROM m_df)", gi, q(AG[gi])), ""), collapse = " UNION ALL ")
  # every distinct row of such a wallet must occur in every glob that holds the wallet
  nd <- dbGetQuery(con, sprintf("WITH x AS (%s),
    k AS (SELECT w, day, tx_count, ctpy_count, wei_bought, wei_sold, wei_net, erc20_count, stable_count, weth_count,
                 stable_bought, stable_sold, stable_net, COUNT(DISTINCT g) AS ng FROM x GROUP BY ALL),
    wg AS (SELECT w, COUNT(DISTINCT g) AS nglob FROM x GROUP BY w)
    SELECT COUNT(DISTINCT k.w) AS n FROM k JOIN wg ON k.w = wg.w WHERE k.ng < wg.nglob", alls))$n
  if (nd > 0) fail("%d wallet(s) are held by two adopted globs with DIFFERENT rows", nd)
  say("  the %s wallet(s) held twice carry identical rows in every glob that holds them", f0(length(multi)))
}

# ---- the collector's coin table and floors, verbatim ---------------------------------------------
cv <- utils::read.csv(CONV, stringsAsFactors = FALSE, colClasses = "character")
cv$decimals <- as.integer(cv$decimals); cv$is_weth <- toupper(cv$is_weth) == "TRUE"
if (sum(cv$is_weth) != 1L) fail("the conventions table must name exactly one WETH contract")
coins <- sprintf("coins(symbol, token_address, dec, is_weth) AS (VALUES %s)",
                 paste(sprintf("('%s','%s',%d,%s)", cv$symbol, cv$token_address, cv$decimals,
                               ifelse(cv$is_weth, "TRUE", "FALSE")), collapse = ",\n    "))
FLOOR_E <- ""; FLOOR_T <- ""
if (FLOOR > 0) {
  pcsv <- e("PRICE_CSV")
  pw <- load_weekly_price(pcsv, WIN_LO, WIN_HI, floor_usd = FLOOR, stamp = function(fmt, ...) say(fmt, ...))
  duckdb_register(con, "price_tbl", pw[, c("week", "px", "wei_min")], overwrite = TRUE)
  say("price  : %s md5 %s", pcsv, md5(pcsv))
  # LEG_FLOOR_ERC20_SQL and LEG_FLOOR_TRACE_SQL of collect_tokenfix_activity.R, character for character
  FLOOR_E <- sprintf(paste(
    "WHERE CASE WHEN q.token_type = 'STABLE' THEN q.units >= %.10g",
    "           WHEN q.token_type = 'WETH'   THEN EXISTS (SELECT 1 FROM price_tbl p",
    "                WHERE p.week = DATE_TRUNC('week', q.ts) AND q.units * p.px >= %.10g)",
    "           ELSE TRUE END"), FLOOR, FLOOR)
  FLOOR_T <- paste(
    "AND EXISTS (SELECT 1 FROM price_tbl p",
    "            WHERE p.week = DATE_TRUNC('week', CAST(block_timestamp AS TIMESTAMP))",
    "              AND CAST(try_cast(value_wei AS DECIMAL(38,0)) AS DOUBLE) >= p.wei_min)")
}
DC_SQL <- if (DC == "1") "AND COALESCE(lower(CAST(call_type AS VARCHAR)), '') <> 'delegatecall'" else ""

# ---- one scan of each copy, month by month (a day never crosses a month) ------------------------------
dd_e <- sub("/+$", "", Sys.getenv("DEDUP_DIR")); dd_t <- sub("/+$", "", Sys.getenv("TRACE_DD_DIR"))
months <- as.integer(format(seq(as.Date(WIN_LO), as.Date(WIN_HI) - 1, by = "month"), "%Y%m"))
dbExecute(con, "CREATE OR REPLACE TEMP TABLE scan_e (id VARCHAR, day DATE, n_all_raw DOUBLE, n_all_dd DOUBLE, n_st_raw DOUBLE, n_st_dd DOUBLE,
  n_we_raw DOUBLE, n_we_dd DOUBLE, sb_raw DOUBLE, sb_dd DOUBLE, sb_dup BOOLEAN, ss_raw DOUBLE, ss_dd DOUBLE, ss_dup BOOLEAN,
  wb_raw DOUBLE, wb_dd DOUBLE, wb_dup BOOLEAN, ws_raw DOUBLE, ws_dd DOUBLE, ws_dup BOOLEAN, e_mmax BIGINT)")
dbExecute(con, "CREATE OR REPLACE TEMP TABLE scan_t (id VARCHAR, day DATE, tx_raw DOUBLE, tx_dd DOUBLE, ctpy DOUBLE,
  tb_raw DOUBLE, tb_dd DOUBLE, tb_dup BOOLEAN, ts_raw DOUBLE, ts_dd DOUBLE, ts_dup BOOLEAN, t_mmax BIGINT)")
stamp(sprintf("scanning both copies over %d months ...", length(months)))
miss_e <- miss_t <- integer(0)
for (ym in months) {
  fe <- file.path(dd_e, sprintf("ym=%d", ym), "part.parquet"); ft <- file.path(dd_t, sprintf("ym=%d", ym), "part.parquet")
  if (file.exists(fe)) dbExecute(con, sprintf("
  INSERT INTO scan_e
  WITH %s,
  erc20 AS (
    SELECT CAST(block_timestamp AS TIMESTAMP) AS ts, lower(erc20_from) AS from_wallet, lower(erc20_to) AS to_wallet,
           lower(token_address) AS token_address, TRY_CAST(raw_value AS DOUBLE) AS raw_v, CAST(multiplicity AS BIGINT) AS m
    FROM read_parquet('%s')
    WHERE COALESCE(TRY_CAST(raw_value AS DOUBLE), 0) > 0
      AND block_timestamp >= TIMESTAMP '%s' AND block_timestamp < TIMESTAMP '%s'
      AND (lower(erc20_from) IN (SELECT wallet FROM wallets) OR lower(erc20_to) IN (SELECT wallet FROM wallets))
  ),
  erc20_norm AS (
    SELECT * FROM (
      SELECT e.ts, e.from_wallet, e.to_wallet, e.m,
             CASE WHEN c.is_weth THEN 'WETH' WHEN c.token_address IS NOT NULL THEN 'STABLE' ELSE 'OTHER' END AS token_type,
             e.raw_v / POWER(10.0, c.dec) AS units
      FROM erc20 e LEFT JOIN coins c ON e.token_address = c.token_address
    ) q
    %s
  ),
  legs AS (
    SELECT from_wallet AS id, CAST(DATE_TRUNC('day', ts) AS DATE) AS day, token_type, FALSE AS inflow, units, m
    FROM erc20_norm WHERE from_wallet IN (SELECT wallet FROM wallets)
    UNION ALL
    SELECT to_wallet, CAST(DATE_TRUNC('day', ts) AS DATE), token_type, TRUE, units, m
    FROM erc20_norm WHERE to_wallet IN (SELECT wallet FROM wallets)
  )
  SELECT id, day,
    CAST(SUM(m) AS DOUBLE), CAST(COUNT(*) AS DOUBLE),
    CAST(COALESCE(SUM(m) FILTER (WHERE token_type = 'STABLE'), 0) AS DOUBLE), CAST(COUNT(*) FILTER (WHERE token_type = 'STABLE') AS DOUBLE),
    CAST(COALESCE(SUM(m) FILTER (WHERE token_type = 'WETH'), 0) AS DOUBLE), CAST(COUNT(*) FILTER (WHERE token_type = 'WETH') AS DOUBLE),
    COALESCE(SUM(units * m) FILTER (WHERE token_type = 'STABLE' AND inflow), 0), COALESCE(SUM(units) FILTER (WHERE token_type = 'STABLE' AND inflow), 0),
    COALESCE(MAX(m) FILTER (WHERE token_type = 'STABLE' AND inflow), 0) > 1,
    COALESCE(SUM(units * m) FILTER (WHERE token_type = 'STABLE' AND NOT inflow), 0), COALESCE(SUM(units) FILTER (WHERE token_type = 'STABLE' AND NOT inflow), 0),
    COALESCE(MAX(m) FILTER (WHERE token_type = 'STABLE' AND NOT inflow), 0) > 1,
    COALESCE(SUM(units * 1e+18 * m) FILTER (WHERE token_type = 'WETH' AND inflow), 0), COALESCE(SUM(units * 1e+18) FILTER (WHERE token_type = 'WETH' AND inflow), 0),
    COALESCE(MAX(m) FILTER (WHERE token_type = 'WETH' AND inflow), 0) > 1,
    COALESCE(SUM(units * 1e+18 * m) FILTER (WHERE token_type = 'WETH' AND NOT inflow), 0), COALESCE(SUM(units * 1e+18) FILTER (WHERE token_type = 'WETH' AND NOT inflow), 0),
    COALESCE(MAX(m) FILTER (WHERE token_type = 'WETH' AND NOT inflow), 0) > 1,
    MAX(m)
  FROM legs GROUP BY 1, 2", coins, q(fe), WIN_LO, WIN_HI, FLOOR_E)) else miss_e <- c(miss_e, ym)
  if (file.exists(ft)) dbExecute(con, sprintf("
  INSERT INTO scan_t
  WITH trace AS (
    SELECT CAST(block_timestamp AS TIMESTAMP) AS ts, lower(from_address) AS from_wallet, lower(to_address) AS to_wallet,
           CAST(try_cast(value_wei AS DECIMAL(38,0)) AS DOUBLE) AS wei, CAST(multiplicity AS BIGINT) AS m
    FROM read_parquet('%s')
    WHERE COALESCE(try_cast(value_wei AS DECIMAL(38,0)), 0) > 0
      %s
      %s
      AND block_timestamp >= TIMESTAMP '%s' AND block_timestamp < TIMESTAMP '%s'
      AND (lower(from_address) IN (SELECT wallet FROM wallets) OR lower(to_address) IN (SELECT wallet FROM wallets))
  ),
  events AS (
    SELECT from_wallet AS id, CAST(DATE_TRUNC('day', ts) AS DATE) AS day, 0.0 AS wb, wei AS ws, to_wallet AS ctpy, m
    FROM trace WHERE from_wallet IN (SELECT wallet FROM wallets)
    UNION ALL
    SELECT to_wallet, CAST(DATE_TRUNC('day', ts) AS DATE), wei, 0.0, from_wallet, m
    FROM trace WHERE to_wallet IN (SELECT wallet FROM wallets)
  )
  SELECT id, day, CAST(SUM(m) AS DOUBLE), CAST(COUNT(*) AS DOUBLE), CAST(COUNT(DISTINCT ctpy) AS DOUBLE),
    SUM(wb * m), SUM(wb), COALESCE(MAX(m) FILTER (WHERE wb > 0), 0) > 1,
    SUM(ws * m), SUM(ws), COALESCE(MAX(m) FILTER (WHERE ws > 0), 0) > 1,
    MAX(m)
  FROM events GROUP BY 1, 2", q(ft), DC_SQL, FLOOR_T, WIN_LO, WIN_HI)) else miss_t <- c(miss_t, ym)
}
if (length(miss_e)) say("  months with no ERC-20 copy file: %s", paste(miss_e, collapse = ", "))
if (length(miss_t)) say("  months with no trace copy file (no in-scope legs): %s", paste(miss_t, collapse = ", "))
dbExecute(con, "CREATE OR REPLACE TEMP TABLE scan AS
  SELECT COALESCE(t.id, e.id) AS id, COALESCE(t.day, e.day) AS day, t.* EXCLUDE (id, day), e.* EXCLUDE (id, day)
  FROM scan_t t FULL OUTER JOIN scan_e e ON t.id = e.id AND t.day = e.day")
ns <- dbGetQuery(con, "SELECT COUNT(*) AS n, COUNT(*) FILTER (WHERE COALESCE(t_mmax, 1) > 1 OR COALESCE(e_mmax, 1) > 1) AS ndup FROM scan")
stamp(sprintf("scan done: %s (id, day) rows, %s with a duplicated leg", f0(ns$n), f0(ns$ndup)))

# ---- THE GATE: weighted, the scan must reproduce every adopted row --------------------------------------
tol <- function(a, b) sprintf("ABS(%s - %s) > GREATEST(%g * GREATEST(ABS(%s), ABS(%s)), %g)", a, b, REL, a, b, REL)
z <- function(x) sprintf("COALESCE(%s, 0)", x)
G <- dbGetQuery(con, sprintf("
  SELECT COUNT(*) AS rows_adopted,
    COUNT(*) FILTER (WHERE s.id IS NULL) AS adopted_no_scan,
    COUNT(*) FILTER (WHERE %s <> a.tx_count) AS bad_tx_count,
    COUNT(*) FILTER (WHERE %s <> a.ctpy_count) AS bad_ctpy_count,
    COUNT(*) FILTER (WHERE %s <> a.erc20_count) AS bad_erc20_count,
    COUNT(*) FILTER (WHERE %s <> a.stable_count) AS bad_stable_count,
    COUNT(*) FILTER (WHERE %s <> a.weth_count) AS bad_weth_count,
    COUNT(*) FILTER (WHERE %s) AS bad_stable_bought,
    COUNT(*) FILTER (WHERE %s) AS bad_stable_sold,
    COUNT(*) FILTER (WHERE %s) AS bad_wei_bought,
    COUNT(*) FILTER (WHERE %s) AS bad_wei_sold
  FROM adopted a LEFT JOIN scan s ON lower(a.id) = s.id AND a.day = s.day",
  z("s.tx_raw"), z("s.ctpy"), z("s.n_all_raw"), z("s.n_st_raw"), z("s.n_we_raw"),
  tol(z("s.sb_raw"), "a.stable_bought"), tol(z("s.ss_raw"), "a.stable_sold"),
  tol(sprintf("(%s + %s)", z("s.tb_raw"), z("s.wb_raw")), "a.wei_bought"),
  tol(sprintf("(%s + %s)", z("s.ts_raw"), z("s.ws_raw")), "a.wei_sold")))
orphan <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM scan s JOIN a_src w ON s.id = w.wallet
  ANTI JOIN adopted a ON s.id = lower(a.id) AND s.day = a.day")$n
say(""); say("=== the gate: both copies weighted by multiplicity, against the adopted chunks (%s wallets) ===", f0(nrow(A1)))
say("  adopted (id, day) rows                                  %14s", f0(G$rows_adopted))
chk <- c(adopted_no_scan = "adopted rows the scan has no legs for", orphan = "scan rows of adopted wallets missing from the chunks",
         bad_tx_count = "tx_count differs", bad_ctpy_count = "ctpy_count differs", bad_erc20_count = "erc20_count differs",
         bad_stable_count = "stable_count differs", bad_weth_count = "weth_count differs",
         bad_stable_bought = "stable_bought outside 1e-9", bad_stable_sold = "stable_sold outside 1e-9",
         bad_wei_bought = "wei_bought (trace + WETH) outside 1e-9", bad_wei_sold = "wei_sold (trace + WETH) outside 1e-9")
G$orphan <- orphan
viol <- 0
for (k in names(chk)) { v <- as.numeric(G[[k]]); viol <- viol + v; say("  %-55s %14s  %s", chk[[k]], f0(v), if (v == 0) "ok" else "** FAIL") }
if (viol > 0) {
  bad <- dbGetQuery(con, sprintf("SELECT a.*, s.* EXCLUDE (id, day) FROM adopted a LEFT JOIN scan s ON lower(a.id) = s.id AND a.day = s.day
    WHERE s.id IS NULL OR %s <> a.tx_count OR %s <> a.ctpy_count OR %s <> a.erc20_count OR %s OR %s OR %s LIMIT 200",
    z("s.tx_raw"), z("s.ctpy"), z("s.n_all_raw"), tol(z("s.sb_raw"), "a.stable_bought"),
    tol(sprintf("(%s + %s)", z("s.tb_raw"), z("s.wb_raw")), "a.wei_bought"), tol(sprintf("(%s + %s)", z("s.ts_raw"), z("s.ws_raw")), "a.wei_sold")))
  utils::write.csv(bad, file.path(OUT, "chunk_dedup_rebuild_gate_failures.csv"), row.names = FALSE)
  fail("%s violation(s): the copies, weighted, do not reproduce the adopted chunks -- nothing written (examples in chunk_dedup_rebuild_gate_failures.csv)", f0(viol))
}
say("  GATE PASSED: weighted by multiplicity, the two deduplicated copies reproduce every adopted chunk row of these wallets.")

# ---- the new rows ---------------------------------------------------------------------------------
cast <- function(x, col) sprintf("CAST(%s AS %s)", x, TYPE[[col]])
B <- function(x) sprintf("COALESCE(%s, FALSE)", x)
t_dup <- "COALESCE(s.t_mmax, 1) > 1"; e_dup <- "COALESCE(s.e_mmax, 1) > 1"
nwb <- sprintf("(%s + %s)", z("s.tb_dd"), z("s.wb_dd")); nws <- sprintf("(%s + %s)", z("s.ts_dd"), z("s.ws_dd"))
wb_ch <- sprintf("(%s OR %s)", B("s.tb_dup"), B("s.wb_dup")); ws_ch <- sprintf("(%s OR %s)", B("s.ts_dup"), B("s.ws_dup"))
nsb <- sprintf("CASE WHEN %s THEN s.sb_dd ELSE a.stable_bought END", B("s.sb_dup"))
nss <- sprintf("CASE WHEN %s THEN s.ss_dd ELSE a.stable_sold END", B("s.ss_dup"))
SEL_A <- paste(sep = ",\n  ", "a.id", "a.day",
  sprintf("CASE WHEN %s THEN %s ELSE a.tx_count END AS tx_count", t_dup, cast(z("s.tx_dd"), "tx_count")),
  "a.ctpy_count",
  sprintf("CASE WHEN %s THEN %s ELSE a.wei_bought END AS wei_bought", wb_ch, cast(nwb, "wei_bought")),
  sprintf("CASE WHEN %s THEN %s ELSE a.wei_sold END AS wei_sold", ws_ch, cast(nws, "wei_sold")),
  sprintf("CASE WHEN %s OR %s THEN %s ELSE a.wei_net END AS wei_net", wb_ch, ws_ch,
          cast(sprintf("(CASE WHEN %s THEN %s ELSE a.wei_bought END) - (CASE WHEN %s THEN %s ELSE a.wei_sold END)", wb_ch, nwb, ws_ch, nws), "wei_net")),
  sprintf("CASE WHEN %s THEN %s ELSE a.erc20_count END AS erc20_count", e_dup, cast(z("s.n_all_dd"), "erc20_count")),
  sprintf("CASE WHEN %s THEN %s ELSE a.stable_count END AS stable_count", e_dup, cast(z("s.n_st_dd"), "stable_count")),
  sprintf("CASE WHEN %s THEN %s ELSE a.weth_count END AS weth_count", e_dup, cast(z("s.n_we_dd"), "weth_count")),
  sprintf("CASE WHEN %s THEN %s ELSE a.stable_bought END AS stable_bought", B("s.sb_dup"), cast(nsb, "stable_bought")),
  sprintf("CASE WHEN %s THEN %s ELSE a.stable_sold END AS stable_sold", B("s.ss_dup"), cast(nss, "stable_sold")),
  sprintf("CASE WHEN %s OR %s THEN %s ELSE a.stable_net END AS stable_net", B("s.sb_dup"), B("s.ss_dup"),
          cast(sprintf("(%s) - (%s)", nsb, nss), "stable_net")))
# a fresh wallet: the collector's own expressions, on the deduplicated legs
SEL_F <- paste(sep = ",\n  ", "s.id AS id", "s.day AS day",
  sprintf("%s AS tx_count", cast(z("s.tx_dd"), "tx_count")), sprintf("%s AS ctpy_count", cast(z("s.ctpy"), "ctpy_count")),
  sprintf("%s AS wei_bought", cast(nwb, "wei_bought")), sprintf("%s AS wei_sold", cast(nws, "wei_sold")),
  sprintf("%s AS wei_net", cast(sprintf("%s - %s", nwb, nws), "wei_net")),
  sprintf("%s AS erc20_count", cast(z("s.n_all_dd"), "erc20_count")), sprintf("%s AS stable_count", cast(z("s.n_st_dd"), "stable_count")),
  sprintf("%s AS weth_count", cast(z("s.n_we_dd"), "weth_count")),
  sprintf("%s AS stable_bought", cast(z("s.sb_dd"), "stable_bought")), sprintf("%s AS stable_sold", cast(z("s.ss_dd"), "stable_sold")),
  sprintf("%s AS stable_net", cast(sprintf("%s - %s", z("s.sb_dd"), z("s.ss_dd")), "stable_net")))
duckdb_register(con, "f_df", data.frame(wallet = FRESH, stringsAsFactors = FALSE), overwrite = TRUE)
dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE newrows AS
  SELECT %s, FALSE AS fresh FROM adopted a LEFT JOIN scan s ON lower(a.id) = s.id AND a.day = s.day
  UNION ALL
  SELECT %s, TRUE AS fresh FROM scan s WHERE s.id IN (SELECT wallet FROM f_df)", SEL_A, SEL_F))
neg <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM newrows WHERE stable_bought < 0 OR stable_sold < 0 OR wei_bought < 0 OR wei_sold < 0")$n
if (neg > 0) fail("%d rows would carry a negative volume", neg)

# ---- per wallet: what moved ----------------------------------------------------------------------
PW <- dbGetQuery(con, "
  WITH o AS (SELECT lower(id) AS w, COUNT(*) AS rows_old, SUM(tx_count) AS tx_old, SUM(wei_bought) AS wb_old, SUM(wei_sold) AS ws_old,
                    SUM(erc20_count) AS erc_old, SUM(stable_bought) AS sb_old, SUM(stable_sold) AS ss_old FROM adopted GROUP BY 1),
       n AS (SELECT lower(id) AS w, ANY_VALUE(fresh) AS fresh, COUNT(*) AS rows_new, SUM(tx_count) AS tx_new, SUM(wei_bought) AS wb_new,
                    SUM(wei_sold) AS ws_new, SUM(erc20_count) AS erc_new, SUM(stable_bought) AS sb_new, SUM(stable_sold) AS ss_new FROM newrows GROUP BY 1)
  SELECT n.w AS wallet, n.fresh, o.rows_old, n.rows_new, o.tx_old, n.tx_new, o.wb_old / 1e18 AS eth_in_old, n.wb_new / 1e18 AS eth_in_new,
         o.ws_old / 1e18 AS eth_out_old, n.ws_new / 1e18 AS eth_out_new, o.erc_old, n.erc_new, o.sb_old, n.sb_new, o.ss_old, n.ss_new
  FROM n LEFT JOIN o ON o.w = n.w ORDER BY n.w")
PW$fresh <- as.logical(PW$fresh)
utils::write.csv(PW, file.path(OUT, "chunk_dedup_rebuild_wallets.csv"), row.names = FALSE)
a <- PW[!PW$fresh, ]
sh <- function(o, n) 100 * (sum(n, na.rm = TRUE) - sum(o, na.rm = TRUE)) / sum(o, na.rm = TRUE)
say(""); say("=== what the deduplication removed, wallets with adopted rows (%s) ===", f0(nrow(a)))
say("  %-30s %24s %24s %10s", "", "adopted", "deduplicated", "change")
pr <- function(lab, o, n) say("  %-30s %24s %24s %9.4f%%", lab, formatC(sum(o), format = "f", digits = 2, big.mark = ","),
                              formatC(sum(n), format = "f", digits = 2, big.mark = ","), sh(o, n))
pr("trace legs (tx_count)", a$tx_old, a$tx_new); pr("Ether inflow (ETH, trace+WETH)", a$eth_in_old, a$eth_in_new)
pr("Ether outflow (ETH, trace+WETH)", a$eth_out_old, a$eth_out_new); pr("ERC-20 legs (erc20_count)", a$erc_old, a$erc_new)
pr("stablecoin inflow ($)", a$sb_old, a$sb_new); pr("stablecoin outflow ($)", a$ss_old, a$ss_new)
if (any(a$rows_old != a$rows_new)) fail("a wallet's (id, day) row count changed -- impossible, deduplication never removes a day")
ex <- 1 - a$tx_new / pmax(a$tx_old, 1)
say("  per wallet, share of trace legs removed: median %.3f%% | 90th pct %.3f%% | max %.3f%% | above 10%%: %d, 50%%: %d",
    100 * stats::median(ex), 100 * stats::quantile(ex, 0.9), 100 * max(ex), sum(ex > 0.1), sum(ex > 0.5))
fr <- PW[PW$fresh, ]
if (nrow(fr)) say("  fresh wallets (no adopted row; built from the deduplicated legs): %s, %s rows, %s trace legs, $%s stablecoin inflow",
                  f0(nrow(fr)), f0(sum(fr$rows_new)), f0(sum(fr$tx_new)), formatC(sum(fr$sb_new), format = "f", digits = 0, big.mark = ","))

# ---- write -------------------------------------------------------------------------------------------
grp <- split(W, ceiling(seq_along(W) / WPF))
for (i in seq_along(grp)) {
  duckdb_register(con, "g_df", data.frame(wallet = grp[[i]], stringsAsFactors = FALSE), overwrite = TRUE)
  dst <- file.path(OUT, sprintf("active_wallet_kpis_chunk_%03d.parquet", i)); tmp <- paste0(dst, ".tmp")
  dbExecute(con, sprintf("COPY (SELECT %s FROM newrows WHERE lower(id) IN (SELECT wallet FROM g_df) ORDER BY id, day) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)",
                         paste(COLS, collapse = ", "), q(tmp)))
  file.rename(tmp, dst)
}
pf <- sort(Sys.glob(file.path(OUT, "active_wallet_kpis_chunk_*.parquet")))
chkw <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS rows, COUNT(DISTINCT lower(id)) AS w FROM read_parquet([%s])", paste(sprintf("'%s'", q(pf)), collapse = ", ")))
nr <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM newrows")$n
if (chkw$rows != nr) fail("wrote %s rows, built %s", f0(chkw$rows), f0(nr))
nw_rows <- dbGetQuery(con, "SELECT COUNT(DISTINCT lower(id)) AS n FROM newrows")$n
say(""); say("wrote %d chunk files: %s rows over %s wallets (%s of the %s asked for have rows at all)", length(pf), f0(chkw$rows),
    f0(chkw$w), f0(nw_rows), f0(length(W)))
if (nw_rows < length(W)) say("  wallets with no leg in the window at this floor: %s", paste(utils::head(setdiff(W, PW$wallet), 10), collapse = ", "))
writeLines(format(FLOOR), file.path(OUT, ".leg_floor"))
file.copy(CONV, file.path(OUT, "token_scale_conventions.csv"))
writeLines(c(sprintf("rebuilt by chunk_dedup_rebuild.R from erc20_dedup (set md5 %s) and trace_dedup (set md5 %s); floor $%s; delegatecall excluded %s",
                     SE$set_md5, ST$set_md5, format(FLOOR), DC),
             sprintf("rosters: %s", paste(sprintf("%s (md5 %s)", WF, vapply(WF, md5, "")), collapse = "; ")),
             sprintf("adopted globs: %s", paste(AG, collapse = "; ")),
             sprintf("%s  %s", vapply(pf, md5, ""), basename(pf))), file.path(OUT, "_BUILD_MANIFEST.txt"))
writeLines(L, file.path(OUT, "chunk_dedup_rebuild_report.txt"))
stamp("done")
