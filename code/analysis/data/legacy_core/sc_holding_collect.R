#!/usr/bin/env Rscript
# ============================================================
# sc_holding_collect.R -- RUN ON THE HPC (needs the eth/erc20 parquet).
#
# Advisor memo, work item 2: test whether stablecoins are actually HELD or
# quickly TRANSFERRED ONWARD by the top-1000 most-active wallets:
#   (a) wallet-level stablecoin balances (weekly panel, Monday weeks --
#       same grid as the GLMM panel),
#   (b) how long stablecoins remain in a wallet (FIFO holding/dwell times),
#   (c) how quickly incoming stablecoins are followed by outgoing transfers
#       (per-inflow time-to-next-outflow).
#
#   Rscript sc_holding_collect.R          (usually via sbatch job_sc_holding.sh)
#
# INGESTION (corrected 2026-08-03, the tokenfix rule): the SC_COINS stablecoins
# (19 as of the 2026-08-06 rebuild -- the table is the authority, not this
# comment) matched by CONTRACT ADDRESS, amounts = raw_value / 10^CANONICAL_decimals.
# The pre-fix version read the extract's derived `amount` column with the
# original generator's COALESCE(amount,0) > 0 filter, which inherits BOTH
# of that generator's bugs (tokenfix/README.md): amount is NULL for every
# token without extract-decimals metadata (USDC/DAI/BUSD/TUSD/FRAX silently
# dropped -- USDC alone is ~66.5M panel legs), and amount is ALREADY
# normalized, so dividing by 10^decimals again put USDT at 1e-6 scale and
# GUSD at 1e-2. Any sc_events.parquet written by that version is detected
# (zero USDC rows) and re-scanned automatically; its FIFO chunks are wiped
# (wrong scale). lower() addresses, window 2020-01-01..2025-01-01.
# Other conventions, deliberate and documented:
#   - self-transfers (from = to) are EXCLUDED: they net to zero balance and
#     would show up as fake zero-dwell pass-through;
#   - transfers BEFORE the window are aggregated into an initial balance per
#     wallet x coin (mints from 0x0 count as inflows, so balances are real);
#     negative initial balances (missing early history) are clipped to 0 for
#     the FIFO and reported raw.
#
# FIFO dwell model: within each wallet x coin, place inflows and outflows on
# cumulative-amount axes; the initial balance is a synthetic inflow at the
# window start (is_initial = TRUE, excluded from flow-through stats). Each
# matched slice of value has dwell = out_ts - in_ts. Slices of inflow never
# matched by an outflow are 'still_held' at the window end (censored);
# outflow slices beyond total inflows are 'unfunded_outflow' (data gaps);
# matched slices where the outflow PREdates the FIFO inflow are
# 'anomalous_negative' (the balance dipped negative in between -- also data
# gaps). Implemented with window functions + equality joins only (no ASOF),
# so it runs on any reasonably recent duckdb.
#
# Env (all optional):
#   MAW_DIR      default <DATA_ROOT>/graph/most_active_wallets
#   ETH_DIR      default <DATA_ROOT>/eth
#   OUT_DIR      default $MAW_DIR/stablecoin_holding
#   WALLET_INFO_RDS  default $MAW_DIR/1000_most_active_wallets_basic_info.rds
#   WALLET_ROLES_CSV default ./wallet_roles.csv (from wallet_roles.R; optional --
#                    enables the by-role rollups when present)
#   WSTART / WEND    default 2020-01-01 / 2025-01-01
#   DUCK_TMP / DUCK_MEM  default <SCRATCH>/sc_holding / (unset)
#   RECOLLECT=1  re-scan the erc20 parquet even if sc_events.parquet exists
#                (a legacy amount-based events file is detected and re-scanned
#                automatically; any events re-scan also wipes the FIFO chunks)
#   REFIFO=1     wipe + re-run the FIFO (removes sc_fifo_chunks/ AND any
#                legacy sc_fifo_segments.parquet)
#   FIFO_CHUNKS  number of wallet-chunks for the FIFO (default 20)
#   NETTING      unset = the adopted FIFO; tx_block / block = the within-block netting
#                rule of v27 (see the block after INIT_POSITION; writes sc_netting_gates.csv)
#   VALIDATE_VS_PANEL=0  skip the informational per-token check against
#                tokenfix's token_daily (the legacy chunks_w_sc_info cannot
#                validate corrected events and is no longer used)
#
# Outputs (in OUT_DIR):
#   sc_events.parquet             event-level transfers (wallet, symbol, ts,
#                                 amount, dir), full history through WEND
#   sc_weekly_balance.parquet     dense wallet x Monday-week panel: inflow,
#                                 outflow, end_balance (edge weeks partial)
#   sc_fifo_chunks/fifo_chunk_*.parquet  FIFO value slices w/ class,
#                                 dwell_sec, censored_sec, is_initial +
#                                 atomicity flags (wallet-chunked, resumable;
#                                 a pre-existing legacy single-file
#                                 sc_fifo_segments.parquet is used as-is)
#   sc_init_balance.csv           per wallet x coin initial balances (raw+used)
#   sc_wallet_summary.csv         ONE ROW PER WALLET: totals, dwell quantiles,
#                                 share out within 1min..30d, share still held,
#                                 next-outflow-gap stats, balance/throughput
#   sc_dwell_pooled_hist.csv      pooled dwell distribution (amount- and
#                                 slice-weighted), overall / by coin / by year
#   sc_gap_pooled_hist.csv        pooled inflow->next-outflow gap distribution
#   sc_token_totals.csv           per-coin totals
#   sc_atomicity_by_role.csv      share of matched in/out volume in the SAME
#                                 TX / block / day / week, by memo_group
#                                 (same-tx needs a hash column in the parquet;
#                                 same-block falls back to equal timestamps)
#   sc_by_role_summary.csv,       (only if WALLET_ROLES_CSV found)
#   sc_weekly_balance_by_role.csv
#   sc_validation_vs_panel.csv    informational per-wallet-x-token diff vs
#                                 tokenfix token_daily (diff = self-transfers)
#   sc_holding_manifest.txt
# ============================================================

suppressMessages({ library(DBI); library(duckdb) })

`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
t0 <- Sys.time()
stamp <- function(msg) cat(sprintf("[%s | +%.1f min] %s\n", format(Sys.time(), "%H:%M:%S"),
                                   as.numeric(difftime(Sys.time(), t0, units = "mins")), msg))

# a wall-killed COPY leaves a truncated parquet ("No magic bytes found at
# end of file") that file.exists() cannot distinguish from a complete one
# (hit on 2026-07-31, slurm-10696023). Validate before trusting; move
# unreadable files aside instead of choking on them.
parquet_ok <- function(path) tryCatch({
  invisible(dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s')", path)))
  TRUE
}, error = function(e) FALSE)
quarantine <- function(path, what) {
  bad <- paste0(path, ".corrupt")
  if (file.exists(bad)) unlink(bad)
  file.rename(path, bad)
  stamp(sprintf("%s is UNREADABLE (truncated by a killed job?) -- moved to %s; regenerating",
                what, basename(bad)))
}

maw_dir  <- Sys.getenv("MAW_DIR") %||%
  file.path(Sys.getenv("DATA_ROOT"), "graph/most_active_wallets")
eth_dir  <- Sys.getenv("ETH_DIR") %||% file.path(Sys.getenv("DATA_ROOT"), "eth")
out_dir  <- Sys.getenv("OUT_DIR") %||% file.path(maw_dir, "stablecoin_holding")
bi_path  <- Sys.getenv("WALLET_INFO_RDS") %||%
  file.path(maw_dir, "1000_most_active_wallets_basic_info.rds")
roles_csv <- Sys.getenv("WALLET_ROLES_CSV") %||% "wallet_roles.csv"
wstart <- Sys.getenv("WSTART") %||% "2020-01-01"
wend   <- Sys.getenv("WEND")   %||% "2025-01-01"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ---- WHICH ERC-20 EXTRACT (note C, 2026-10-06) -------------------------------
# ERC20_SOURCE unset (or raw): read_parquet('<ETH_DIR>/erc20/*.parquet'), the text every adopted collect ran,
# so an unset environment gives byte-identical SQL. ERC20_SOURCE=dedup: note A's deduplicated copy through
# erc20_source.R (DEDUP_DIR, set md5 pinned by DEDUP_SET_MD5) -- one row per exact key, so a row the export
# duplicated no longer becomes a duplicated event. No multiplicity-weighted pass is implemented here, so
# ERC20_WEIGHT is refused rather than silently ignored.
SRC_KIND <- Sys.getenv("ERC20_SOURCE"); if (!nzchar(SRC_KIND)) SRC_KIND <- "raw"
if (nzchar(Sys.getenv("ERC20_WEIGHT")))
  stop("ERC20_WEIGHT is not implemented in sc_holding_collect.R -- unset it (the events are one row per copy row)")
if (identical(SRC_KIND, "raw")) {
  ERC_REL <- sprintf("read_parquet('%s/erc20/*.parquet')", eth_dir)
  ERC_LABEL <- sprintf("raw extract %s/erc20/*.parquet", eth_dir); ERC_SET <- ""
  erc_probe_glob <- file.path(eth_dir, "erc20", "*.parquet")
} else {
  if (!file.exists("erc20_source.R")) stop("ERC20_SOURCE=", SRC_KIND, " needs erc20_source.R beside this script")
  source("erc20_source.R")
  .src <- erc20_source(eth_dir)
  ERC_REL <- .src$rel; ERC_LABEL <- .src$label; ERC_SET <- .src$set_md5
  erc_probe_glob <- file.path(sub("/+$", "", Sys.getenv("DEDUP_DIR")), "ym=*", "part.parquet")
  cat(sprintf("erc20 source: %s\n", ERC_LABEL))
}
src_now <- sprintf("%s|%s", SRC_KIND, ERC_SET)

# Monday grid covering the window (edge weeks partial; interior Mondays are
# exactly the GLMM panel's 2020-01-06..2024-12-23 grid)
monday_floor <- function(d) d - (as.integer(format(d, "%u")) - 1L)
g0 <- monday_floor(as.Date(wstart))
g1 <- monday_floor(as.Date(wend) - 1L)

# ---- §6.7 counterfactual arm: FUND_DEFICIT=1 -------------------------------
# DEFAULT OFF. Unset, everything below is byte-for-byte the adopted behaviour.
#
# WHAT IT ANSWERS. share_out_<T> counts `matched` slices in the NUMERATOR and
# matched + anomalous_negative + still_held in the DENOMINATOR, so flagged mass
# can only push the share down and its own dwell profile never enters. The
# aggregate counterfactual "drop the flagged mass from the denominator" gives
# 68.4 -> 78.2 and 82.9 -> 94.7, but it holds the MATCHING FIXED. This arm redoes
# the matching, which is the defensible version and can move the numerator too.
#
# HOW. `anomalous_negative` means the n-th unit of outflow left before the n-th
# unit of inflow arrived -- the wallet spent value this accounting says it did
# not yet have. That is an unobserved OPENING BALANCE, and its implied size is
# exactly the funding deficit already computed in diagnose_anomalous.R. Topping
# init_used up by that deficit makes the running balance non-negative
# throughout, and then no outflow can be credited to a later inflow.
#
# THAT IS A THEOREM, NOT A HOPE, and the arm asserts it: bal(t) >= 0 for all t
# means cumulative_in(t) >= cumulative_out(t), so for outflow unit p at time t
# we get cumulative_in(t) >= p, i.e. inflow unit p arrived at or before t. So
# `anomalous_negative` mass must come out at ZERO. If it does not, the deficit
# derivation is wrong and the arm is void -- see the check after step 3.
#
# Note init_used is already GREATEST(init_raw, 0): negative pre-window balances
# are clipped to zero today, and that clipping is one source of the anomaly.
FUND_DEFICIT <- identical(Sys.getenv("FUND_DEFICIT"), "1")

# WHERE THE IMPUTED OPENING STOCK SITS IN THE INFLOW QUEUE (2026-10-05). The adopted FIFO puts the
# synthetic opening leg at the HEAD: it carries the window-start timestamp and sorts first, so the
# first outflows draw it down before any real inflow. INIT_POSITION=tail keeps that timestamp but
# moves the leg to the END of the queue: every real inflow is matched first, in time order, and
# the stock only when they run out. It is a SENSITIVITY for the reconstruction arm -- the check
# that the same-block exit share's collapse under the endowment is an ordering artefact of
# head-of-queue imputation -- not a new accounting. Head is the default and leaves the SQL text
# exactly as it was (the substitution below is then the identity), so an unset run reproduces the
# adopted and reconstruction arms bit for bit.
INIT_POSITION <- Sys.getenv("INIT_POSITION")
if (!nzchar(INIT_POSITION)) INIT_POSITION <- "head"
if (!INIT_POSITION %in% c("head", "tail")) stop("INIT_POSITION must be 'head' or 'tail', not '", INIT_POSITION, "'")
in_queue_order <- function(sql) {
  head_order <- "ORDER BY ts, is_initial DESC, amount DESC, tx_hash"
  if (INIT_POSITION == "head") return(sql)
  n <- lengths(regmatches(sql, gregexpr(head_order, sql, fixed = TRUE)))
  if (n != 3L) stop("INIT_POSITION=tail expected the inflow ORDER BY three times in in_pos, found ", n)
  gsub(head_order, "ORDER BY is_initial ASC, ts, amount DESC, tx_hash", sql, fixed = TRUE)
}
if (INIT_POSITION == "tail")
  cat("INIT_POSITION=tail -- the imputed opening stock is matched AFTER every real inflow\n",
      "  (sensitivity for the reconstruction arm; the adopted order is 'head')\n", sep = "")

# THE WITHIN-BLOCK NETTING RULE (v27, 2026-10-10; Ben's decision): AN OUTFLOW IS FIRST TAKEN FROM THE SAME BLOCK'S
# INFLOW, AND ONLY THE REMAINDER FROM THE STOCK. Unset = the adopted FIFO: every statement below is then the text it
# was (each substitution is the identity), so an unset run reproduces the adopted collect and arm. Per wallet x token,
# in block order, with blocks keyed on the timestamp (block timestamps are unique; the run checks it):
#   NETTING=tx_block  (a) within each transaction carrying both directions, min(in, out) is matched as a
#                         same-transaction piece, duration 0;
#                     (b) the block's remaining inflow and outflow are matched up to min(remaining in, remaining
#                         out) as same-block pieces, duration 0 (the same-block-other-transaction class);
#                     (c) the block's net outflow is drawn FIFO from the queue -- the opening stock at its head as
#                         now -- and what the queue cannot fund is filled by the next inflows (anomalous_negative,
#                         as now) or left unfunded at the window end (the terminal shortfall, as now);
#                     (d) the block's net inflow joins the queue tail at the block's time.
#   NETTING=block     (b)-(d) only, no transaction split: every duration-0 piece is then same-block, same_tx unknown.
# (c)-(d) are the collector's FIFO on cumulative axes, unchanged, run over each block's NET flow; the order of legs
# within a block no longer enters anywhere. Under the rule the FUND_DEFICIT arm sizes the opening stock with the
# per-block running balance -- the netted deficit, the timestamp-netted need of sc_queue_fifo.R's recon_head_ts.
NETTING <- Sys.getenv("NETTING")
if (nzchar(NETTING) && !NETTING %in% c("tx_block", "block"))
  stop("NETTING must be unset, 'tx_block' or 'block', not '", NETTING, "'")
if (nzchar(NETTING))
  cat(sprintf("NETTING=%s -- within-block netting first (%s), then FIFO over each block's net flow\n", NETTING,
              if (NETTING == "tx_block") "same transaction, then same block" else "same block only"))
# the deficit's running balance over each block's net flow instead of over the legs (FUND_DEFICIT; three statements)
net_balance <- function(sql) {
  if (!nzchar(NETTING)) return(sql)
  n <- lengths(regmatches(sql, gregexpr("FROM ev e LEFT JOIN init_bal i", sql, fixed = TRUE)))
  if (n != 1L) stop("NETTING: expected the running balance's source once in the statement, found ", n)
  gsub("FROM ev e LEFT JOIN init_bal i", "FROM ev_net_blk e LEFT JOIN init_bal i", sql, fixed = TRUE)
}
# the FIFO's inflow and outflow axes read the blocks' net legs instead of the legs (step 3)
net_src <- function(sql, dir_txt) {
  if (!nzchar(NETTING)) return(sql)
  o <- sprintf("FROM ev WHERE dir = %s AND ts >=", dir_txt)
  n <- lengths(regmatches(sql, gregexpr(o, sql, fixed = TRUE)))
  if (n != 1L) stop("NETTING: expected '", o, "' once in the statement, found ", n)
  gsub(o, sprintf("FROM nt_legs WHERE dir = %s AND ts >=", dir_txt), sql, fixed = TRUE)
}
# the chunk file = the FIFO's segments UNION the netting's duration-0 pieces (step 3)
net_union <- function(sql) {
  if (!nzchar(NETTING)) return(sql)
  a <- "\n  COPY (\n    WITH bp AS ("; b <- "\n  ) TO '"
  for (o in c(a, b)) { n <- lengths(regmatches(sql, gregexpr(o, sql, fixed = TRUE)))
    if (n != 1L) stop("NETTING: expected the segments COPY's frame once, found ", n) }
  sql <- sub(a, "\n  COPY (\n  SELECT * FROM (\n    WITH bp AS (", sql, fixed = TRUE)
  sub(b, "\n  ) fifo_part\n  UNION ALL BY NAME SELECT * FROM nt_pieces\n  ) TO '", sql, fixed = TRUE)
}

# Read the events from the ADOPTED directory while writing everything else into
# the arm's own out_dir. Without this the arm would find no sc_events.parquet in
# a virgin out_dir and re-scan the erc20 parquet from scratch -- hours of work
# to reproduce a file that already exists and must not differ.
f_events <- Sys.getenv("SC_EVENTS_SRC")
if (!nzchar(f_events)) f_events <- file.path(out_dir, "sc_events.parquet")

if (FUND_DEFICIT) {
  # refuse to write the counterfactual over the adopted outputs. Same guard, and
  # the same reason, as build_tokenfix_panel.R's adopted-dir refusal.
  # strip trailing separators BEFORE normalizing: normalizePath() does not
  # collapse them on a path that does not exist yet, so ".../stablecoin_holding/"
  # would compare unequal to ".../stablecoin_holding" and walk straight through
  # the guard into the adopted directory. Caught by the flag fixture.
  .norm <- function(p) normalizePath(sub("[/\\\\]+$", "", p), mustWork = FALSE)
  .adopted <- .norm(file.path(maw_dir, "stablecoin_holding"))
  if (identical(.norm(out_dir), .adopted))
    stop("FUND_DEFICIT=1 but OUT_DIR is the ADOPTED stablecoin_holding directory. ",
         "That would overwrite the published FIFO, its summaries and its chunks. ",
         "Point OUT_DIR at a new directory, e.g. <maw>/stablecoin_holding_fundfix.")
  cat("FUND_DEFICIT=1 -- opening balances topped up to the implied funding deficit;\n",
      "  this is the SEC:6.7 COUNTERFACTUAL ARM, not the adopted FIFO.\n", sep = "")
  cat(sprintf("  events source : %s\n  arm output    : %s\n", f_events, out_dir))
}
f_seg    <- file.path(out_dir, "sc_fifo_segments.parquet")   # legacy single-file layout
seg_dir  <- file.path(out_dir, "sc_fifo_chunks")             # chunked layout (current)
f_weekly <- file.path(out_dir, "sc_weekly_balance.parquet")

con <- dbConnect(duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, sprintf("PRAGMA temp_directory='%s';",
                       Sys.getenv("DUCK_TMP") %||% file.path(Sys.getenv("SCRATCH"), "sc_holding")))
mem <- Sys.getenv("DUCK_MEM"); if (nzchar(mem))
  dbExecute(con, sprintf("PRAGMA memory_limit='%s';", mem))
# DUCK_THREADS (2026-10-05). DuckDB sizes its thread pool from the NODE's core count, not the
# job's allocation, and window operators hold memory per thread: the tail-of-queue run died at
# 41 GB of a 44 GB limit in the deficit window with the default pool. Unset = DuckDB's default,
# exactly as before.
thr <- Sys.getenv("DUCK_THREADS"); if (nzchar(thr))
  dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(thr)))
# not preserving insertion order lets duckdb stream big COPY/CTAS pipelines
# instead of buffering them (row order in our outputs carries no meaning);
# added 2026-07-30 after a 23h stall inside the single-statement FIFO
dbExecute(con, "PRAGMA preserve_insertion_order=false;")
cat(sprintf("duckdb %s | window %s .. %s | week grid %s .. %s\n",
            dbGetQuery(con, "SELECT version() AS v")$v[1], wstart, wend,
            format(g0), format(g1)))

bi <- readRDS(bi_path)
wallets <- tolower(as.character(bi$wallet))
n_bad <- sum(is.na(wallets) | !grepl("^0x[0-9a-f]{40}$", wallets))
if (n_bad > 0) {
  # basic_info carries one NA id (original generator's full outer join
  # artifact; the modeling panel dropped it too -- hence 999 vs 1000)
  cat(sprintf("dropping %d non-address wallet id(s) (NA artifact rows)\n", n_bad))
  wallets <- wallets[!is.na(wallets) & grepl("^0x[0-9a-f]{40}$", wallets)]
}
duckdb_register(con, "wallet_tbl", data.frame(wallet = unique(wallets)), overwrite = TRUE)
cat(sprintf("wallets: %d from %s\n", length(unique(wallets)), bi_path))

# ---- ROSTER FINGERPRINT -----------------------------------------------------
# Added 2026-09-08, when this collector was first pointed at a SECOND roster.
# Two caches in here are keyed on filename and not on the wallet list:
#
#   * sc_events.parquet is skip-if-exists (RECOLLECT=1 forces). Run a new
#     roster into an existing OUT_DIR and the erc20 scan is skipped entirely,
#     so the FIFO is built over the PREVIOUS roster's events. Nothing about the
#     output looks wrong -- it is a complete, well-formed set of pieces for the
#     wrong wallets.
#   * sc_fifo_chunks/fifo_chunk_NNN.parquet are skipped when present, but
#     chunk MEMBERSHIP is split() over the sorted roster, so chunk 001 covers
#     different wallets under a different roster. The init_bal fingerprint
#     below happens to catch this, being roster-dependent -- but it catches it
#     as a side effect, one stage later, and only for wallets holding stock.
#
# So fingerprint the roster itself and treat a change the way REFIFO=1 is
# treated. A separate OUT_DIR per roster is still the right habit; this is what
# makes forgetting it loud instead of silent.
f_rfp <- file.path(out_dir, "sc_roster_fingerprint.txt")
.rt <- tempfile(); writeLines(sort(unique(wallets)), .rt)
rfp_now  <- sprintf("%s %d", unname(tools::md5sum(.rt)), length(unique(wallets)))
unlink(.rt)
rfp_prev <- if (file.exists(f_rfp)) trimws(paste(readLines(f_rfp, warn = FALSE),
                                                 collapse = "")) else NA_character_
if (!is.na(rfp_prev) && !identical(rfp_prev, rfp_now)) {
  cat(sprintf(paste0("ROSTER CHANGED in %s\n  was: %s\n  now: %s\n"),
              out_dir, rfp_prev, rfp_now))
  # Only touch the events file when it actually lives here. SC_EVENTS_SRC
  # points at a deliberately shared scan; deleting someone else's input
  # because our roster moved would be a considerably worse bug than the one
  # this guard exists to prevent.
  if (identical(normalizePath(dirname(f_events), mustWork = FALSE),
                normalizePath(out_dir, mustWork = FALSE))) {
    if (file.exists(f_events)) {
      unlink(f_events)
      cat("  removed sc_events.parquet -- the erc20 scan will re-run for this roster\n")
    }
  } else {
    cat(sprintf(paste0(
      "  NOTE: events come from SC_EVENTS_SRC (%s), which is NOT rewritten here.\n",
      "  Confirm that scan covers this roster's wallets, or the FIFO will be\n",
      "  built over whatever subset it happens to contain.\n"), f_events))
  }
  if (dir.exists(seg_dir)) {
    unlink(seg_dir, recursive = TRUE)
    cat("  cleared sc_fifo_chunks/ -- chunk membership is roster-dependent\n")
  }
  if (file.exists(f_seg)) { unlink(f_seg); cat("  removed legacy sc_fifo_segments.parquet\n") }
} else if (is.na(rfp_prev)) {
  cat(sprintf("roster fingerprint: %s (first run in this OUT_DIR)\n", rfp_now))
}
writeLines(rfp_now, f_rfp)

# ============================================================
# THE STABLECOIN UNIVERSE -- 19 contracts, matching the GLMM panel.
#
# Until 2026-08-06 this was the ORIGINAL SEVEN, while the tokenfix panel that
# every corrected model fit uses carries the EXTENDED set (COIN_SET=extended
# is the collector default and COIN_SUBSET was never set). That left the
# paper's settlement-speed numbers -- total inflow, dwell quantiles,
# same-tx/same-block atomicity -- on a narrower universe than every
# model-based result beside them. Extended here to remove the discrepancy.
#
# Addresses and CANONICAL decimals are the same table tokenfix uses
# (token_scale_probe.R TOK); WETH is deliberately EXCLUDED -- it is in that
# table because it feeds the ETH streams via the wei fold-in, and it is not a
# USD-pegged stablecoin. 19 = 20 contracts minus WETH.
#
# Matching is by CONTRACT ADDRESS, never by symbol: the extract holds
# thousands of scam clones ("Tetner USD", USDC at non-canonical addresses).
#
# Depegged/wound-down coins (MIM, DOLA, USDD, GHO, BUSD) are KEPT on purpose.
# Filtering on peg performance selects on the outcome and would delete the
# stress episodes the Terra/FTX/USDC-depeg analysis targets.
# ============================================================
SC_COINS <- data.frame(
  symbol = c("USDC","USDT","DAI","BUSD","TUSD","GUSD","FRAX",
             "USDP","sUSD","crvUSD","USDe","LUSD","PYUSD","MIM","DOLA",
             "GHO","alUSD","USDD","FDUSD"),
  token_address = c(
    "0xa0b86991c6218b36c1d19d4a2e9eb0ce3606eb48",
    "0xdac17f958d2ee523a2206206994597c13d831ec7",
    "0x6b175474e89094c44da98b954eedeac495271d0f",
    "0x4fabb145d64652a948d72533023f6e7a623c7c53",
    "0x0000000000085d4780b73119b644ae5ecd22b376",
    "0x056fd409e1d7a124bd7017459dfea2f387b6d5cd",
    "0x853d955acef822db058eb8505911ed77f175b99e",
    "0x8e870d67f660d95d5be530380d0ec0bd388289e1",
    "0x57ab1ec28d129707052df4df418d58a2d46d5f51",
    "0xf939e0a03fb07f59a73314e73794be0e57ac1b4e",
    "0x4c9edd5852cd905f086c759e8383e09bff1e68b3",
    "0x5f98805a4e8be255a32880fdec7f6728c6568ba0",
    "0x6c3ea9036406852006290770bedfcaba0e23a0e8",
    "0x99d8a9c45b2eca8864373a26d1459e3dff1e17f3",
    "0x865377367054516e17014ccded1e7d814edc9ce4",
    "0x40d16fc0246ad3160ccc09b8d0d3a2cd28ae6c2f",
    "0xbc6da0fe9ad5f3b0d58160288917aa56653660e9",
    "0x0c10bf8fcb7bf5412187a595ab97a3609160b5c6",
    "0xc5f0f7b66764f6ec8c8dff7ba683102295e16409"),
  decimals = c(6, 6, 18, 18, 18, 2, 18,
               18, 18, 18, 18, 18, 6, 18, 18, 18, 18, 18, 18),
  stringsAsFactors = FALSE)
stopifnot(nrow(SC_COINS) == 19L, !anyDuplicated(tolower(SC_COINS$token_address)))

# Cross-check against tokenfix's conventions CSV when it is in the job dir --
# that file is the probe's own output, so a mismatch means this table and the
# panel's have drifted apart, which is exactly the discrepancy being removed.
conv_path <- Sys.getenv("TOKEN_CONVENTIONS_CSV")
if (!nzchar(conv_path)) conv_path <- "token_scale_conventions.csv"
if (file.exists(conv_path)) {
  cv <- tryCatch(utils::read.csv(conv_path, stringsAsFactors = FALSE,
                                 colClasses = "character"), error = function(e) NULL)
  if (!is.null(cv) && all(c("symbol", "token_address") %in% names(cv))) {
    cv_sc <- cv[!toupper(cv$symbol) %in% "WETH", ]
    a_here <- sort(tolower(SC_COINS$token_address))
    a_conv <- sort(unique(tolower(cv_sc$token_address)))
    if (!identical(a_here, a_conv)) {
      cat("WARNING: this coin table and", conv_path, "disagree.\n")
      cat("  only here:", paste(setdiff(a_here, a_conv), collapse = " "), "\n")
      cat("  only in conventions:", paste(setdiff(a_conv, a_here), collapse = " "), "\n")
      cat("  -> the sc_holding universe has drifted from the panel's. Reconcile before use.\n")
    } else stamp(sprintf("coin table matches %s (%d stablecoin contracts)",
                         basename(conv_path), nrow(SC_COINS)))
  }
}

coins_cte <- sprintf("coins(symbol, token_address, decimals) AS (\n  VALUES\n%s\n)",
  paste(sprintf("    ('%s', '%s', %d)", SC_COINS$symbol,
                SC_COINS$token_address, SC_COINS$decimals), collapse = ",\n"))
cat(sprintf("stablecoin universe: %d contracts (%s)\n",
            nrow(SC_COINS), paste(SC_COINS$symbol, collapse = ", ")))

# ============================================================
# step 1: event-level stablecoin transfers touching the panel wallets
# (full history through WEND; pre-WSTART rows feed the initial balances).
# tx_hash / block_num are carried along IF the erc20 parquet has such
# columns (schema-introspected) -- they feed the atomicity analysis
# (same-transaction / same-block matched volume). An sc_events.parquet
# collected by an older version lacks them; RECOLLECT=1 regenerates.
# ============================================================
erc_file1 <- Sys.glob(erc_probe_glob)[1]
hash_col <- block_col <- NA_character_
if (!is.na(erc_file1)) {
  esch <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", erc_file1))
  ecl  <- tolower(esch$column_name)
  hash_col  <- esch$column_name[ecl %in% c("tx_hash", "transaction_hash", "hash")][1]
  block_col <- esch$column_name[ecl %in% c("block_number", "block_num", "blockno", "block")][1]
}
cat(sprintf("erc20 schema: tx-hash col = %s | block col = %s\n",
            hash_col %||% "ABSENT", block_col %||% "ABSENT"))
# on the copy a missing column is a wrong path or a wrong file, not an old extract: without it same_tx
# goes NULL and same_block falls back to timestamp equality, which moves the atomicity tables silently
if (!identical(SRC_KIND, "raw") && (is.na(hash_col) || is.na(block_col)))
  stop("the ERC-20 copy's schema probe (", if (is.na(erc_file1)) "no file matched" else erc_file1,
       ") found no tx-hash or no block column")
if (!is.na(hash_col)) {
  hash_expr <- sprintf("lower(CAST(e.%s AS VARCHAR))", hash_col)
} else {
  hash_expr <- "CAST(NULL AS VARCHAR)"
}
if (!is.na(block_col)) {
  block_expr <- sprintf("CAST(e.%s AS BIGINT)", block_col)
} else {
  block_expr <- "CAST(NULL AS BIGINT)"
}

events_rescanned <- FALSE
# SC_EVENTS_SRC pointing at ANOTHER directory makes the events a shared, read-only input (the FUND_DEFICIT
# arm reads the collect's). Nothing below may rewrite it: a re-scan from here would overwrite the collect's
# events with whatever ERC20_SOURCE this run carries (note C, 2026-10-06).
events_local <- identical(normalizePath(dirname(f_events), mustWork = FALSE), normalizePath(out_dir, mustWork = FALSE))
# which extract the events file was built from, beside it; a file with no marker predates the switch (raw)
f_evsrc <- file.path(dirname(f_events), "sc_events_source.txt")
src_prev <- if (file.exists(f_evsrc)) trimws(paste(readLines(f_evsrc, warn = FALSE), collapse = "")) else "raw|"
if (file.exists(f_events) && !identical(src_prev, src_now)) {
  if (!events_local)
    stop(sprintf("the shared events file %s was built from '%s'; this run reads '%s' -- refusing to mix them", f_events, src_prev, src_now))
  cat(sprintf("EXTRACT CHANGED for %s\n  was: %s\n  now: %s\n", f_events, src_prev, src_now))
  unlink(f_events); cat("  removed sc_events.parquet -- the scan re-runs on this extract\n")
  if (dir.exists(seg_dir)) { unlink(seg_dir, recursive = TRUE); cat("  cleared sc_fifo_chunks/\n") }
  if (file.exists(f_seg)) { unlink(f_seg); cat("  removed legacy sc_fifo_segments.parquet\n") }
}
scan_events <- function() {
  if (!events_local)
    stop("the events are SC_EVENTS_SRC (", f_events, "), a shared read-only input -- this run may not re-scan them")
  stamp(sprintf("step 1: scanning erc20 parquet for the %d stablecoins x %d wallets (corrected raw_value ingestion) ...",
                length(unique(toupper(SC_COINS$symbol))), length(unique(wallets))))
  events_rescanned <<- TRUE
  # raw_value is the on-chain base-unit integer, populated for EVERY token;
  # canonical decimals come from the coins CTE. TRY_CAST to DOUBLE, not
  # DECIMAL(38,0): the VARCHAR->HUGEINT parse cost tokenfix 5h43m vs 25min,
  # and the DOUBLE parse is correctly rounded (~1e-16 relative).
  dbExecute(con, sprintf("
  COPY (
    WITH %s,
    raw AS (
      SELECT
        CAST(e.block_timestamp AS TIMESTAMP) AS ts,
        lower(e.erc20_from) AS from_wallet,
        lower(e.erc20_to)   AS to_wallet,
        c.symbol,
        TRY_CAST(e.raw_value AS DOUBLE) / POWER(10.0, c.decimals) AS amount,
        %s AS tx_hash,
        %s AS block_num
      FROM %s e
      JOIN coins c ON lower(e.token_address) = c.token_address
      WHERE COALESCE(TRY_CAST(e.raw_value AS DOUBLE), 0) > 0
        AND e.block_timestamp < TIMESTAMP '%s'
        AND lower(e.erc20_from) <> lower(e.erc20_to)
        AND (lower(e.erc20_from) IN (SELECT wallet FROM wallet_tbl)
          OR lower(e.erc20_to)   IN (SELECT wallet FROM wallet_tbl))
    )
    SELECT to_wallet AS wallet, symbol, ts, amount, 1 AS dir, tx_hash, block_num
    FROM raw WHERE to_wallet IN (SELECT wallet FROM wallet_tbl)
    UNION ALL
    SELECT from_wallet AS wallet, symbol, ts, amount, -1 AS dir, tx_hash, block_num
    FROM raw WHERE from_wallet IN (SELECT wallet FROM wallet_tbl)
  ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)",
    coins_cte, hash_expr, block_expr, ERC_REL, wend, paste0(f_events, ".tmp")))
  if (file.exists(f_events)) unlink(f_events)
  file.rename(paste0(f_events, ".tmp"), f_events)
  writeLines(src_now, f_evsrc)
  stamp("step 1: wrote sc_events.parquet")
}
need_scan <- TRUE
if (file.exists(f_events) && Sys.getenv("RECOLLECT") != "1") {
  if (parquet_ok(f_events)) {
    need_scan <- FALSE
    stamp(sprintf("step 1: %s exists, skipping the erc20 scan (RECOLLECT=1 forces)",
                  basename(f_events)))
  } else quarantine(f_events, "sc_events.parquet")
}
if (need_scan) scan_events()
dbExecute(con, sprintf(
  "CREATE OR REPLACE VIEW ev AS SELECT * FROM read_parquet('%s')", f_events))
# an events parquet from the pre-atomicity version lacks the hash/block
# columns. If the erc20 parquet HAS them, re-scan once automatically (the
# atomicity same-tx test needs real hashes); only if the parquet itself
# lacks them do we pad with NULLs and degrade gracefully.
ev_cols <- tolower(dbGetQuery(con, "DESCRIBE ev")$column_name)
if (!all(c("tx_hash", "block_num") %in% ev_cols)) {
  if (!is.na(hash_col) || !is.na(block_col)) {
    stamp("step 1: sc_events.parquet predates the atomicity columns and the erc20 parquet has them -- re-scanning once to capture tx hashes")
    scan_events()
    dbExecute(con, sprintf(
      "CREATE OR REPLACE VIEW ev AS SELECT * FROM read_parquet('%s')", f_events))
  } else {
    cat("NOTE: neither sc_events.parquet nor the erc20 parquet carries tx hashes;",
        "padding with NULLs (same-tx atomicity will be unavailable)\n")
    dbExecute(con, sprintf(
      "CREATE OR REPLACE VIEW ev AS
       SELECT *, CAST(NULL AS VARCHAR) AS tx_hash, CAST(NULL AS BIGINT) AS block_num
       FROM read_parquet('%s')", f_events))
  }
}
# INGESTION SELF-HEAL (2026-08-03): an events parquet written by the
# pre-fix AMOUNT-based version carries the double-divide + NULL token drop.
# USDC is the decisive fingerprint: the extract holds ~66.5M panel-touching
# USDC legs, but the legacy path dropped every one (NULL amount), so a
# legacy file has ZERO USDC rows while any corrected scan has millions.
# Re-scan once; the FIFO wipe below follows automatically.
if (!events_rescanned) {
  n_usdc <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM ev WHERE symbol = 'USDC'")$n
  if (n_usdc == 0) {
    stamp(paste("step 1: sc_events.parquet has NO USDC rows -> written by the",
                "legacy amount-based ingestion (USDT at 1e-6 scale, 5 tokens",
                "dropped) -- re-scanning once under the corrected raw_value rule"))
    scan_events()
    dbExecute(con, sprintf(
      "CREATE OR REPLACE VIEW ev AS SELECT * FROM read_parquet('%s')", f_events))
  }
}

# COIN-SET SELF-HEAL (2026-08-06): the universe widened from the original 7 to
# 19 to match the GLMM panel. An sc_events.parquet collected under the narrower
# set must be re-scanned, or every downstream number would silently stay
# 7-coin while claiming 19.
#
# Detection uses a sidecar marker rather than "is symbol X missing?", because a
# genuinely-collected coin can legitimately have zero rows among these wallets
# (FDUSD has ~20k legs in the whole extract) -- absence would then trigger a
# re-scan on every run and never converge. The marker records the universe the
# file was built under; a missing marker is treated as pre-extension.
# beside the events it describes: an arm reading SC_EVENTS_SRC checks the collect's own marker instead of
# finding none in its fresh directory and re-scanning (which scan_events() now refuses)
f_coinset <- file.path(dirname(f_events), "sc_events_coinset.txt")
coinset_now <- paste(sort(toupper(SC_COINS$symbol)), collapse = ",")
if (!events_rescanned) {
  coinset_prev <- if (file.exists(f_coinset))
    paste(readLines(f_coinset, warn = FALSE), collapse = "") else NA_character_
  if (is.na(coinset_prev) || !identical(coinset_prev, coinset_now)) {
    have <- dbGetQuery(con, "SELECT DISTINCT symbol FROM ev")$symbol
    missing <- setdiff(toupper(SC_COINS$symbol), toupper(have))
    stamp(sprintf("step 1: coin-set marker %s -- events file was built under a DIFFERENT universe",
                  if (is.na(coinset_prev)) "ABSENT" else "differs"))
    cat(sprintf("  now: %d contracts | not present in the events file: %s\n",
                nrow(SC_COINS),
                if (length(missing)) paste(missing, collapse = ", ") else "(none)"))
    if (length(missing)) {
      stamp("  -> re-scanning once under the 19-contract universe (FIFO chunks are wiped below)")
      scan_events()
      dbExecute(con, sprintf(
        "CREATE OR REPLACE VIEW ev AS SELECT * FROM read_parquet('%s')", f_events))
    } else {
      stamp("  -> every contract already present; keeping the events file and stamping the marker")
    }
  }
}
if (events_local) writeLines(coinset_now, f_coinset)

n_ev <- dbGetQuery(con, sprintf("
  SELECT COUNT(*) AS n,
         COUNT(*) FILTER (WHERE ts <  TIMESTAMP '%s') AS n_pre,
         COUNT(*) FILTER (WHERE ts >= TIMESTAMP '%s') AS n_win
  FROM ev", wstart, wstart))
cat(sprintf("events: %.0f total (%.0f pre-window, %.0f in-window)\n",
            n_ev$n, n_ev$n_pre, n_ev$n_win))

if (nzchar(NETTING)) {
  # each block's NET flow per wallet x token, as one signed leg: the running balance over these rows is the balance
  # after each block, so the deficit's low point is taken after the block's own inflows have netted its outflows
  dbExecute(con, "
  CREATE OR REPLACE VIEW ev_net_blk AS
  SELECT wallet, symbol, ts, 1 AS dir, SUM(dir * amount) AS amount, CAST(NULL AS VARCHAR) AS tx_hash
  FROM ev GROUP BY wallet, symbol, ts")
  # a leg without a hash would be pooled with every other hashless leg of its block as ONE transaction
  if (NETTING == "tx_block") {
    n_nohash <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM ev WHERE ts >= TIMESTAMP '%s' AND tx_hash IS NULL", wstart))$n
    if (n_nohash > 0) stop(sprintf("NETTING=tx_block needs a transaction hash on every in-window leg; %.0f have none", n_nohash))
  }
}

# ============================================================
# step 2: initial balances + dense weekly balance panel
# ============================================================
stamp("step 2: initial balances and weekly balance panel ...")
dbExecute(con, sprintf("
CREATE OR REPLACE TEMP TABLE init_bal AS
SELECT wallet, symbol,
       SUM(dir * amount)              AS init_raw,
       GREATEST(SUM(dir * amount), 0) AS init_used
FROM ev WHERE ts < TIMESTAMP '%s'
GROUP BY 1, 2", wstart))

if (FUND_DEFICIT) {
  # Top each wallet x coin's opening stock up by its in-window funding deficit:
  # the deepest the running balance ever goes below zero when started from the
  # adopted init_used. Same running-balance construction as diagnose_anomalous.R
  # (ORDER BY ts, dir, tx_hash), so the two agree by inspection rather than by
  # coincidence. deficit >= 0 always, so a wallet that never went short is
  # untouched and its slices are identical to the adopted run.
  stamp("FUND_DEFICIT: computing per wallet x coin funding deficits ...")
  dbExecute(con, net_balance(sprintf("
  CREATE OR REPLACE TEMP TABLE fund_def AS
  WITH run AS (
    SELECT e.wallet, e.symbol,
           COALESCE(i.init_used, 0)
             + SUM(e.dir * e.amount) OVER (PARTITION BY e.wallet, e.symbol
                 ORDER BY e.ts, e.dir, e.tx_hash
                 ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS bal
    FROM ev e LEFT JOIN init_bal i USING (wallet, symbol)
    WHERE e.ts >= TIMESTAMP '%s'
  )
  SELECT wallet, symbol, GREATEST(0, -MIN(bal)) AS deficit
  FROM run GROUP BY 1, 2", wstart)))

  fd <- dbGetQuery(con, "
    SELECT COUNT(*) FILTER (WHERE deficit > 0) AS n_short,
           COUNT(*) AS n_pairs, SUM(deficit) AS tot_deficit FROM fund_def")
  # FULL OUTER JOIN, not `FROM init_bal b LEFT JOIN fund_def d` (the 2026-08-21
  # defect). init_bal is keyed on PRE-window events and fund_def on IN-window
  # events, and those key sets barely overlap: the window opens at wstart and
  # most of the 19 contracts did not exist before it, so the 08-21 run had 210
  # init_bal pairs against 3212 fund_def pairs. Driving the join from init_bal
  # dropped every short pair with no pre-window row -- 2194 pairs needed
  # 3.40649e10 and 6.93812e8 (2.04%) landed. Those are exactly the pairs that
  # need it most: with no pre-window row the FIFO opens them at
  # COALESCE(init_used, 0) = 0. Key on the UNION of both sides; a pair absent
  # from init_bal opens at 0 and is topped up to its deficit.
  dbExecute(con, "
  CREATE OR REPLACE TEMP TABLE init_bal_fx AS
  SELECT COALESCE(b.wallet, d.wallet)  AS wallet,
         COALESCE(b.symbol, d.symbol)  AS symbol,
         COALESCE(b.init_raw, 0)       AS init_raw,
         COALESCE(b.init_used, 0) + COALESCE(d.deficit, 0) AS init_used,
         COALESCE(b.init_used, 0)      AS init_used_adopted,
         COALESCE(d.deficit, 0)        AS deficit_added
  FROM init_bal b FULL OUTER JOIN fund_def d USING (wallet, symbol)")
  # Via an intermediate name, NOT `CREATE OR REPLACE TABLE init_bal AS SELECT
  # ... FROM init_bal`. A self-referencing CTAS is undefined-ish: whether the
  # source is materialised before the target is dropped is an implementation
  # detail, and if it is not, the top-up silently becomes a no-op -- which is
  # indistinguishable from "the deficit was zero" and is a live candidate for
  # why the 2026-08-21 run came back with the anomaly essentially unchanged.
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE init_bal AS SELECT * FROM init_bal_fx")

  # ---- CROSS-TABLE coverage check -----------------------------------------
  # The old check compared SUM(deficit_added) against
  # SUM(init_used - init_used_adopted) WITHIN init_bal, where deficit_added had
  # been DEFINED as that difference three lines earlier. It is an identity: it
  # passed at 6.93812e8 == 6.93812e8 while 3.33711e10 was missing. A check must
  # read the SOURCE table, so compare init_bal against fund_def -- and count the
  # dropped keys, because a total can be dominated by a few large pairs while
  # thousands of small ones vanish (trap: the COUNT is the discriminator).
  .cov <- dbGetQuery(con, "
    SELECT (SELECT COUNT(*) FROM fund_def d WHERE d.deficit > 0
              AND NOT EXISTS (SELECT 1 FROM init_bal b
                              WHERE b.wallet = d.wallet AND b.symbol = d.symbol))
                                                                     AS n_missing,
           (SELECT COALESCE(SUM(deficit), 0) FROM fund_def)           AS required,
           (SELECT COALESCE(SUM(init_used - init_used_adopted), 0)
              FROM init_bal)                                         AS applied,
           (SELECT COUNT(*) FROM init_bal)                           AS n_rows")
  # COALESCE, not bare SUM: an empty side returns NULL -> NA, and `if (NA)`
  # below would raise a missing-value error instead of the intended refusal.
  .gap <- abs(.cov$applied - .cov$required)
  if (.cov$n_missing > 0 || .gap > 1e-9 * max(.cov$required, 1))
    stop(sprintf(paste0("FUND_DEFICIT: the top-up did not fully land. %d short ",
         "wallet-coin pair(s) from fund_def have NO row in init_bal, and %.6g of ",
         "%.6g required was applied (gap %.6g). Every short pair must carry its ",
         "deficit or the arm's premise is false before the FIFO even starts."),
         as.integer(.cov$n_missing), .cov$applied, .cov$required, .gap))
  cat(sprintf("FUND_DEFICIT: top-up landed in full (%.6g of %.6g required, over %d pairs; 0 pairs dropped)\n",
              .cov$applied, .cov$required, as.integer(.cov$n_rows)))

  # ---- PREMISE ASSERTION, at the point the top-up is created ---------------
  # bal(t) >= 0 for all t is the arm's entire licence. Assert it HERE, in
  # seconds, instead of inferring it from anomalous mass in step 5 after a
  # 13-minute run and a queue wait. The tolerance is RELATIVE to each pair's own
  # in-window flow: amounts span 1e3-1e9, so an absolute bound either passes
  # everything or trips on float dust.
  .prem <- dbGetQuery(con, net_balance(sprintf("
  WITH run AS (
    SELECT e.wallet, e.symbol,
           COALESCE(i.init_used, 0)
             + SUM(e.dir * e.amount) OVER (PARTITION BY e.wallet, e.symbol
                 ORDER BY e.ts, e.dir, e.tx_hash
                 ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS bal
    FROM ev e LEFT JOIN init_bal i USING (wallet, symbol)
    WHERE e.ts >= TIMESTAMP '%1$s'
  ),
  mb AS (SELECT wallet, symbol, MIN(bal) AS min_bal FROM run GROUP BY 1, 2),
  sc AS (SELECT wallet, symbol, SUM(amount) AS flow FROM ev
         WHERE ts >= TIMESTAMP '%1$s' GROUP BY 1, 2)
  SELECT COUNT(*) AS n_pairs,
         COUNT(*) FILTER (WHERE mb.min_bal < -1e-9 * GREATEST(sc.flow, 1)) AS n_viol,
         MIN(mb.min_bal) AS worst_abs,
         MIN(mb.min_bal / GREATEST(sc.flow, 1)) AS worst_rel
  FROM mb JOIN sc USING (wallet, symbol)", wstart)))
  if (.prem$n_viol > 0)
    stop(sprintf(paste0("FUND_DEFICIT: the topped-up running balance still goes ",
         "NEGATIVE on %d of %d wallet-coin pairs (worst %.6g absolute, %.3g ",
         "relative to pair flow). bal(t) >= 0 is what makes a backward match ",
         "impossible; without it the FIFO will produce anomalous_negative mass ",
         "and the arm is void. Do not run the FIFO."),
         as.integer(.prem$n_viol), as.integer(.prem$n_pairs),
         .prem$worst_abs, .prem$worst_rel))
  cat(sprintf("FUND_DEFICIT: premise holds -- bal(t) >= 0 on all %d pairs (worst %.3g relative)\n",
              as.integer(.prem$n_pairs), .prem$worst_rel))
  dbExecute(con, sprintf(
    "COPY (SELECT * FROM init_bal ORDER BY wallet, symbol)
     TO '%s' (HEADER, DELIMITER ',')",
    file.path(out_dir, "sc_init_balance_fundfix.csv")))
  # "required", never "added": the 08-21 log printed this total as "added" next
  # to an applied figure 49x smaller and the contradiction sat there unread.
  cat(sprintf("FUND_DEFICIT: %d of %d wallet-coin pairs were short; %.6g required\n",
              as.integer(fd$n_short), as.integer(fd$n_pairs), fd$tot_deficit))
  cat("  the running balance is non-negative throughout -- checked above against\n",
      "  fund_def (coverage) and recomputed per pair (premise), not assumed from\n",
      "  the algebra. anomalous_negative mass MUST therefore be 0 after step 3.\n", sep = "")
}
dbExecute(con, sprintf(
  "COPY (SELECT * FROM init_bal ORDER BY wallet, symbol)
   TO '%s' (HEADER, DELIMITER ',')", file.path(out_dir, "sc_init_balance.csv")))
ib <- dbGetQuery(con, "
  SELECT COUNT(*) AS n_pairs,
         COUNT(*) FILTER (WHERE init_raw < 0) AS n_neg,
         SUM(init_used) AS tot_used,
         SUM(CASE WHEN init_raw < 0 THEN -init_raw ELSE 0 END) AS tot_clipped
  FROM init_bal")
cat(sprintf("initial balances: %d wallet-coin pairs, %d negative (clipped %.3g total; %.3g carried in)\n",
            as.integer(ib$n_pairs), as.integer(ib$n_neg), ib$tot_clipped, ib$tot_used))

dbExecute(con, sprintf("
CREATE OR REPLACE TEMP TABLE weekly AS
WITH weeks AS (
  SELECT CAST(generate_series AS DATE) AS week
  FROM generate_series(TIMESTAMP '%s', TIMESTAMP '%s', INTERVAL 7 DAY)
),
wk_flow AS (
  SELECT wallet, CAST(DATE_TRUNC('week', ts) AS DATE) AS week,
         SUM(CASE WHEN dir =  1 THEN amount ELSE 0 END) AS sc_inflow,
         SUM(CASE WHEN dir = -1 THEN amount ELSE 0 END) AS sc_outflow
  FROM ev WHERE ts >= TIMESTAMP '%s'
  GROUP BY 1, 2
),
w_init AS (SELECT wallet, SUM(init_raw) AS init_raw FROM init_bal GROUP BY 1)
SELECT w.wallet, k.week,
       COALESCE(f.sc_inflow, 0)  AS sc_inflow,
       COALESCE(f.sc_outflow, 0) AS sc_outflow,
       COALESCE(i.init_raw, 0)
         + SUM(COALESCE(f.sc_inflow, 0) - COALESCE(f.sc_outflow, 0))
           OVER (PARTITION BY w.wallet ORDER BY k.week
                 ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS end_balance
FROM wallet_tbl w
CROSS JOIN weeks k
LEFT JOIN wk_flow f ON f.wallet = w.wallet AND f.week = k.week
LEFT JOIN w_init i  ON i.wallet = w.wallet", format(g0), format(g1), wstart))
dbExecute(con, sprintf(
  "COPY (SELECT * FROM weekly ORDER BY wallet, week)
   TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", f_weekly))

dbExecute(con, "
CREATE OR REPLACE TEMP TABLE bal_summary AS
SELECT wallet,
       quantile_cont(end_balance, 0.5) AS bal_p50,
       quantile_cont(end_balance, 0.9) AS bal_p90,
       MAX(end_balance)                AS bal_max,
       arg_max(end_balance, week)      AS bal_final,
       COUNT(*) FILTER (WHERE end_balance < 0) AS n_neg_weeks,
       quantile_cont(sc_inflow + sc_outflow, 0.5)
         FILTER (WHERE sc_inflow + sc_outflow > 0) AS thru_p50_active,
       COUNT(*) FILTER (WHERE sc_inflow + sc_outflow > 0) AS n_active_weeks
FROM weekly GROUP BY wallet")
stamp("step 2: wrote sc_weekly_balance.parquet + sc_init_balance.csv")

# ============================================================
# step 3: FIFO matching on cumulative-amount axes
# ============================================================
# CHUNKED BY WALLET (2026-07-30, after the single-statement version sat 23h
# silent in one giant window/join pipeline): FIFO partitions are (wallet,
# symbol), so a wallet-chunked run is EXACT. Each chunk builds its own
# positions + segments over ~1/FIFO_CHUNKS of the wallets, writes
# tmp -> rename (kill-safe), and is skip-if-exists (resumable across
# resubmits, with a timestamped line per chunk). The SQL inside is byte-wise
# the validated single-shot pipeline plus a chunk_wallets filter --
# test_fifo_oracle.py mirrors the single-chunk case.
# any event re-scan (RECOLLECT, quarantine, hash upgrade, ingestion
# upgrade) changes the amounts the FIFO consumed -- resuming stale chunks
# would silently mix scales. Wipe and redo; the chunked FIFO is fast since
# the 2026-08-01 hash-join fix.
if (events_rescanned) {
  if (file.exists(f_seg)) { unlink(f_seg); stamp("events re-scanned: removed stale legacy sc_fifo_segments.parquet") }
  if (dir.exists(seg_dir)) { unlink(seg_dir, recursive = TRUE); stamp("events re-scanned: cleared stale sc_fifo_chunks/") }
}
if (Sys.getenv("REFIFO") == "1") {
  if (file.exists(f_seg)) { unlink(f_seg); stamp("REFIFO=1: removed legacy sc_fifo_segments.parquet") }
  if (dir.exists(seg_dir)) { unlink(seg_dir, recursive = TRUE); stamp("REFIFO=1: cleared sc_fifo_chunks/") }
}
# ---- init_bal fingerprint: the chunk cache MUST key on the opening stock ----
# in_pos below reads `FROM init_bal WHERE init_used > 0`, so init_bal is a FIFO
# input -- and until 2026-08-21 the only wipe triggers were events_rescanned and
# REFIFO, neither of which fires for the FUND_DEFICIT arm (it reuses the adopted
# sc_events.parquet precisely to avoid a re-scan). The cache key ignored the one
# input the arm varies: the 08-21 run skipped all 20 chunks in 0 seconds, replayed
# the previous run's segments, and reported an "unchanged" anomalous mass that was
# simply the same computation. Fingerprint what in_pos actually consumes.
#
# Marker semantics are deliberately asymmetric, because a false wipe of the
# ADOPTED chunks costs hours while a false wipe of an arm's costs minutes:
#   absent + adopted -> keep (those chunks are the published FIFO), stamp it
#   absent + arm     -> WIPE (they can only predate this fingerprint, i.e. the
#                       broken top-up)
#   present, differs -> WIPE      present, same -> keep
#
# printf('%.12e'), NOT CAST(... AS VARCHAR): init_used is a floating-point
# GROUP BY sum and `preserve_insertion_order=false` lets duckdb stream the
# aggregation in whatever order it likes, so the low bits are not reproducible
# run to run. Hashing the full representation would wipe the ADOPTED chunks --
# hours -- over 1e-16 of relative noise. 12 significant digits is deaf to
# reassociation and still catches any change that could move a FIFO match.
f_ibfp <- file.path(out_dir, "sc_fifo_initbal.txt")
ib_fp  <- dbGetQuery(con, "
  SELECT md5(COALESCE(string_agg(wallet || '|' || symbol || '|' ||
                                 printf('%.12e', init_used), ','
                                 ORDER BY wallet, symbol), '')) AS h,
         COUNT(*) AS n, COALESCE(SUM(init_used), 0) AS tot
  FROM init_bal WHERE init_used > 0")
ib_fp_now  <- sprintf("%s %d %.12e", ib_fp$h, as.integer(ib_fp$n), ib_fp$tot)
ib_fp_prev <- if (file.exists(f_ibfp)) trimws(paste(readLines(f_ibfp, warn = FALSE),
                                                    collapse = "")) else NA_character_
ib_stale <- if (is.na(ib_fp_prev)) FUND_DEFICIT else !identical(ib_fp_prev, ib_fp_now)
if (ib_stale && dir.exists(seg_dir)) {
  stamp(sprintf("init_bal fingerprint %s -- clearing sc_fifo_chunks/ (opening stock is a FIFO input)",
                if (is.na(ib_fp_prev)) "ABSENT under FUND_DEFICIT" else "CHANGED"))
  cat(sprintf("  was: %s\n  now: %s\n",
              if (is.na(ib_fp_prev)) "(no marker)" else ib_fp_prev, ib_fp_now))
  unlink(seg_dir, recursive = TRUE)
  if (file.exists(f_seg)) { unlink(f_seg); stamp("  also removed legacy sc_fifo_segments.parquet") }
}
writeLines(ib_fp_now, f_ibfp)
# ---- the matching rule is a FIFO input too (v27) -------------------------------------------------------------------
# A resumed chunk written under the other rule would be a complete, well-formed set of pieces for the wrong rule. The
# marker exists only for netted chunks, so an adopted run's directory is untouched: no marker = adopted chunks.
f_rule <- file.path(out_dir, "sc_fifo_rule.txt")
rule_prev <- if (file.exists(f_rule)) trimws(paste(readLines(f_rule, warn = FALSE), collapse = "")) else "adopted"
rule_now <- if (nzchar(NETTING)) paste0("netting=", NETTING) else "adopted"
if (!identical(rule_prev, rule_now)) {
  if (dir.exists(seg_dir)) { unlink(seg_dir, recursive = TRUE); stamp(sprintf("matching rule %s -> %s: cleared sc_fifo_chunks/", rule_prev, rule_now)) }
  if (file.exists(f_seg)) { unlink(f_seg); stamp("  also removed legacy sc_fifo_segments.parquet") }
}
if (nzchar(NETTING)) writeLines(rule_now, f_rule) else if (file.exists(f_rule)) unlink(f_rule)
if (file.exists(f_seg) && !parquet_ok(f_seg))
  quarantine(f_seg, "legacy sc_fifo_segments.parquet")
if (file.exists(f_seg)) {
  stamp("step 3: legacy single-file sc_fifo_segments.parquet found and readable -- using it (REFIFO=1 to redo chunked)")
  seg_src <- f_seg
} else {
  dir.create(seg_dir, showWarnings = FALSE)
  n_chunks <- max(1L, as.integer(Sys.getenv("FIFO_CHUNKS", "20")))
  wl  <- sort(unique(wallets))
  grp <- split(wl, ceiling(seq_along(wl) / ceiling(length(wl) / n_chunks)))
  stamp(sprintf("step 3: FIFO over %d wallet-chunks (done chunks skipped) ...", length(grp)))
  for (ci in seq_along(grp)) {
  f_ci <- file.path(seg_dir, sprintf("fifo_chunk_%03d.parquet", ci))
  if (file.exists(f_ci)) {
    stamp(sprintf("step 3: chunk %d/%d already on disk, skipping", ci, length(grp)))
    next
  }
  duckdb_register(con, "chunk_wallets", data.frame(wallet = grp[[ci]]), overwrite = TRUE)
  if (nzchar(NETTING)) {
    # ---- the rule's steps (a) and (b), and the net legs (c)-(d) run on ----------------------------------------------
    # per transaction: its inflow and outflow; (a) matches min(in, out) inside it (tx_block only)
    stamp(sprintf("step 3: chunk %d/%d -- within-block netting (%s) ...", ci, length(grp), NETTING))
    m_tx <- if (NETTING == "tx_block") "LEAST(in_tx, out_tx)" else "CAST(0 AS DOUBLE)"
    dbExecute(con, sprintf("
  CREATE OR REPLACE TEMP TABLE nt_tx AS
  SELECT wallet, symbol, ts, %s AS txk,
         SUM(CASE WHEN dir =  1 THEN amount ELSE 0 END) AS in_tx,
         SUM(CASE WHEN dir = -1 THEN amount ELSE 0 END) AS out_tx,
         MIN(block_num) AS block_num
  FROM ev WHERE ts >= TIMESTAMP '%s' AND wallet IN (SELECT wallet FROM chunk_wallets)
  GROUP BY 1, 2, 3, 4", if (NETTING == "tx_block") "tx_hash" else "CAST(NULL AS VARCHAR)", wstart))
    # per block: what (a) left on each side; (b) matches min(remaining in, remaining out) inside the block. Each
    # transaction's remainder is taken before summing, so a side (a) used up is exactly 0, not a float difference.
    dbExecute(con, sprintf("
  CREATE OR REPLACE TEMP TABLE nt_blk AS
  SELECT wallet, symbol, ts, MIN(block_num) AS block_num,
         SUM(in_tx - m_tx) AS in_rem, SUM(out_tx - m_tx) AS out_rem
  FROM (SELECT *, %s AS m_tx FROM nt_tx) GROUP BY 1, 2, 3", m_tx))
    # (c)-(d): ONE net leg per wallet x token x block, keyed by its block -- a non-NULL key that no leg of another
    # block shares, so a FIFO piece is never same-tx or same-block (it joins different blocks)
    dbExecute(con, "
  CREATE OR REPLACE TEMP TABLE nt_legs AS
  SELECT wallet, symbol, ts, in_rem - LEAST(in_rem, out_rem) AS amount, 1 AS dir,
         'net@' || CAST(ts AS VARCHAR) AS tx_hash, block_num
  FROM nt_blk WHERE in_rem - LEAST(in_rem, out_rem) > 0
  UNION ALL
  SELECT wallet, symbol, ts, out_rem - LEAST(in_rem, out_rem), -1, 'net@' || CAST(ts AS VARCHAR), block_num
  FROM nt_blk WHERE out_rem - LEAST(in_rem, out_rem) > 0")
    # the duration-0 pieces of (a) and (b), in the chunk schema (class matched, never the opening stock)
    dbExecute(con, sprintf("
  CREATE OR REPLACE TEMP TABLE nt_pieces AS
  SELECT wallet, symbol, m_tx AS amount, ts AS in_ts, FALSE AS is_initial, ts AS out_ts, 'matched' AS class,
         CAST(0 AS DOUBLE) AS dwell_sec, CAST(NULL AS DOUBLE) AS censored_sec,
         TRUE AS same_tx, TRUE AS same_block, TRUE AS same_day, TRUE AS same_week
  FROM (SELECT wallet, symbol, ts, %s AS m_tx FROM nt_tx) WHERE m_tx > 0
  UNION ALL
  SELECT wallet, symbol, LEAST(in_rem, out_rem), ts, FALSE, ts, 'matched', CAST(0 AS DOUBLE), CAST(NULL AS DOUBLE),
         %s, TRUE, TRUE, TRUE
  FROM nt_blk WHERE LEAST(in_rem, out_rem) > 0", m_tx, if (NETTING == "tx_block") "FALSE" else "CAST(NULL AS BOOLEAN)"))
  }
  stamp(sprintf("step 3: chunk %d/%d (%d wallets) -- positions ...",
                ci, length(grp), length(grp[[ci]])))
  # ORDER BY includes amount DESC so residual ties are between identical rows
  # (exchangeable -> results invariant to tie order). ROWS frame is required:
  # the default RANGE frame would give tied rows the same cumulative sum.
  dbExecute(con, net_src(in_queue_order(sprintf("
  CREATE OR REPLACE TEMP TABLE in_pos AS
  SELECT wallet, symbol, ts, amount, is_initial, tx_hash, block_num,
         SUM(amount) OVER (PARTITION BY wallet, symbol
                           ORDER BY ts, is_initial DESC, amount DESC, tx_hash
                           ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS hi,
         SUM(amount) OVER (PARTITION BY wallet, symbol
                           ORDER BY ts, is_initial DESC, amount DESC, tx_hash
                           ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) - amount AS lo,
         ROW_NUMBER() OVER (PARTITION BY wallet, symbol
                            ORDER BY ts, is_initial DESC, amount DESC, tx_hash) AS seq
  FROM (
    SELECT wallet, symbol, TIMESTAMP '%s' AS ts, init_used AS amount, TRUE AS is_initial,
           CAST(NULL AS VARCHAR) AS tx_hash, CAST(NULL AS BIGINT) AS block_num
    FROM init_bal WHERE init_used > 0
      AND wallet IN (SELECT wallet FROM chunk_wallets)
    UNION ALL
    SELECT wallet, symbol, ts, amount, FALSE, tx_hash, block_num
    FROM ev WHERE dir = 1 AND ts >= TIMESTAMP '%s'
      AND wallet IN (SELECT wallet FROM chunk_wallets)
  )", wstart, wstart)), "1"))
  dbExecute(con, net_src(sprintf("
  CREATE OR REPLACE TEMP TABLE out_pos AS
  SELECT wallet, symbol, ts, amount, tx_hash, block_num,
         SUM(amount) OVER (PARTITION BY wallet, symbol ORDER BY ts, amount DESC, tx_hash
                           ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS hi,
         SUM(amount) OVER (PARTITION BY wallet, symbol ORDER BY ts, amount DESC, tx_hash
                           ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) - amount AS lo,
         ROW_NUMBER() OVER (PARTITION BY wallet, symbol ORDER BY ts, amount DESC, tx_hash) AS seq
  FROM ev WHERE dir = -1 AND ts >= TIMESTAMP '%s'
    AND wallet IN (SELECT wallet FROM chunk_wallets)", wstart), "-1"))
  dbExecute(con, "
  CREATE OR REPLACE TEMP TABLE tot AS
  SELECT wallet, symbol,
         COALESCE(i.t, 0) AS total_in,
         COALESCE(o.t, 0) AS total_out
  FROM (SELECT wallet, symbol, MAX(hi) AS t FROM in_pos  GROUP BY 1, 2) i
  FULL OUTER JOIN
       (SELECT wallet, symbol, MAX(hi) AS t FROM out_pos GROUP BY 1, 2) o
  USING (wallet, symbol)")

  stamp(sprintf("step 3: chunk %d/%d -- segments ...", ci, length(grp)))
  # a wall-killed COPY can leave a stale .tmp behind; clear it first
  if (file.exists(paste0(f_ci, ".tmp"))) unlink(paste0(f_ci, ".tmp"))
  # Breakpoints = every inflow/outflow start position + a closing sentinel.
  # For a segment starting at pos, its inflow (outflow) parent is the inflow
  # (outflow) whose 1-based running count at pos is in_idx (out_idx) --
  # segments never straddle a start position, so the parent is exact.
  dbExecute(con, net_union(sprintf("
  COPY (
    WITH bp AS (
      -- BOTH totals are sentinels: the smaller one is the boundary where the
      -- shorter axis runs out (matched -> still_held / unfunded), the larger
      -- one closes the last segment. Without the smaller sentinel a segment
      -- could straddle it and get the wrong size/class.
      SELECT wallet, symbol, lo AS pos, 1 AS d_in, 0 AS d_out FROM in_pos
      UNION ALL
      SELECT wallet, symbol, lo, 0, 1 FROM out_pos
      UNION ALL
      SELECT wallet, symbol, total_in, 0, 0 FROM tot
      UNION ALL
      SELECT wallet, symbol, total_out, 0, 0 FROM tot
    ),
    bp2 AS (
      -- tie order at equal pos is fully deterministic (in-start, out-start,
      -- sentinel): earlier tied rows become zero-width segments and are
      -- dropped; the last one carries all the counts for the real segment
      SELECT wallet, symbol, pos,
             SUM(d_in)  OVER (PARTITION BY wallet, symbol
                              ORDER BY pos, d_in + d_out DESC, d_in DESC
                              ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS in_idx,
             SUM(d_out) OVER (PARTITION BY wallet, symbol
                              ORDER BY pos, d_in + d_out DESC, d_in DESC
                              ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS out_idx,
             LEAD(pos) OVER (PARTITION BY wallet, symbol
                             ORDER BY pos, d_in + d_out DESC, d_in DESC) AS pos_next
      FROM bp
    ),
    seg AS (
      -- the parent-validity conditions (pos < total) are folded into
      -- NULLable EQUALITY KEYS: a single-sided range predicate inside an
      -- OUTER-join ON clause forces duckdb into a blockwise nested-loop
      -- join (quadratic -- chunks took 1-13h each that way, run
      -- 2026-07-30 slurm-10696046); pure equi-joins hash-join instead.
      -- A NULL key never matches, reproducing the old semantics exactly.
      SELECT b.wallet, b.symbol, b.pos, b.pos_next,
             CASE WHEN b.pos < t.total_in  THEN CAST(b.in_idx  AS BIGINT) END AS in_key,
             CASE WHEN b.pos < t.total_out THEN CAST(b.out_idx AS BIGINT) END AS out_key
      FROM bp2 b JOIN tot t USING (wallet, symbol)
      WHERE b.pos_next IS NOT NULL AND b.pos_next > b.pos
    )
    SELECT s.wallet, s.symbol,
           s.pos_next - s.pos AS amount,
           i.ts AS in_ts,
           COALESCE(i.is_initial, FALSE) AS is_initial,
           o.ts AS out_ts,
           CASE WHEN i.seq IS NULL THEN 'unfunded_outflow'
                WHEN o.seq IS NULL THEN 'still_held'
                WHEN o.ts >= i.ts  THEN 'matched'
                ELSE 'anomalous_negative' END AS class,
           CASE WHEN i.seq IS NOT NULL AND o.seq IS NOT NULL
                THEN epoch(o.ts - i.ts) END AS dwell_sec,
           CASE WHEN i.seq IS NOT NULL AND o.seq IS NULL
                THEN epoch(TIMESTAMP '%s' - i.ts) END AS censored_sec,
           -- atomicity flags (matched slices only): NULL same_tx when either
           -- hash is unknown; same_block falls back to timestamp equality
           -- when block numbers are absent from the parquet
           CASE WHEN i.seq IS NOT NULL AND o.seq IS NOT NULL
                THEN CASE WHEN i.tx_hash IS NOT NULL AND o.tx_hash IS NOT NULL
                          THEN i.tx_hash = o.tx_hash END END AS same_tx,
           CASE WHEN i.seq IS NOT NULL AND o.seq IS NOT NULL
                THEN CASE WHEN i.block_num IS NOT NULL AND o.block_num IS NOT NULL
                          THEN i.block_num = o.block_num
                          ELSE i.ts = o.ts END END AS same_block,
           CASE WHEN i.seq IS NOT NULL AND o.seq IS NOT NULL
                THEN CAST(i.ts AS DATE) = CAST(o.ts AS DATE) END AS same_day,
           CASE WHEN i.seq IS NOT NULL AND o.seq IS NOT NULL
                THEN DATE_TRUNC('week', i.ts) = DATE_TRUNC('week', o.ts) END AS same_week
    FROM seg s
    LEFT JOIN in_pos i  ON i.wallet = s.wallet AND i.symbol = s.symbol
                       AND i.seq = s.in_key
    LEFT JOIN out_pos o ON o.wallet = s.wallet AND o.symbol = s.symbol
                       AND o.seq = s.out_key
  ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", wend, paste0(f_ci, ".tmp"))))
  if (nzchar(NETTING)) for (t in c("nt_tx", "nt_blk", "nt_legs", "nt_pieces")) dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", t))
  file.rename(paste0(f_ci, ".tmp"), f_ci)
  stamp(sprintf("step 3: chunk %d/%d written (%s)", ci, length(grp), basename(f_ci)))
  }
  stamp("step 3: all FIFO chunks written")
  seg_src <- file.path(seg_dir, "fifo_chunk_*.parquet")
}
dbExecute(con, sprintf(
  "CREATE OR REPLACE VIEW seg AS SELECT * FROM read_parquet('%s')", seg_src))

# conservation check: segment sums must reproduce the flow totals, recomputed
# independently from ev + init_bal (also works when step 3 was skip-resumed)
chk <- dbGetQuery(con, sprintf("
  WITH s AS (
    SELECT SUM(amount) FILTER (WHERE class IN ('matched','anomalous_negative','still_held')) AS in_cov,
           SUM(amount) FILTER (WHERE class IN ('matched','anomalous_negative','unfunded_outflow')) AS out_cov
    FROM seg),
  t AS (
    SELECT (SELECT COALESCE(SUM(init_used), 0) FROM init_bal)
           + (SELECT COALESCE(SUM(amount), 0) FROM ev
              WHERE dir = 1 AND ts >= TIMESTAMP '%s') AS tin,
           (SELECT COALESCE(SUM(amount), 0) FROM ev
            WHERE dir = -1 AND ts >= TIMESTAMP '%s') AS tout)
  SELECT s.in_cov, t.tin, s.out_cov, t.tout FROM s, t", wstart, wstart))
cat(sprintf("FIFO conservation: inflow %.6g vs segments %.6g | outflow %.6g vs segments %.6g\n",
            chk$tin, chk$in_cov, chk$tout, chk$out_cov))
if (abs(chk$tin - chk$in_cov) > 1e-6 * max(chk$tin, 1) ||
    abs(chk$tout - chk$out_cov) > 1e-6 * max(chk$tout, 1)) {
  stop("FIFO conservation check FAILED -- segment amounts do not add back to totals")
}

# ---- the rule's own gates (v27): recomputed from the EVENTS, independently of the pieces ---------------------------
#   * every timestamp is one block and every block one timestamp, so netting per timestamp is netting per block;
#   * sum over (wallet, token, block) of min(in, out) = the same-block matched dollars, and the transaction-level
#     analogue = the same-transaction dollars (tx_block);
#   * no FIFO piece is same-block: duration-0 pieces come from the netting alone.
if (nzchar(NETTING)) {
  stamp("NETTING: the rule's gates ...")
  ng <- dbGetQuery(con, sprintf("
    WITH w AS (SELECT * FROM ev WHERE ts >= TIMESTAMP '%1$s'),
    tx AS (SELECT wallet, symbol, ts, tx_hash, SUM(CASE WHEN dir = 1 THEN amount ELSE 0 END) AS i,
                  SUM(CASE WHEN dir = -1 THEN amount ELSE 0 END) AS o FROM w GROUP BY 1, 2, 3, 4),
    blk AS (SELECT wallet, symbol, ts, SUM(i) AS i, SUM(o) AS o FROM tx GROUP BY 1, 2, 3)
    SELECT (SELECT COALESCE(SUM(LEAST(i, o)), 0) FROM tx)  AS tx_min,
           (SELECT COALESCE(SUM(LEAST(i, o)), 0) FROM blk) AS blk_min,
           (SELECT COUNT(*) FROM (SELECT ts FROM w GROUP BY ts HAVING COUNT(DISTINCT block_num) > 1)) AS ts_multi_block,
           (SELECT COUNT(*) FROM (SELECT block_num FROM w GROUP BY block_num HAVING COUNT(DISTINCT ts) > 1)) AS block_multi_ts,
           (SELECT COUNT(*) FROM w WHERE block_num IS NULL) AS n_null_block,
           (SELECT COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial AND same_tx), 0) FROM seg)    AS seg_tx,
           (SELECT COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial AND same_block), 0) FROM seg) AS seg_blk,
           (SELECT COALESCE(SUM(amount) FILTER (WHERE same_block AND (class <> 'matched' OR dwell_sec <> 0)), 0) FROM seg) AS blk_not_netting,
           (SELECT COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND dwell_sec = 0 AND NOT COALESCE(same_block, FALSE)), 0) FROM seg) AS zero_not_block",
    wstart))
  ng_rel <- function(a, b) if (a == b) 0 else abs(a - b) / max(abs(a), abs(b))
  ng_out <- data.frame(
    gate = c("timestamps carrying more than one block", "blocks carrying more than one timestamp", "in-window legs without a block number",
             "same-block matched $ vs sum over (wallet, token, block) of min(in, out): relative gap",
             "same-transaction matched $ vs sum over (wallet, token, tx) of min(in, out): relative gap",
             "same-block $ outside the duration-0 matched pieces", "duration-0 matched $ not flagged same-block"),
    value = c(ng$ts_multi_block, ng$block_multi_ts, ng$n_null_block, ng_rel(ng$seg_blk, ng$blk_min),
              if (NETTING == "tx_block") ng_rel(ng$seg_tx, ng$tx_min) else NA, ng$blk_not_netting, ng$zero_not_block),
    detail = c("", "", "", sprintf("pieces $%.6e | events $%.6e", ng$seg_blk, ng$blk_min),
               if (NETTING == "tx_block") sprintf("pieces $%.6e | events $%.6e", ng$seg_tx, ng$tx_min) else "not applicable (NETTING=block)",
               "", ""), stringsAsFactors = FALSE)
  ng_out$pass <- c(ng$ts_multi_block == 0, ng$block_multi_ts == 0, ng$n_null_block == 0, ng_out$value[4] <= 1e-9,
                   if (NETTING == "tx_block") ng_out$value[5] <= 1e-9 else TRUE,
                   ng$blk_not_netting <= 1e-9 * max(ng$blk_min, 1), ng$zero_not_block <= 1e-9 * max(ng$blk_min, 1))
  utils::write.csv(ng_out, file.path(out_dir, "sc_netting_gates.csv"), row.names = FALSE)
  for (i in seq_len(nrow(ng_out))) cat(sprintf("  %-92s %-14s %s %s\n", ng_out$gate[i], format(ng_out$value[i], digits = 4),
                                               if (ng_out$pass[i]) "ok" else "FAILED", ng_out$detail[i]))
  if (!all(ng_out$pass)) stop("NETTING: the rule's gates failed (sc_netting_gates.csv) -- the pieces are not the rule's")
  cat("NETTING GATES PASSED\n")
}

# ============================================================
# step 4: summaries
# ============================================================
stamp("step 4: summaries ...")

thr <- c(`1min` = 60, `1h` = 3600, `6h` = 21600, `1d` = 86400,
         `7d` = 604800, `30d` = 2592000)
share_cols <- paste(sprintf(
  "SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial AND dwell_sec <= %d)
     / NULLIF(SUM(amount) FILTER (WHERE NOT is_initial AND class IN
       ('matched','anomalous_negative','still_held')), 0) AS share_out_%s",
  as.integer(thr), names(thr)), collapse = ",\n       ")

dbExecute(con, sprintf("
CREATE OR REPLACE TEMP TABLE dwell_agg AS
SELECT wallet,
       SUM(amount) FILTER (WHERE NOT is_initial AND class IN
         ('matched','anomalous_negative','still_held'))          AS sc_in_total,
       SUM(amount) FILTER (WHERE class IN
         ('matched','anomalous_negative','unfunded_outflow'))    AS sc_out_total,
       %s,
       SUM(amount) FILTER (WHERE class = 'still_held' AND NOT is_initial)
         / NULLIF(SUM(amount) FILTER (WHERE NOT is_initial AND class IN
           ('matched','anomalous_negative','still_held')), 0)    AS share_still_held,
       SUM(amount) FILTER (WHERE class = 'anomalous_negative')
         / NULLIF(SUM(amount) FILTER (WHERE NOT is_initial AND class IN
           ('matched','anomalous_negative','still_held')), 0)    AS share_anomalous,
       SUM(amount) FILTER (WHERE class = 'unfunded_outflow')
         / NULLIF(SUM(amount) FILTER (WHERE class IN
           ('matched','anomalous_negative','unfunded_outflow')), 0) AS share_out_unfunded,
       SUM(amount * dwell_sec) FILTER (WHERE class = 'matched' AND NOT is_initial)
         / NULLIF(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial), 0)
         / 86400.0                                               AS aw_mean_dwell_days,
       SUM(amount) FILTER (WHERE is_initial)                     AS init_amount,
       SUM(amount) FILTER (WHERE is_initial AND class = 'matched')
         / NULLIF(SUM(amount) FILTER (WHERE is_initial), 0)      AS init_share_spent
FROM seg GROUP BY wallet", share_cols))

# amount-weighted dwell quantiles per wallet (matched, non-initial slices)
dbExecute(con, "
CREATE OR REPLACE TEMP TABLE dwell_q AS
WITH c AS (
  SELECT wallet, dwell_sec,
         SUM(amount) OVER (PARTITION BY wallet ORDER BY dwell_sec, amount
                           ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum,
         SUM(amount) OVER (PARTITION BY wallet) AS tot
  FROM seg WHERE class = 'matched' AND NOT is_initial
)
SELECT wallet,
       MIN(dwell_sec) FILTER (WHERE cum >= 0.25 * tot) / 86400.0 AS wq25_dwell_days,
       MIN(dwell_sec) FILTER (WHERE cum >= 0.50 * tot) / 86400.0 AS wq50_dwell_days,
       MIN(dwell_sec) FILTER (WHERE cum >= 0.75 * tot) / 86400.0 AS wq75_dwell_days
FROM c GROUP BY wallet")

# inflow -> next outflow gaps (same coin and any of the 7), aggregated per wallet
stamp("step 4: next-outflow gaps ...")
dbExecute(con, sprintf("
CREATE OR REPLACE TEMP TABLE gaps AS
WITH e AS (SELECT wallet, symbol, ts, amount, dir FROM ev WHERE ts >= TIMESTAMP '%s'),
w AS (
  SELECT *,
         MIN(CASE WHEN dir = -1 THEN ts END) OVER
           (PARTITION BY wallet, symbol ORDER BY ts, dir DESC
            ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) AS next_out_same,
         MIN(CASE WHEN dir = -1 THEN ts END) OVER
           (PARTITION BY wallet ORDER BY ts, dir DESC
            ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) AS next_out_any
  FROM e
)
SELECT wallet, symbol, ts, amount,
       epoch(next_out_same - ts) AS gap_same_sec,
       epoch(next_out_any  - ts) AS gap_any_sec
FROM w WHERE dir = 1", wstart))
dbExecute(con, "
CREATE OR REPLACE TEMP TABLE gap_agg AS
SELECT wallet,
       COUNT(*)                                        AS n_inflows,
       quantile_cont(gap_any_sec, 0.5) / 86400.0       AS med_gap_any_days,
       quantile_cont(gap_same_sec, 0.5) / 86400.0      AS med_gap_same_days,
       COUNT(*) FILTER (WHERE gap_any_sec <= 3600)  * 1.0 / COUNT(*) AS share_n_nextout_1h,
       COUNT(*) FILTER (WHERE gap_any_sec <= 86400) * 1.0 / COUNT(*) AS share_n_nextout_1d,
       SUM(amount) FILTER (WHERE gap_any_sec <= 3600)  / SUM(amount) AS share_amt_nextout_1h,
       SUM(amount) FILTER (WHERE gap_any_sec <= 86400) / SUM(amount) AS share_amt_nextout_1d
FROM gaps GROUP BY wallet")

dbExecute(con, "
CREATE OR REPLACE TEMP TABLE wallet_summary AS
SELECT w.wallet,
       d.sc_in_total, d.sc_out_total,
       d.aw_mean_dwell_days, q.wq25_dwell_days, q.wq50_dwell_days, q.wq75_dwell_days,
       d.share_out_1min, d.share_out_1h, d.share_out_6h, d.share_out_1d,
       d.share_out_7d, d.share_out_30d, d.share_still_held,
       d.share_anomalous, d.share_out_unfunded,
       d.init_amount, d.init_share_spent,
       g.n_inflows, g.med_gap_any_days, g.med_gap_same_days,
       g.share_n_nextout_1h, g.share_n_nextout_1d,
       g.share_amt_nextout_1h, g.share_amt_nextout_1d,
       b.bal_p50, b.bal_p90, b.bal_max, b.bal_final, b.n_neg_weeks,
       b.thru_p50_active, b.n_active_weeks,
       b.bal_p50 / NULLIF(b.thru_p50_active, 0) AS bal_to_thru
FROM wallet_tbl w
LEFT JOIN dwell_agg d   USING (wallet)
LEFT JOIN dwell_q q     USING (wallet)
LEFT JOIN gap_agg g     USING (wallet)
LEFT JOIN bal_summary b USING (wallet)")
dbExecute(con, sprintf(
  "COPY (SELECT * FROM wallet_summary ORDER BY sc_in_total DESC NULLS LAST)
   TO '%s' (HEADER, DELIMITER ',')", file.path(out_dir, "sc_wallet_summary.csv")))

if (FUND_DEFICIT) {
  # ---- the §6.7 deliverable, and the assertion that licenses it ------------
  stamp("FUND_DEFICIT: verifying the arm and emitting the counterfactual shares ...")
  pooled <- dbGetQuery(con, "
    SELECT SUM(amount) FILTER (WHERE NOT is_initial AND class IN
             ('matched','anomalous_negative','still_held'))                    AS denom,
           SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial
                               AND dwell_sec <= 86400)                         AS num_1d,
           SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial
                               AND dwell_sec <= 604800)                        AS num_7d,
           SUM(amount) FILTER (WHERE class = 'anomalous_negative')             AS anom_all,
           SUM(amount) FILTER (WHERE class = 'anomalous_negative'
                               AND NOT is_initial)                             AS anom_noninit,
           SUM(amount) FILTER (WHERE class = 'still_held' AND NOT is_initial)  AS still_held,
           SUM(amount) FILTER (WHERE class = 'unfunded_outflow')               AS unfunded,
           SUM(amount) FILTER (WHERE is_initial)                               AS init_mass
    FROM seg")
  # a class with no pieces at all sums to NULL, not 0: an arm with NO anomalous piece left (not even float
  # dust) would otherwise read as NA and be declared void (note C's fixture, 2026-10-06). A no-op whenever
  # every class has pieces, as in every run so far.
  pooled[is.na(pooled)] <- 0
  rel <- pooled$anom_all / pooled$denom
  cat(sprintf("  anomalous_negative after top-up: %.6g (%.3g of denominator)\n",
              pooled$anom_all, rel))

  # ---- PER-WALLET DIAGNOSTIC, written BEFORE any abort ---------------------
  # The theorem is airtight given one event set and one ordering:
  #   bal_new(t) = bal_old(t) + deficit >= bal_old(t) - MIN(bal_old) >= 0,
  # and bal(t) >= 0 makes a backward match impossible. So a surviving anomaly
  # means the deficit and the FIFO disagree about the inputs, not the algebra.
  # Three candidates, and these columns separate them:
  #
  #   min_bal_after < 0            the top-up did not actually cover the
  #                                shortfall -- wrong event set, or it never
  #                                landed in init_bal
  #   deficit_added == 0 but       the running balance never went negative for
  #     anom_amt > 0               a wallet the FIFO still matched backwards:
  #                                the two disagree about ORDERING, which is
  #                                the deep finding
  #   out_before_window > 0        outflows precede the deficit's window, so
  #                                they were never covered by it
  #
  # Written whether or not the arm aborts. An abort that does not localise
  # itself just buys another cluster round-trip.
  stamp("FUND_DEFICIT: building the per-wallet diagnostic ...")
  fx_diag <- dbGetQuery(con, net_balance(sprintf("
    WITH run AS (
      SELECT e.wallet, e.symbol,
             COALESCE(i.init_used, 0)
               + SUM(e.dir * e.amount) OVER (PARTITION BY e.wallet, e.symbol
                   ORDER BY e.ts, e.dir, e.tx_hash
                   ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS bal
      FROM ev e LEFT JOIN init_bal i USING (wallet, symbol)
      WHERE e.ts >= TIMESTAMP '%1$s'
    ),
    mb AS (SELECT wallet, symbol, MIN(bal) AS min_bal_after FROM run GROUP BY 1, 2),
    pre AS (
      SELECT wallet, symbol,
             SUM(amount) FILTER (WHERE dir = -1) AS out_before_window,
             COUNT(*)    FILTER (WHERE dir = -1) AS n_out_before
      FROM ev WHERE ts < TIMESTAMP '%1$s' GROUP BY 1, 2
    ),
    an AS (
      SELECT wallet, symbol, SUM(amount) AS anom_amt, COUNT(*) AS anom_n,
             MIN(dwell_sec) AS worst_dwell_sec,
             SUM(amount) FILTER (WHERE is_initial) AS anom_from_initial
      FROM seg WHERE class = 'anomalous_negative' GROUP BY 1, 2
    ),
    sc AS (SELECT wallet, symbol, SUM(amount) AS pair_flow FROM ev
           WHERE ts >= TIMESTAMP '%1$s' GROUP BY 1, 2)
    -- DRIVEN BY an, not by init_bal (the 2026-08-21 defect). init_bal held
    -- only the 210 pre-window pairs, so the diagnostic could physically only
    -- report anomalies inside the population that had ALREADY been topped up:
    -- 35 pairs holding 1e-3 of an 8.19e11 anomaly, a 9.6e-16 sample. Every
    -- attribution it printed was then circular: 34 of 35 blamed on pre-window
    -- outflows, drawn from a population that is pre-window-active by
    -- construction, and a 0 in the ordering row that meant never sampled
    -- rather than does not happen. The anomaly is the unit of analysis;
    -- init_bal is a LEFT-joined attribute, and a missing init_bal row is
    -- itself a finding (see .mis below).
    SELECT an.wallet, an.symbol,
           b.wallet IS NOT NULL               AS in_init_bal,
           b.init_used_adopted, b.deficit_added, b.init_used,
           mb.min_bal_after,
           COALESCE(sc.pair_flow, 0)          AS pair_flow,
           COALESCE(pre.out_before_window, 0) AS out_before_window,
           COALESCE(pre.n_out_before, 0)      AS n_out_before,
           an.anom_amt, an.anom_n, an.worst_dwell_sec,
           COALESCE(an.anom_from_initial, 0)  AS anom_from_initial
    FROM an
    LEFT JOIN init_bal b USING (wallet, symbol)
    LEFT JOIN mb         USING (wallet, symbol)
    LEFT JOIN pre        USING (wallet, symbol)
    LEFT JOIN sc         USING (wallet, symbol)
    ORDER BY an.anom_amt DESC", wstart)))
  utils::write.csv(fx_diag, file.path(out_dir, "sc_fund_deficit_diagnostic.csv"),
                   row.names = FALSE)
  cat(sprintf("  wrote sc_fund_deficit_diagnostic.csv (%d wallet-coin pairs still anomalous)\n",
              nrow(fx_diag)))
  # COVERAGE, printed before any attribution. The 08-21 diagnostic accounted for
  # 9.6e-16 of the anomalous mass it was attributing, and nothing in the output
  # said so -- the row count read as complete. A diagnostic that explains a
  # millionth of the problem must say which millionth.
  .cover <- if (nrow(fx_diag)) sum(fx_diag$anom_amt) else 0
  cat(sprintf("  diagnostic accounts for %.6g of %.6g anomalous mass (%.6g)\n",
              .cover, pooled$anom_all, .cover / pooled$anom_all))
  if (is.finite(pooled$anom_all) && pooled$anom_all > 0 &&
      .cover < 0.999 * pooled$anom_all)
    cat("  ** WARNING: the attribution below is drawn from a SUBSET of the\n",
        "     anomalous mass and its category counts are not representative. **\n", sep = "")
  if (nrow(fx_diag)) {
    # THE CATEGORIES OVERLAP, so attribute in priority order rather than
    # counting them independently: a wallet whose shortfall sits BEFORE the
    # window also shows deficit_added = 0, because its in-window running balance
    # never went negative. Counting "no deficit" on its own would therefore
    # blame the ordering for what is really a window problem.
    #
    # `.mis` sits ABOVE the others and did not exist before 2026-08-21: with the
    # diagnostic now driven by `an`, a pair can have no init_bal row at all.
    # That is a coverage bug, and it MUST NOT fall through to `.ord` -- a NULL
    # deficit_added would otherwise read as "no deficit", i.e. as the deep
    # FIFO/balance disagreement, which is the one conclusion it is not.
    .mis  <- !fx_diag$in_init_bal
    # RELATIVE tolerance: min_bal_after carries the scale of the pair's own
    # flow (1e3-1e9 across coins), so a fixed -1e-6 is float dust on a large
    # pair and a real violation on a small one.
    .tol  <- 1e-9 * pmax(fx_diag$pair_flow, 1)
    .neg  <- !.mis & !is.na(fx_diag$min_bal_after) & fx_diag$min_bal_after < -.tol
    .pre  <- !.mis & !.neg & fx_diag$out_before_window > 0
    .ord  <- !.mis & !.neg & !.pre &
             !is.na(fx_diag$deficit_added) & fx_diag$deficit_added <= 0
    .ini  <- fx_diag$anom_from_initial > 0
    cat(sprintf("  attribution (priority order, mutually exclusive):\n"))
    cat(sprintf("    %6d  no init_bal row          -- pair never got an opening stock AT ALL\n", sum(.mis)))
    cat(sprintf("    %6d  min_bal_after < 0        -- top-up did not cover the shortfall\n", sum(.neg)))
    cat(sprintf("    %6d  pre-window outflows      -- shortfall predates the deficit window\n", sum(.pre)))
    cat(sprintf("    %6d  no deficit, no pre-window -- FIFO and running balance DISAGREE\n", sum(.ord)))
    cat(sprintf("    %6d  unattributed\n",
                nrow(fx_diag) - sum(.mis) - sum(.neg) - sum(.pre) - sum(.ord)))
    cat(sprintf("    (%d of these also involve initial stock)\n", sum(.ini)))
    cat(sprintf("    mass by category: missing %.6g | neg %.6g | pre %.6g | ordering %.6g\n",
                sum(fx_diag$anom_amt[.mis]), sum(fx_diag$anom_amt[.neg]),
                sum(fx_diag$anom_amt[.pre]), sum(fx_diag$anom_amt[.ord])))
    # GATE THE INTERPRETATION ON MASS, NOT COUNT (2026-08-24). The 08-24 run
    # passed the arm's gate at 4.19e-16 of the denominator and still printed
    # "FIFO and running balance DISAGREE -- that is the deep one" for 40 pairs
    # holding 3.14e-06 units out of 6.84e12. Adding the mass line above while
    # leaving the CONCLUSION keyed to a row count is the same error one layer
    # up: a category with rows but no mass is float dust, not a finding.
    # Threshold is the arm's own -- material means it could move the gate.
    .matl  <- function(m) is.finite(m) && m > 1e-9 * pooled$denom
    .m_mis <- sum(fx_diag$anom_amt[.mis]); .m_neg <- sum(fx_diag$anom_amt[.neg])
    .m_pre <- sum(fx_diag$anom_amt[.pre]); .m_ord <- sum(fx_diag$anom_amt[.ord])
    cat("  READ IT THIS WAY:\n")
    if (!.matl(pooled$anom_all)) {
      cat("   * the residual is ", sprintf("%.3g", rel), " of the denominator -- below the arm's own\n",
          "     1e-9 gate. It is float cancellation on pairs whose balance touches\n",
          "     exactly zero. NO category below is a finding, whatever its row count.\n", sep = "")
    } else {
    if (.matl(.m_mis))
      cat("   * no init_bal row -> the top-up never reached this pair. This is the\n",
          "     08-21 join defect or a regression of it; it is NOT a finding about\n",
          "     the FIFO. Check the coverage assertion in step 2 first.\n", sep = "")
    if (.matl(.m_neg))
      cat("   * min_bal_after < 0 -> the top-up did not cover the shortfall. Event\n",
          "     set or landing, not ordering. Check init_bal actually carries it.\n", sep = "")
    if (.matl(.m_ord))
      cat("   * deficit_added = 0 with anomalous mass -> the running balance NEVER\n",
          "     went negative yet the FIFO matched backwards. That is the deep one:\n",
          "     the position-matched FIFO and the time-ordered balance disagree.\n", sep = "")
    if (.matl(.m_pre))
      cat("   * pre-window outflows exist -> the deficit window starts at wstart and\n",
          "     never saw them.\n", sep = "")
    }
    cat("  top 5 by anomalous mass:\n")
    print(utils::head(fx_diag[, c("wallet", "symbol", "in_init_bal", "deficit_added",
                                  "min_bal_after", "anom_amt", "worst_dwell_sec")], 5),
          row.names = FALSE, digits = 6)
  }
  # THE ARM IS VOID IF THIS FAILS. A non-negative running balance makes a
  # backward match impossible, so a nonzero residual means the deficit
  # derivation does not match the FIFO's own ordering -- in which case the
  # shares below are not the counterfactual they claim to be.
  if (!is.finite(rel) || rel > 1e-9)
    stop(sprintf(paste0("FUND_DEFICIT ARM VOID: anomalous_negative mass is %.6g ",
         "(%.3g of the denominator), not 0. Topping the opening balance up to the ",
         "funding deficit makes bal(t) >= 0 for all t, which makes a backward match ",
         "impossible -- so a nonzero residual means the deficit derivation and the ",
         "FIFO disagree on event ordering. Do NOT report the shares from this run."),
         pooled$anom_all, rel))
  cat("  anomalous mass is 0 -- the arm's premise holds.\n")

  out <- data.frame(
    horizon      = c("1d", "7d"),
    numerator    = c(pooled$num_1d, pooled$num_7d),
    denominator  = c(pooled$denom, pooled$denom),
    share_fundfix = c(pooled$num_1d / pooled$denom, pooled$num_7d / pooled$denom),
    stringsAsFactors = FALSE)
  utils::write.csv(out, file.path(out_dir, "sc_dwell_counterfactual.csv"), row.names = FALSE)
  utils::write.csv(as.data.frame(pooled),
                   file.path(out_dir, "sc_dwell_counterfactual_mass.csv"), row.names = FALSE)
  cat(sprintf("  share_out_1d = %.4f | share_out_7d = %.4f   <- the §6.7 numbers\n",
              out$share_fundfix[1], out$share_fundfix[2]))
  if (identical(SRC_KIND, "raw")) {   # these reference numbers belong to the 999-wallet raw-extract run
  cat("  COMPARE AGAINST: adopted baseline 0.6840 / 0.8285, and the fixed-matching\n")
  cat("  bound 0.7816 / 0.9469 (drop flagged mass from the denominator, no re-match).\n")
  cat("  A result OUTSIDE that pair is the interesting one: it means re-matching\n")
  cat("  moved the NUMERATOR, which the aggregate calculation cannot see.\n")
  }
  cat("  Do NOT quote 74.0 / 93.6 -- withdrawn 2026-08-20, unreproducible.\n")
}

# pooled dwell + gap histograms (log-spaced buckets), overall / by coin / by year
bucket_case <- function(col) sprintf("
  CASE WHEN %s <= 0        THEN '00_same_block'
       WHEN %s <= 60       THEN '01_le_1min'
       WHEN %s <= 600      THEN '02_1_10min'
       WHEN %s <= 3600     THEN '03_10_60min'
       WHEN %s <= 21600    THEN '04_1_6h'
       WHEN %s <= 86400    THEN '05_6_24h'
       WHEN %s <= 604800   THEN '06_1_7d'
       WHEN %s <= 2592000  THEN '07_7_30d'
       WHEN %s <= 15552000 THEN '08_30_180d'
       ELSE '09_gt_180d' END", col, col, col, col, col, col, col, col, col)

dbExecute(con, sprintf("
CREATE OR REPLACE TEMP TABLE dwell_hist AS
WITH lab AS (
  SELECT *,
         CASE WHEN class = 'matched' THEN %s
              WHEN class = 'still_held' THEN '10_still_held_at_end'
              WHEN class = 'anomalous_negative' THEN '11_anomalous_negative'
              ELSE '12_unfunded_outflow' END AS bucket,
         CAST(EXTRACT(year FROM COALESCE(in_ts, out_ts)) AS INT) AS yr
  FROM seg WHERE NOT is_initial OR class IN ('anomalous_negative','unfunded_outflow')
)
SELECT scope_type, scope, bucket,
       SUM(amount) AS amount, COUNT(*) AS n_slices,
       SUM(amount) / SUM(SUM(amount)) OVER (PARTITION BY scope_type, scope) AS amount_share
FROM (
  SELECT 'overall' AS scope_type, 'ALL' AS scope, bucket, amount FROM lab
  UNION ALL
  SELECT 'symbol', symbol, bucket, amount FROM lab
  UNION ALL
  SELECT 'inflow_year', CAST(yr AS VARCHAR), bucket, amount FROM lab
) GROUP BY 1, 2, 3", bucket_case("dwell_sec")))
dbExecute(con, sprintf(
  "COPY (SELECT * FROM dwell_hist ORDER BY scope_type, scope, bucket)
   TO '%s' (HEADER, DELIMITER ',')", file.path(out_dir, "sc_dwell_pooled_hist.csv")))

dbExecute(con, sprintf("
COPY (
  WITH lab AS (
    SELECT amount, symbol,
           CASE WHEN gap_any_sec IS NULL THEN '13_no_later_outflow' ELSE %s END AS bucket
    FROM gaps
  )
  SELECT scope_type, scope, bucket, SUM(amount) AS amount, COUNT(*) AS n_inflows,
         SUM(amount) / SUM(SUM(amount)) OVER (PARTITION BY scope_type, scope) AS amount_share
  FROM (
    SELECT 'overall' AS scope_type, 'ALL' AS scope, bucket, amount FROM lab
    UNION ALL
    SELECT 'symbol', symbol, bucket, amount FROM lab
  ) GROUP BY 1, 2, 3 ORDER BY 1, 2, 3
) TO '%s' (HEADER, DELIMITER ',')", bucket_case("gap_any_sec"),
  file.path(out_dir, "sc_gap_pooled_hist.csv")))

dbExecute(con, sprintf("
COPY (
  SELECT symbol,
         SUM(CASE WHEN dir =  1 AND ts >= TIMESTAMP '%s' THEN amount END) AS in_window_inflow,
         SUM(CASE WHEN dir = -1 AND ts >= TIMESTAMP '%s' THEN amount END) AS in_window_outflow,
         COUNT(*) FILTER (WHERE ts >= TIMESTAMP '%s') AS n_window_legs,
         COUNT(DISTINCT wallet) AS n_wallets
  FROM ev GROUP BY 1 ORDER BY 2 DESC NULLS LAST
) TO '%s' (HEADER, DELIMITER ',')", wstart, wstart, wstart,
  file.path(out_dir, "sc_token_totals.csv")))

# ============================================================
# step 5: by-role rollups (optional; needs wallet_roles.csv from wallet_roles.R)
# ============================================================
if (file.exists(roles_csv)) {
  stamp(sprintf("step 5: by-role rollups from %s ...", roles_csv))
  # colClasses='character' is REQUIRED: read.csv otherwise type-converts the
  # '0x...' wallet column into numeric doubles and every join would miss
  roles <- utils::read.csv(roles_csv, stringsAsFactors = FALSE, colClasses = "character")
  stopifnot(all(c("wallet", "memo_group") %in% names(roles)))
  roles$wallet <- tolower(roles$wallet)
  duckdb_register(con, "roles", roles[, c("wallet", "memo_group")], overwrite = TRUE)

  dbExecute(con, sprintf("
  COPY (
    WITH s AS (
      SELECT COALESCE(r.memo_group, 'No role file entry') AS memo_group, g.*
      FROM seg g LEFT JOIN roles r USING (wallet)
    ),
    qs AS (
      SELECT memo_group,
             MIN(dwell_sec) FILTER (WHERE cum >= 0.5 * tot) / 86400.0 AS wq50_dwell_days
      FROM (
        SELECT memo_group, dwell_sec,
               SUM(amount) OVER (PARTITION BY memo_group ORDER BY dwell_sec, amount
                                 ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum,
               SUM(amount) OVER (PARTITION BY memo_group) AS tot
        FROM s WHERE class = 'matched' AND NOT is_initial
      ) GROUP BY 1
    )
    SELECT a.memo_group,
           COUNT(DISTINCT a.wallet) AS n_wallets,
           SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
             ('matched','anomalous_negative','still_held')) AS sc_in_total,
           SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                                 AND a.dwell_sec <= 3600)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_out_1h,
           SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                                 AND a.dwell_sec <= 86400)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_out_1d,
           SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                                 AND a.dwell_sec <= 604800)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_out_7d,
           SUM(a.amount) FILTER (WHERE a.class = 'still_held' AND NOT a.is_initial)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_still_held,
           q.wq50_dwell_days
    FROM s a LEFT JOIN qs q USING (memo_group)
    GROUP BY a.memo_group, q.wq50_dwell_days
    ORDER BY sc_in_total DESC NULLS LAST
  ) TO '%s' (HEADER, DELIMITER ',')", file.path(out_dir, "sc_by_role_summary.csv")))

  dbExecute(con, sprintf("
  COPY (
    SELECT COALESCE(r.memo_group, 'No role file entry') AS memo_group, w.week,
           SUM(w.sc_inflow) AS sc_inflow, SUM(w.sc_outflow) AS sc_outflow,
           SUM(w.end_balance) AS end_balance, COUNT(*) AS n_wallets
    FROM weekly w LEFT JOIN roles r USING (wallet)
    GROUP BY 1, 2 ORDER BY 1, 2
  ) TO '%s' (HEADER, DELIMITER ',')",
    file.path(out_dir, "sc_weekly_balance_by_role.csv")))

  # role x SYMBOL split: role aggregates otherwise mix coins whose recorded
  # scales differ (pre-renormalization the panel's SC volume was dominated
  # by GUSD while USDT carried the slice count), so a role-level dwell
  # number can be driven by whichever coin happens to weight it
  stamp("step 5: by-role x symbol rollup ...")
  dbExecute(con, sprintf("
  COPY (
    WITH s AS (
      SELECT COALESCE(r.memo_group, 'No role file entry') AS memo_group, g.*
      FROM seg g LEFT JOIN roles r USING (wallet)
    ),
    qs AS (
      SELECT memo_group, symbol,
             MIN(dwell_sec) FILTER (WHERE cum >= 0.5 * tot) / 86400.0 AS wq50_dwell_days
      FROM (
        SELECT memo_group, symbol, dwell_sec,
               SUM(amount) OVER (PARTITION BY memo_group, symbol
                                 ORDER BY dwell_sec, amount
                                 ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum,
               SUM(amount) OVER (PARTITION BY memo_group, symbol) AS tot
        FROM s WHERE class = 'matched' AND NOT is_initial
      ) GROUP BY 1, 2
    )
    SELECT a.memo_group, a.symbol,
           COUNT(DISTINCT a.wallet) AS n_wallets,
           COUNT(*) FILTER (WHERE NOT a.is_initial) AS n_slices,
           SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
             ('matched','anomalous_negative','still_held')) AS sc_in_total,
           SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                                 AND a.dwell_sec <= 3600)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_out_1h,
           SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                                 AND a.dwell_sec <= 86400)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_out_1d,
           -- 7d carried here so the token panel of tab:dwell has the SAME four
           -- horizons as the role panel; without it those cells cannot be filled
           SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                                 AND a.dwell_sec <= 604800)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_out_7d,
           SUM(a.amount) FILTER (WHERE a.class = 'still_held' AND NOT a.is_initial)
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_still_held,
           SUM(a.amount) FILTER (WHERE a.class = 'anomalous_negative')
             / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_anomalous,
           q.wq50_dwell_days
    FROM s a LEFT JOIN qs q USING (memo_group, symbol)
    GROUP BY a.memo_group, a.symbol, q.wq50_dwell_days
    ORDER BY a.memo_group, sc_in_total DESC NULLS LAST
  ) TO '%s' (HEADER, DELIMITER ',')",
    file.path(out_dir, "sc_by_role_symbol_summary.csv")))

  # per-symbol anomaly diagnostic: an elevated anomalous_negative share for
  # one coin points at mixed scaling or partial rows WITHIN that coin
  anom <- dbGetQuery(con, "
    SELECT symbol,
           SUM(amount) FILTER (WHERE class = 'anomalous_negative')
             / NULLIF(SUM(amount) FILTER (WHERE NOT is_initial AND class IN
               ('matched','anomalous_negative','still_held')), 0) AS share_anomalous,
           SUM(amount) FILTER (WHERE class = 'unfunded_outflow')
             / NULLIF(SUM(amount) FILTER (WHERE class IN
               ('matched','anomalous_negative','unfunded_outflow')), 0) AS share_unfunded,
           COUNT(*) FILTER (WHERE NOT is_initial) AS n_slices,
           AVG(amount) FILTER (WHERE NOT is_initial) AS mean_slice_amount
    FROM seg GROUP BY 1 ORDER BY share_anomalous DESC NULLS LAST")
  utils::write.csv(anom, file.path(out_dir, "sc_anomaly_by_symbol.csv"), row.names = FALSE)
  cat("\nbalance-consistency by symbol (high anomalous share = mixed scaling or partial rows):\n")
  print(anom, row.names = FALSE, digits = 4)
} else {
  stamp(sprintf("step 5: %s not found -- skipping by-role rollups (run wallet_roles.R and copy its CSV here)", roles_csv))
}

# ---- step 5b: per-SYMBOL rollup, POOLED ACROSS ROLES -----------------------
# tab:dwell's token panel needs one amount-weighted median dwell per coin, not
# per (role, coin). A weighted median of the per-role medians is NOT the pooled
# median -- the median is not a linear functional -- so it has to be taken over
# the slices themselves, which is what this does.
#
# OUTSIDE the roles conditional on purpose: this needs no role file, and the
# token panel of tab:dwell should not silently go missing because
# wallet_roles.csv was not copied into the job dir.
stamp("step 5b: per-symbol rollup pooled across roles ...")
dbExecute(con, sprintf("
COPY (
  WITH qs AS (
    SELECT symbol,
           MIN(dwell_sec) FILTER (WHERE cum >= 0.5 * tot) / 86400.0 AS wq50_dwell_days,
           MIN(dwell_sec) FILTER (WHERE cum >= 0.25 * tot) / 86400.0 AS wq25_dwell_days,
           MIN(dwell_sec) FILTER (WHERE cum >= 0.75 * tot) / 86400.0 AS wq75_dwell_days
    FROM (
      SELECT symbol, dwell_sec,
             SUM(amount) OVER (PARTITION BY symbol ORDER BY dwell_sec, amount
                               ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum,
             SUM(amount) OVER (PARTITION BY symbol) AS tot
      FROM seg WHERE class = 'matched' AND NOT is_initial
    ) GROUP BY 1
  )
  SELECT a.symbol,
         COUNT(DISTINCT a.wallet) AS n_wallets,
         COUNT(*) FILTER (WHERE NOT a.is_initial) AS n_slices,
         SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
           ('matched','anomalous_negative','still_held')) AS sc_in_total,
         SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                               AND a.dwell_sec <= 3600)
           / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
             ('matched','anomalous_negative','still_held')), 0) AS share_out_1h,
         SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                               AND a.dwell_sec <= 86400)
           / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
             ('matched','anomalous_negative','still_held')), 0) AS share_out_1d,
         SUM(a.amount) FILTER (WHERE a.class = 'matched' AND NOT a.is_initial
                               AND a.dwell_sec <= 604800)
           / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
             ('matched','anomalous_negative','still_held')), 0) AS share_out_7d,
         SUM(a.amount) FILTER (WHERE a.class = 'still_held' AND NOT a.is_initial)
           / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
             ('matched','anomalous_negative','still_held')), 0) AS share_still_held,
         SUM(a.amount) FILTER (WHERE a.class = 'anomalous_negative')
           / NULLIF(SUM(a.amount) FILTER (WHERE NOT a.is_initial AND a.class IN
             ('matched','anomalous_negative','still_held')), 0) AS share_anomalous,
         q.wq25_dwell_days, q.wq50_dwell_days, q.wq75_dwell_days
  FROM seg a LEFT JOIN qs q USING (symbol)
  GROUP BY a.symbol, q.wq25_dwell_days, q.wq50_dwell_days, q.wq75_dwell_days
  ORDER BY sc_in_total DESC NULLS LAST
) TO '%s' (HEADER, DELIMITER ',')",
  file.path(out_dir, "sc_by_symbol_summary.csv")))
stamp("step 5b: wrote sc_by_symbol_summary.csv (tab:dwell token panel)")

# Cross-check the pooled medians against the role-split file when it exists:
# the pooled median must lie within the range of the per-role medians for the
# same coin. It cannot exceed them all or fall below them all -- if it does,
# the partition or the weighting is wrong.
f_rs <- file.path(out_dir, "sc_by_role_symbol_summary.csv")
if (file.exists(f_rs)) {
  rs <- utils::read.csv(f_rs, stringsAsFactors = FALSE)
  po <- utils::read.csv(file.path(out_dir, "sc_by_symbol_summary.csv"), stringsAsFactors = FALSE)
  rng <- stats::aggregate(wq50_dwell_days ~ symbol, rs,
                          function(v) c(lo = min(v, na.rm = TRUE), hi = max(v, na.rm = TRUE)))
  rng <- data.frame(symbol = rng$symbol, lo = rng[[2]][, "lo"], hi = rng[[2]][, "hi"])
  chk <- merge(po[, c("symbol", "wq50_dwell_days")], rng, by = "symbol")
  chk$outside <- is.finite(chk$wq50_dwell_days) &
    (chk$wq50_dwell_days < chk$lo - 1e-9 | chk$wq50_dwell_days > chk$hi + 1e-9)
  if (any(chk$outside)) {
    cat("\n*** WARNING: pooled median outside the per-role range for:\n")
    print(chk[chk$outside, ], row.names = FALSE, digits = 5)
    cat("    A pooled median must sit within the per-role spread. Investigate\n",
        "    the partition before quoting the token panel.\n", sep = "")
  } else {
    stamp("step 5b: pooled medians lie within the per-role range for every coin")
  }
}

# ---- atomicity: share of matched in/out volume in the same tx / block /
#      day / week (advisor task 5's direct mechanical-coupling test) ----
seg_cols <- tolower(dbGetQuery(con, "DESCRIBE seg")$column_name)
if (!"same_tx" %in% seg_cols) {
  stamp("atomicity: sc_fifo_segments.parquet predates the atomicity flags -- REFIFO=1 to regenerate; skipping")
} else {
  roles_avail <- file.exists(roles_csv)
  scoped_sql <- if (roles_avail) "
    WITH m AS (
      SELECT COALESCE(r.memo_group, 'No role file entry') AS memo_group,
             g.amount, g.same_tx, g.same_block, g.same_day, g.same_week
      FROM seg g LEFT JOIN roles r USING (wallet)
      WHERE g.class = 'matched' AND NOT g.is_initial
    ),
    scoped AS (
      SELECT * FROM m
      UNION ALL
      SELECT 'ALL', amount, same_tx, same_block, same_day, same_week FROM m
    )" else "
    WITH scoped AS (
      SELECT 'ALL' AS memo_group, amount, same_tx, same_block, same_day, same_week
      FROM seg WHERE class = 'matched' AND NOT is_initial
    )"
  dbExecute(con, sprintf("
  COPY (%s
    SELECT memo_group,
           SUM(amount) AS matched_amount,
           SUM(amount) FILTER (WHERE same_tx IS NOT NULL) AS hash_known_amount,
           SUM(amount) FILTER (WHERE same_tx)
             / NULLIF(SUM(amount) FILTER (WHERE same_tx IS NOT NULL), 0)
                                        AS share_same_tx_of_known,
           SUM(amount) FILTER (WHERE same_block) / SUM(amount) AS share_same_block,
           SUM(amount) FILTER (WHERE same_day)   / SUM(amount) AS share_same_day,
           SUM(amount) FILTER (WHERE same_week)  / SUM(amount) AS share_same_week
    FROM scoped GROUP BY 1 ORDER BY matched_amount DESC
  ) TO '%s' (HEADER, DELIMITER ',')", scoped_sql,
    file.path(out_dir, "sc_atomicity_by_role.csv")))
  atom <- utils::read.csv(file.path(out_dir, "sc_atomicity_by_role.csv"))
  cat("\natomicity of matched volume (same tx needs hashes in the parquet):\n")
  print(atom, row.names = FALSE, digits = 3)
}

# ============================================================
# step 6: informational validation vs the tokenfix per-token breakdown
# ============================================================
# The events here use the CORRECTED ingestion, so the published
# chunks_w_sc_info (amount-based: USDT at 1e-6 scale, five tokens dropped)
# is no longer a valid comparator. The right one is tokenfix's per-token
# daily breakdown (same raw_value rule): per wallet x symbol,
# token_daily - ours should equal that pair's self-transfer total on BOTH
# sides (token_daily counts self-transfers on both legs; we exclude them):
# diff_in == diff_out >= 0. Consistency check, not a gate.
td_glob <- c(file.path(maw_dir, "chunks_w_sc_info_tokenfix", "token_daily.parquet"),
             file.path(maw_dir, "chunks_w_sc_info_tokenfix", "token_daily", "token_daily_*.parquet"))
td_files <- unlist(lapply(td_glob, Sys.glob))
if (Sys.getenv("VALIDATE_VS_PANEL") != "0" && length(td_files) > 0) {
  stamp("step 6: comparing per-token window totals against tokenfix token_daily ...")
  val <- dbGetQuery(con, sprintf("
    WITH %s,
    td AS (
      SELECT lower(id) AS wallet, symbol, SUM(bought) AS o_in, SUM(sold) AS o_out
      FROM read_parquet(['%s'])
      WHERE token_type = 'STABLE'
        AND symbol IN (SELECT symbol FROM coins)
        AND day >= DATE '%s'
        AND lower(id) IN (SELECT wallet FROM wallet_tbl)
      GROUP BY 1, 2
    ),
    mine AS (
      SELECT wallet, symbol,
             SUM(CASE WHEN dir =  1 THEN amount END) AS m_in,
             SUM(CASE WHEN dir = -1 THEN amount END) AS m_out
      FROM ev WHERE ts >= TIMESTAMP '%s' GROUP BY 1, 2
    )
    SELECT COALESCE(t.wallet, m.wallet) AS wallet,
           COALESCE(t.symbol, m.symbol) AS symbol,
           COALESCE(t.o_in, 0)  AS td_bought, COALESCE(m.m_in, 0)  AS mine_in,
           COALESCE(t.o_out, 0) AS td_sold,   COALESCE(m.m_out, 0) AS mine_out,
           COALESCE(t.o_in, 0)  - COALESCE(m.m_in, 0)  AS diff_in,
           COALESCE(t.o_out, 0) - COALESCE(m.m_out, 0) AS diff_out
    FROM td t
    FULL OUTER JOIN mine m ON t.wallet = m.wallet AND t.symbol = m.symbol",
    coins_cte, paste(td_files, collapse = "','"), wstart, wstart))
  val$self_consistent <- abs(val$diff_in - val$diff_out) <=
    pmax(1e-6, 1e-9 * pmax(abs(val$td_bought), abs(val$td_sold)))
  utils::write.csv(val[order(-abs(val$diff_in - val$diff_out)), ],
                   file.path(out_dir, "sc_validation_vs_panel.csv"), row.names = FALSE)
  cat(sprintf("validation: %d/%d wallet-coin pairs self-consistent (diff_in == diff_out == self-transfers) | max |diff_in - diff_out| = %.6g\n",
              sum(val$self_consistent), nrow(val),
              max(abs(val$diff_in - val$diff_out))))
} else if (Sys.getenv("VALIDATE_VS_PANEL") == "0") {
  stamp("step 6: skipped (VALIDATE_VS_PANEL=0)")
} else {
  stamp(paste("step 6: skipped -- no tokenfix token_daily parquet found.",
              "The legacy chunks_w_sc_info is amount-based (double-divided,",
              "five tokens dropped) and cannot validate corrected events;",
              "run tokenfix's collect step first for a comparator."))
}

# ============================================================
# step 7: headline numbers + manifest
# ============================================================
head_q <- dbGetQuery(con, "
  WITH s AS (SELECT * FROM seg WHERE NOT is_initial),
  den AS (SELECT SUM(amount) FILTER (WHERE class IN
            ('matched','anomalous_negative','still_held')) AS tot FROM s),
  wm AS (
    SELECT MIN(dwell_sec) / 86400.0 AS d FROM (
      SELECT dwell_sec,
             SUM(amount) OVER (ORDER BY dwell_sec, amount
                               ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum,
             SUM(amount) OVER () AS tot
      FROM s WHERE class = 'matched'
    ) WHERE cum >= 0.5 * tot
  )
  SELECT
    (SELECT tot FROM den) AS inflow_total,
    (SELECT d FROM wm)    AS aw_median_dwell_days,
    SUM(amount) FILTER (WHERE class = 'matched' AND dwell_sec <= 86400)
      / (SELECT tot FROM den)  AS share_out_1d,
    SUM(amount) FILTER (WHERE class = 'matched' AND dwell_sec <= 604800)
      / (SELECT tot FROM den)  AS share_out_7d,
    SUM(amount) FILTER (WHERE class = 'still_held')
      / (SELECT tot FROM den)  AS share_still_held,
    SUM(amount) FILTER (WHERE class = 'anomalous_negative')
      / (SELECT tot FROM den)  AS share_anomalous
  FROM s")
cat("\n================ headline (all wallets pooled, in-window inflows) ================\n")
cat(sprintf("total stablecoin inflow: %.4g | amount-weighted median dwell: %.3g days\n",
            head_q$inflow_total, head_q$aw_median_dwell_days))
cat(sprintf("left within 1 day: %.1f%% | within 7 days: %.1f%% | still held at window end: %.1f%% | anomalous: %.2f%%\n",
            100 * head_q$share_out_1d, 100 * head_q$share_out_7d,
            100 * head_q$share_still_held, 100 * head_q$share_anomalous))

writeLines(c(
  sprintf("sc_holding_collect.R on %s", Sys.time()),
  sprintf("window %s .. %s | week grid %s .. %s (Monday; edge weeks partial)", wstart, wend, format(g0), format(g1)),
  sprintf("wallets: %d from %s", length(unique(wallets)), bi_path),
  sprintf("events: %.0f (%.0f pre-window for initial balances)", n_ev$n, n_ev$n_pre),
  sprintf("initial balances: %d pairs, %d negative (clipped %.4g)",
          as.integer(ib$n_pairs), as.integer(ib$n_neg), ib$tot_clipped),
  if (INIT_POSITION == "tail") "init position: TAIL of the inflow queue (INIT_POSITION=tail; a sensitivity, not the adopted order)",
  # only under the rule, so an adopted run's manifest is unchanged
  if (nzchar(NETTING)) sprintf(paste0("matching rule: NETTING=%s -- an outflow is first taken from the same block's inflow (%s), ",
                                      "only the remainder from the stock; FIFO over each block's net flow (v27)"),
                               NETTING, if (NETTING == "tx_block") "same transaction first, then same block" else "same block, no transaction split"),
  # note C's stamps (written only off the raw extract, so an adopted re-run's manifest is unchanged)
  if (!identical(SRC_KIND, "raw")) c(
    sprintf("erc20 source: %s", ERC_LABEL),
    sprintf("roster file: %s md5 %s", bi_path, unname(tools::md5sum(bi_path))),
    sprintf("roles file: %s md5 %s", roles_csv, if (file.exists(roles_csv)) unname(tools::md5sum(roles_csv)) else "(absent)"),
    "balance rule: the panel's (balanced iff M <= 1e-6 at $0 OR $1) does not enter; the FIFO runs over transfer legs"),
  sprintf("headline: aw-median dwell %.4g days | out<=1d %.4f | out<=7d %.4f | still held %.4f",
          head_q$aw_median_dwell_days, head_q$share_out_1d, head_q$share_out_7d, head_q$share_still_held),
  "ingestion: CORRECTED (2026-08-03) -- raw_value / 10^canonical_decimals,",
  "address-matched (tokenfix rule); the pre-fix amount-based events had USDT",
  "at 1e-6 scale and no USDC/DAI/BUSD/TUSD/FRAX rows.",
  # derived from SC_COINS, never hardcoded: a literal here went stale the moment
  # the coin table grew from 7 to 19 and mislabelled a finished run
  sprintf("conventions: %d stablecoins (see sc_events_coinset.txt); self-transfers",
          length(unique(toupper(SC_COINS$symbol)))),
  "excluded; FIFO on cumulative axes; initial balance = synthetic inflow at",
  "window start."),
  file.path(out_dir, "sc_holding_manifest.txt"))
stamp(sprintf("DONE -- outputs in %s", out_dir))
