#!/usr/bin/env Rscript
# ============================================================
# rerank_panel_build.R -- item B7: build the top-1,000 panel under the
# NO-DELEGATECALL ranking, so the roster itself can be shown not to drive
# the result.
#
#   Rscript rerank_panel_build.R
#
# WHY: delegatecall trace frames carry the CALLER's value, so a contract that
# is only ever delegated into accumulates enormous phantom volume. The Tornado
# library is 100% phantom (1.78e8 ETH, 7.5M legs). Re-ranking without those
# frames swaps 144 of the 1,000 roster members, and 118 of the 144 leavers owe
# >90% of their legs to delegatecall. If the paper's findings survive that
# swap, roster construction is not what produces them.
#
# COVERAGE IS THE HARD PART, AND IT IS GATED
# The new roster contains addresses the tokenfix collector never pulled: it
# covers the ORIGINAL top-1,000 plus the next-1,000, so a newcomer ranked
# below 2,000 under the old metric has no daily rows. Building the arm on
# whatever happens to be present would silently produce a panel that is
# neither the old roster nor the new one.
#
# So this script REPORTS coverage and STOPS unless it clears MIN_COVERAGE
# (default 0.98). If it stops, the fix is to extend the tokenfix collect to
# the missing addresses -- not to lower the threshold.
#
# Writes into $RERANK_OUT:
#   joint_model_data.rds       the re-ranked panel (frozen scaling + knots)
#   rerank_coverage.csv        per address: in old roster? in new? chunks?
#   rerank_report.txt          roster churn, coverage, panel descriptives
# ============================================================

suppressMessages({ library(DBI); library(duckdb); library(dplyr) })
source("gamma_common.R")
source("cutoff_panel_lib.R")
`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
stamp <- function(...) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), sprintf(...)))

RERANK_OUT <- Sys.getenv("RERANK_OUT") %||% file.path(out_dir, "rerank_nodc")
dir.create(RERANK_OUT, recursive = TRUE, showWarnings = FALSE)
MIN_COV <- as.numeric(Sys.getenv("MIN_COVERAGE", "0.98"))
# ROSTER_N: the cutoff. 1000 is the primary; task P9 asks for the SAME corrected
# ranking at 500 and 2000. Parameterised rather than forked, so the three panels
# cannot drift apart in ranking metric, sentinel handling or frozen scaling --
# a cutoff arm whose ranking differs from the primary's answers nothing.
ROSTER_N <- as.integer(Sys.getenv("ROSTER_N", "1000"))
if (is.na(ROSTER_N) || ROSTER_N < 1L) stop("ROSTER_N must be a positive integer")
# ROSTER_SKIP turns the cutoff into a BAND: skip the first SKIP addresses, take
# the next N. Item T's band is ranks 1,001-10,000, i.e. SKIP=1000 N=9000, under
# the SAME ranking as P1 -- which is the point of doing it here rather than in
# a separate script that could drift from the primary's metric.
ROSTER_SKIP <- as.integer(Sys.getenv("ROSTER_SKIP", "0"))
if (is.na(ROSTER_SKIP) || ROSTER_SKIP < 0L) stop("ROSTER_SKIP must be >= 0")
IS_BAND <- ROSTER_SKIP > 0L
f_nodc  <- Sys.getenv("NODC_PARQUET")
if (!nzchar(f_nodc)) stop("set NODC_PARQUET (paper_checks/wallet_activity_nodelegate.parquet)")
if (!file.exists(f_nodc)) stop("missing ", f_nodc, " -- run paper_checks/job_data_audits.sh first")
chunks <- Sys.getenv("CHUNKS_GLOB")
if (!nzchar(chunks)) stop("set CHUNKS_GLOB to the corrected chunk glob(s), comma-separated")
chunk_globs <- trimws(strsplit(chunks, ",")[[1]])

L <- character(0)
add <- function(...) { s <- sprintf(...); cat(s, "\n"); L <<- c(L, s) }
add("rerank_panel_build.R run on %s", format(Sys.time()))

if (!file.exists(bundle_path)) stop("primary bundle not found: ", bundle_path)
bundle  <- readRDS(bundle_path)
primary <- bundle$data
old_roster <- unique(sub("_ep\\d+$", "", tolower(as.character(primary$wallet))))
add("primary roster: %d addresses", length(old_roster))

con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
d <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", f_nodc))
add("nodelegate parquet columns: %s", paste(d$column_name, collapse = ", "))
pick <- function(c1, what) { h <- c1[c1 %in% d$column_name]
  if (!length(h)) stop("no ", what, " column (looked for ", paste(c1, collapse=", "), ")"); h[1] }
c_id <- pick(c("wallet", "address", "id"), "address")
# delegatecall_rerank.R emits tx_total_all / tx_total_nodc / wei_total_all /
# wei_total_nodc. The earlier candidate list (tx_total, tx_count, n_tx, legs)
# matched NONE of them, so this stopped at pick() -- before the coverage gate
# and before rerank_coverage.csv was written, which is why the output dir came
# back empty. Rank on the NO-DELEGATECALL count; that is the whole arm.
# RANK_METRIC names the column explicitly. It exists because the default pick
# below is not safe against P1's output: wallet_activity_final.parquet carries
# BOTH tx_total_nodc (unfloored) and tx_total_nodc_floor (the final metric), and
# the pick list takes tx_total_nodc -- so pointed at that file, this script would
# rebuild the UNFLOORED roster, pass the nodc check below, and emit a clean panel
# for the wrong 1,000 wallets. So a parquet that carries a floored column REFUSES
# the default rather than guessing: the caller must say which ranking it means.
# Unset against a file with no floored column = the historical pick, unchanged.
RANK_METRIC <- Sys.getenv("RANK_METRIC")
if (nzchar(RANK_METRIC)) {
  if (!RANK_METRIC %in% d$column_name)
    stop("RANK_METRIC '", RANK_METRIC, "' is not a column of ", basename(f_nodc),
         ". Columns: ", paste(d$column_name, collapse = ", "))
  c_tx <- RANK_METRIC
} else {
  floored_cols <- grep("_floor", d$column_name, value = TRUE)
  if (length(floored_cols))
    stop(basename(f_nodc), " carries a FLOORED metric (", paste(floored_cols, collapse = ", "),
         ") beside an unfloored one. Set RANK_METRIC explicitly -- the default pick ",
         "would silently rank on the UNFLOORED column and rebuild the wrong roster.")
  c_tx <- pick(c("tx_total_nodc", "tx_nodc", "tx_total_no_delegate"),
               "no-delegatecall activity metric")
}
if (!grepl("nodc|no_delegate", c_tx))
  stop("refusing to rank on '", c_tx, "': that is a delegatecall-INCLUSIVE metric, ",
       "which would rebuild the ORIGINAL roster and make the arm vacuous")
add("ranking on: %s (descending), id = %s", c_tx, c_id)

# ---- sentinels do not get a slot -------------------------------------------
# wallet_activity_nodelegate.parquet is a FULL-POPULATION aggregation: every
# from/to address on a value-bearing trace, with no exclusions. The null address
# and the burn address are counterparties on enormous numbers of legs, so they
# rank near the top and take slots that would otherwise go to real wallets --
# the reason the standing roster carries fewer than 1,000 modellable addresses.
# Dropping them BEFORE the LIMIT is what makes "the top 1,000 real addresses"
# true rather than approximately true.
#
# The WETH contract is NOT dropped. It is a real contract with real activity,
# it is a member of the standing roster, and the arm keeps wrap legs in the
# ranking deliberately (legitimate selection signal). Excluding it here would
# quietly change a second thing.
NULL0 <- "0x0000000000000000000000000000000000000000"
DEAD  <- "0x000000000000000000000000000000000000dead"
drop_env <- Sys.getenv("ROSTER_DROP")
SENTINELS <- if (nzchar(drop_env)) tolower(trimws(strsplit(drop_env, ",")[[1]])) else c(NULL0, DEAD)
SENTINELS <- SENTINELS[nzchar(SENTINELS)]
add(""); add("=== sentinel exclusion ===")
add("  dropping before the LIMIT: %s",
    if (length(SENTINELS)) paste(SENTINELS, collapse = ", ") else "(none -- ROSTER_DROP set empty)")

# Report where each sentinel WOULD have ranked, so the claim is auditable
# rather than asserted. A sentinel that ranks outside the top 1,000 costs
# nothing to drop; one that ranks inside is a slot recovered, and the report
# says which.
if (length(SENTINELS)) {
  sent_sql <- paste(sprintf("'%s'", SENTINELS), collapse = ",")
  sr <- dbGetQuery(con, sprintf(
    "WITH r AS (SELECT lower(%s) AS address, %s AS metric,
                       ROW_NUMBER() OVER (ORDER BY %s DESC, lower(%s)) AS rnk
                FROM read_parquet('%s') WHERE %s IS NOT NULL)
     SELECT address, metric, rnk FROM r WHERE address IN (%s) ORDER BY rnk",
    c_id, c_tx, c_tx, c_id, f_nodc, c_tx, sent_sql))
  if (!nrow(sr)) {
    add("  none of them appear in the ranking source at all")
  } else {
    for (i in seq_len(nrow(sr)))
      add("  %s  rank %d (metric %.0f)%s", sr$address[i], sr$rnk[i], sr$metric[i],
          if (sr$rnk[i] <= ROSTER_N)
            sprintf("  <- INSIDE the top %d: a slot recovered", ROSTER_N) else "")
    utils::write.csv(sr, file.path(RERANK_OUT, "rerank_sentinels.csv"), row.names = FALSE)
  }
}

newr <- dbGetQuery(con, sprintf(
  "SELECT lower(%s) AS address, %s AS metric FROM read_parquet('%s')
   WHERE %s IS NOT NULL %s ORDER BY metric DESC, lower(%s) LIMIT %d OFFSET %d",
  c_id, c_tx, f_nodc, c_tx,
  if (length(SENTINELS))
    sprintf("AND lower(%s) NOT IN (%s)", c_id,
            paste(sprintf("'%s'", SENTINELS), collapse = ",")) else "",
  c_id, ROSTER_N, ROSTER_SKIP))
new_roster <- newr$address
# The tie-break on address is REQUIRED once OFFSET is in play. Without a total
# order, two runs can place tied-metric wallets differently and a band boundary
# then includes a wallet the panel above it also claimed -- or neither does.
# BRACED: at top level R ends the statement at the newline before a bare `else`.
if (IS_BAND) {
  add("band: ranks %d-%d", ROSTER_SKIP + 1L, ROSTER_SKIP + ROSTER_N)
} else {
  add("cutoff: top %d", ROSTER_N)
}
add("new roster: %d addresses", length(new_roster))
# The LIMIT can only under-deliver if the source is shorter than the cutoff, and
# a short roster silently redefines what "the top N" means.
if (length(new_roster) != ROSTER_N)
  stop(sprintf("expected %d addresses after sentinel exclusion, got %d -- the ranking source is short",
               ROSTER_N, length(new_roster)))
if (any(new_roster %in% SENTINELS)) stop("a sentinel survived the exclusion -- check the address casing")

# EXPECT_ROSTER: the md5-stamped roster this panel must be built on. Ranking is
# recomputed here rather than read, so without this nothing ties the panel to
# its provenance -- a wrong RANK_METRIC or NODC_PARQUET yields a well-formed
# panel for a different roster, and every check above still passes. With it,
# the built roster must be SET-IDENTICAL to the stamped one or the run stops
# before any panel is written. Order is not compared: ties in the metric are
# broken by address, so order is reproducible, but membership is the claim.
EXPECT_ROSTER <- Sys.getenv("EXPECT_ROSTER")
if (nzchar(EXPECT_ROSTER)) {
  if (!file.exists(EXPECT_ROSTER)) stop("EXPECT_ROSTER does not exist: ", EXPECT_ROSTER)
  er <- if (grepl("\\.rds$", EXPECT_ROSTER, ignore.case = TRUE)) readRDS(EXPECT_ROSTER) else
    utils::read.csv(EXPECT_ROSTER, stringsAsFactors = FALSE, colClasses = "character")
  ec <- intersect(c("wallet", "address", "id"), names(er))
  if (!length(ec)) stop(EXPECT_ROSTER, " has no wallet/address/id column")
  exp_roster <- unique(tolower(as.character(er[[ec[1]]])))
  exp_roster <- exp_roster[!is.na(exp_roster) & grepl("^0x[0-9a-f]{40}$", exp_roster)]
  only_built <- setdiff(new_roster, exp_roster)
  only_exp   <- setdiff(exp_roster, new_roster)
  add("provenance roster: %s  md5 %s  (%d addresses)", basename(EXPECT_ROSTER),
      tools::md5sum(EXPECT_ROSTER)[[1]], length(exp_roster))
  if (length(only_built) || length(only_exp)) {
    add("  NOT the provenance roster: %d only in the built roster, %d only in %s",
        length(only_built), length(only_exp), basename(EXPECT_ROSTER))
    writeLines(L, file.path(RERANK_OUT, "rerank_report.txt"))
    stop(sprintf("built roster differs from %s (%d / %d addresses). ",
                 basename(EXPECT_ROSTER), length(only_built), length(only_exp)),
         "RANK_METRIC or NODC_PARQUET names a different ranking. No panel written.")
  }
  add("  built roster is SET-IDENTICAL to the provenance roster")
}
add("")
# For a BAND the comparison against the top-1000 reference is not churn -- the
# two sets are not meant to overlap. Item T asks a different pair of questions,
# so ask those instead of printing a churn block that means nothing here.
if (IS_BAND) {
  add("=== band composition (item T1) ===")
  evictees <- setdiff(old_roster, new_roster)
  add("  addresses in the band                 : %d", length(new_roster))
  add("  of the primary roster's %d, in band   : %d", length(old_roster),
      length(intersect(old_roster, new_roster)))
  # The evictee question is the interesting one: a wallet dropped from the top
  # 1,000 by the frame correction should land just below it, not vanish.
  OLDBAND <- Sys.getenv("OLD_BAND_CSV")
  if (nzchar(OLDBAND) && file.exists(OLDBAND)) {
    ob <- utils::read.csv(OLDBAND, stringsAsFactors = FALSE, colClasses = "character")
    oc <- intersect(c("wallet", "address"), names(ob))
    old_band <- unique(tolower(ob[[oc[1]]]))
    old_band <- old_band[grepl("^0x[0-9a-f]{40}$", old_band)]
    add("  old band (%s): %d addresses", basename(OLDBAND), length(old_band))
    add("    surviving into the new band        : %d", length(intersect(old_band, new_roster)))
    add("    gone from it                       : %d", length(setdiff(old_band, new_roster)))
  } else {
    add("  OLD_BAND_CSV unset or missing -- the old-band overlap is NOT reported.")
    add("  T1 asks for it; set OLD_BAND_CSV to rank_strata/strata_ranks.csv.")
  }
} else {
add("=== roster churn ===")
add("  retained : %d", length(intersect(old_roster, new_roster)))
add("  entered  : %d", length(setdiff(new_roster, old_roster)))
add("  left     : %d", length(setdiff(old_roster, new_roster)))
# A zero-churn roster means the ranking metric was delegatecall-inclusive after
# all: the arm would then be a re-run of the primary wearing a different name,
# and every downstream "the finding survives the swap" claim would be empty.
n_swap <- length(setdiff(new_roster, old_roster))
if (!IS_BAND && n_swap == 0L)
  stop("roster churn is 0 -- the new roster reproduces the primary exactly. ",
       "The metric '", c_tx, "' is not excluding delegatecall frames; fix that ",
       "before building, because a vacuous arm reads as a passing one.")
# The audited churn is 144 AT N = 1000. It is not a constant: a different cutoff
# slices the ranking somewhere else entirely, and at N != 1000 the comparison
# against old_roster (a top-1000 list) is not even like-for-like. So the band
# applies only at the primary cutoff; elsewhere the churn is reported.
if (identical(ROSTER_N, 1000L)) {
  if (n_swap < 50L || n_swap > 300L) {
    add("  WARNING: churn %d is far from the audited 144 -- confirm the metric and", n_swap)
    add("           the roster vintage agree with paper_checks/delegatecall_rerank.R")
  }
} else {
  add("  (churn is against the top-1000 reference roster and is NOT comparable")
  add("   across cutoffs -- reported, not judged, at N = %d)", ROSTER_N)
}
}   # end of the non-band branch

# Checkpoint the report NOW. Everything above is cheap and already diagnostic
# (metric column, roster churn); everything below can throw inside duckdb. The
# first two attempts at this arm both left an EMPTY directory, which is
# indistinguishable from "never ran" -- writing here means a third failure at
# least says how far it got.
writeLines(c(L, "", "[INCOMPLETE -- died after the roster stage, before the coverage gate]"),
           file.path(RERANK_OUT, "rerank_report.txt"))

# ---- coverage gate ---------------------------------------------------------
# Validate the globs BEFORE handing them to duckdb. read_parquet() on a glob
# that matches nothing raises a duckdb IO error, which dies here -- above the
# rerank_coverage.csv write -- and so presents as "the gate was never reached"
# rather than as the missing-directory problem it actually is. The next1000
# tokenfix chunks are the likely absentee: they are a SEPARATE collect
# (WALLET_SET=next1000) and job_next1000_data.sh does NOT build them, being a
# verbatim port of the pre-tokenfix generator.
for (g in chunk_globs) {
  n_hit <- length(Sys.glob(g))
  add("  chunk glob: %-72s %d file(s)", g, n_hit)
  if (n_hit == 0L)
    stop("no parquet files match:\n  ", g,
         "\n  The re-ranked roster needs BOTH the top-1000 and next-1000 corrected\n",
         "  chunk sets, because a newcomer can rank below 1,000 on the old metric.\n",
         "  Build the missing set with a WALLET_SET=next1000 collect through the\n",
         "  tokenfix chain -- job_next1000_data.sh will NOT do it (verbatim port of\n",
         "  the pre-tokenfix generator, carries the token bug by construction).\n",
         "  Do not drop the glob from CHUNKS_GLOB to get past this: the panel would\n",
         "  then silently be built on whichever addresses happen to be present.")
}
have <- dbGetQuery(con, sprintf(
  "SELECT DISTINCT lower(id) AS address FROM read_parquet([%s])",
  paste(sprintf("'%s'", chunk_globs), collapse = ", ")))$address
cov <- data.frame(address = new_roster,
                  in_old = new_roster %in% old_roster,
                  has_chunks = new_roster %in% have, stringsAsFactors = FALSE)
utils::write.csv(cov, file.path(RERANK_OUT, "rerank_coverage.csv"), row.names = FALSE)
frac <- mean(cov$has_chunks)
add(""); add("=== coverage gate ===")
add("  new-roster addresses with daily rows available: %d / %d (%.4f)",
    sum(cov$has_chunks), nrow(cov), frac)
missing_new <- cov$address[!cov$has_chunks & !cov$in_old]
add("  missing AND newly entering: %d", length(missing_new))
if (frac < MIN_COV) {
  writeLines(L, file.path(RERANK_OUT, "rerank_report.txt"))
  stop(sprintf(paste0(
    "COVERAGE %.4f < MIN_COVERAGE %.2f. The corrected collect covers the original\n",
    "  top-1,000 plus the next-1,000; %d new-roster addresses fall outside it.\n",
    "  Building anyway would give a panel that is neither roster. Extend the\n",
    "  tokenfix collect to the addresses in rerank_coverage.csv (has_chunks =\n",
    "  FALSE) rather than lowering the threshold."), frac, MIN_COV, sum(!cov$has_chunks)))
}
add("  GATE PASSED.")

# ---- build on the frozen pipeline -----------------------------------------
side_inf_path <- Sys.getenv("SIDE_INF")
if (!nzchar(side_inf_path) || !file.exists(side_inf_path)) stop("SIDE_INF not found")
side_inf_weekly <- load_side_inf_weekly(readRDS(side_inf_path))
# Frozen to the PRIMARY panel's constants, never own-sample: the row set
# changes with the roster, and own-sample re-centering would move every shared
# row's scaled covariate. Same lesson that killed the first cutoff run.
scale_freeze <- derive_scale_constants(primary, side_inf_weekly)
add(""); add("frozen scaling recovered from the primary (recon err %.3g)",
             scale_freeze$max_reconstruction_err)
if (scale_freeze$max_reconstruction_err > 1e-8)
  stop("frozen-scaling recovery failed on the primary snapshot; fix before building")

stamp("loading daily rows for the new roster ...")
daily <- load_daily(chunk_globs, new_roster)
add("daily rows: %d over %d addresses", nrow(daily), dplyr::n_distinct(daily$wallet))

# ---- optional: subtract the wrap legs BEFORE the episode cut ---------------
# WRAP_PRESUBTRACT=1 moves the WETH-wrap exclusion upstream of episode
# labelling. The standing pipeline applies it downstream, in
# exclusion_rebuild.R, which overwrites y on rows whose episode ids were
# already fixed -- so the 28-week rule saw PRE-exclusion activity. That is
# fine as a comparison arm and wrong as a specification of "episodes recut by
# the same rule on the corrected streams".
#
# The gate travels with the subtraction. exclusion_rebuild.R requires the class
# sums to reproduce the panel's own volumes at 1e-6 before it subtracts
# anything; the same requirement applies here, one stage earlier, against the
# weekly frame. Do not skip it and do not loosen it -- a join error and a
# call-type mismatch both present exactly as a tolerance failure.
wrap_adjust <- NULL
if (identical(Sys.getenv("WRAP_PRESUBTRACT"), "1")) {
  FLOW_DIR <- Sys.getenv("FLOW_DIR")
  if (!nzchar(FLOW_DIR)) stop("WRAP_PRESUBTRACT=1 but FLOW_DIR is unset")
  f_trace <- file.path(FLOW_DIR, "trace_legs_by_class.parquet")
  f_erc   <- file.path(FLOW_DIR, "erc20_legs_by_class.parquet")
  for (f in c(f_trace, f_erc))
    if (!file.exists(f)) stop("missing ", f, " -- run flow_decomposition first")

  # Provenance: these class files must share the panel's call-type convention.
  # The chunk set here is delegatecall-filtered, so unfiltered legs would
  # over-subtract and fail the gate below by the phantom share.
  mode_f <- file.path(FLOW_DIR, ".call_type_mode")
  cls_mode <- if (file.exists(mode_f)) trimws(readLines(mode_f, warn = FALSE))[1] else "all"
  add(""); add("=== wrap pre-subtraction ===")
  add("  class files: %s (call-type mode '%s')", FLOW_DIR, cls_mode)

  dirs <- dbGetQuery(con, sprintf(
    "SELECT DISTINCT CAST(dir AS VARCHAR) AS d FROM read_parquet('%s')", f_trace))$d
  dnum <- suppressWarnings(as.numeric(dirs))
  dir_expr <- if (all(is.finite(dnum)) && setequal(dnum, c(1, -1))) {
    "CASE WHEN dir = 1 THEN 'bought' WHEN dir = -1 THEN 'sold' END"
  } else if (all(tolower(sort(dirs)) %in% c("in", "out"))) {
    "CASE WHEN lower(CAST(dir AS VARCHAR)) = 'in' THEN 'bought' ELSE 'sold' END"
  } else if (all(tolower(sort(dirs)) %in% c("bought", "sold"))) {
    "lower(CAST(dir AS VARCHAR))"
  } else {
    stop("unrecognised dir encoding: ", paste(dirs, collapse = ", "))
  }
  add("  dir encoding: %s", paste(sort(dirs), collapse = " | "))

  # ETHER STREAMS ONLY, and the stream condition is the whole point. The class
  # rule labels a leg by its COUNTERPARTY, so a USDC transfer whose counterparty
  # happens to be the WETH contract carries ctpy_class = 'weth_contract' on an
  # sc_ stream. Subtracting it removes stablecoin volume in the name of a wrap
  # rule that is about ETH<->WETH conversion and nothing else -- confirmed
  # unintended by Ben, 2026-09-09.
  #
  # Measured on the adopted panel: 3 addresses, 62 cells, $262 total. Small, but
  # it is stablecoin volume removed by an Ether rule, and the paper's headline
  # quantities are stablecoin ones.
  cls <- dbGetQuery(con, sprintf("
    WITH tr AS (
      SELECT lower(id) AS address, CAST(week AS DATE) AS week,
             'eth_' || (%s) AS stream, ctpy_class, eth AS v
      FROM read_parquet('%s')
    ), er AS (
      SELECT lower(id) AS address, CAST(week AS DATE) AS week,
             CASE WHEN upper(token_type) = 'STABLE' THEN 'sc_' ELSE 'eth_' END || (%s)
               AS stream, ctpy_class, units AS v
      FROM read_parquet('%s')
    ), u AS (SELECT * FROM tr UNION ALL SELECT * FROM er)
    SELECT address, week, stream,
           SUM(v) AS v_all,
           SUM(CASE WHEN ctpy_class = 'weth_contract'
                     AND stream IN ('eth_bought', 'eth_sold')
                    THEN v ELSE 0 END) AS v_wrap
    FROM u WHERE stream IS NOT NULL GROUP BY 1,2,3",
    dir_expr, f_trace, dir_expr, f_erc))
  add("  class rows (address-week-stream): %d", nrow(cls))

  wrap_adjust <- function(wt) {
    long <- wt %>%
      tidyr::pivot_longer(cols = c(eth_bought, eth_sold, sc_bought, sc_sold),
                          names_to = "stream", values_to = "v") %>%
      mutate(address = as.character(wallet), week = as.Date(week))
    j <- long %>% inner_join(cls, by = c("address", "week", "stream"))
    if (!nrow(j)) stop("wrap pre-subtraction: the gate join matched NOTHING -- keys or weeks are wrong")

    # THE GATE, at the pre-episode stage. Same tolerance and same refusal.
    tol <- pmax(1e-6 * abs(j$v), 1e-6)
    bad <- j[abs(j$v_all - j$v) > tol, ]
    add("  gate join: %d of %d wallet-week-stream cells matched", nrow(j), nrow(long))
    add("  gate: %d outside tolerance | worst deviation %.4g",
        nrow(bad), suppressWarnings(max(abs(j$v_all - j$v), na.rm = TRUE)))
    if (nrow(bad)) {
      utils::write.csv(utils::head(bad[order(-abs(bad$v_all - bad$v)), ], 500),
                       file.path(RERANK_OUT, "presubtract_mismatches.csv"), row.names = FALSE)
      writeLines(L, file.path(RERANK_OUT, "rerank_report.txt"))
      stop(sprintf(paste0(
        "RECONCILIATION FAILED: %d cells disagree (worst %.4g). The class sums do not\n",
        "  reproduce the weekly volumes, so subtracting them would corrupt the arm.\n",
        "  The usual cause is a call-type mismatch: class files at mode '%s' against\n",
        "  a %s chunk set. Do NOT raise the tolerance."),
        nrow(bad), max(abs(bad$v_all - bad$v)), cls_mode, "delegatecall-filtered"))
    }
    # Coverage is its own failure mode. exclusion_rebuild.R's gate is an
    # inner_join that only stops at ZERO matches, so class files covering a
    # DIFFERENT roster pass it while leaving the unmatched wallets silently
    # un-excluded. Require the join to cover the panel.
    #
    # OVER POSITIVE CELLS, NOT ALL CELLS (2026-09-14). A cell with no volume has no
    # legs and so no class row; it needs nothing subtracted. The first version divided
    # by EVERY cell, zeros included, and stopped the R4 and R6 panels at 0.6566 and
    # 0.6417 on class files whose rows had ALL joined (309,003 of 309,003 for R4) --
    # the "missing" third were the zero streams of active weeks. The failure this
    # check exists for is a POSITIVE cell with no class row, whose wrap volume would
    # never come off. A class row that finds no panel cell is the same mismatch seen
    # from the other side, so it is counted too.
    key_j <- paste(j$address, j$week, j$stream)
    key_l <- paste(long$address, long$week, long$stream)
    pos <- !is.na(long$v) & long$v > 0
    covered <- key_l %in% key_j
    cov <- sum(covered & pos) / max(sum(pos), 1)
    orphan_cls <- nrow(cls) - nrow(j)
    add("  coverage: %.4f of POSITIVE wallet-week-stream cells carry class rows (%d of %d; %d zero-volume cells need none)",
        cov, sum(covered & pos), sum(pos), sum(!pos))
    add("  class rows with no panel cell: %d of %d", orphan_cls, nrow(cls))
    if (cov < 0.999 || orphan_cls > 0.001 * nrow(cls)) {
      miss <- as.data.frame(long)[pos & !covered, c("address", "week", "stream", "v")]
      utils::write.csv(utils::head(miss[order(-miss$v), ], 500),
                       file.path(RERANK_OUT, "presubtract_uncovered_cells.csv"), row.names = FALSE)
      writeLines(L, file.path(RERANK_OUT, "rerank_report.txt"))
      stop(sprintf(paste0(
        "wrap pre-subtraction covers only %.4f of POSITIVE cells (%d uncovered; %d class\n",
        "  rows with no panel cell). Class files built for a DIFFERENT roster look exactly\n",
        "  like this, and the uncovered wallets would simply never be wrap-excluded. Build\n",
        "  the classes for THIS roster. First 500 uncovered: presubtract_uncovered_cells.csv"),
        cov, sum(pos & !covered), orphan_cls))
    }

    sub <- j %>% transmute(address, week, stream, v_wrap)
    out <- long %>% left_join(sub, by = c("address", "week", "stream")) %>%
      mutate(v_wrap = ifelse(is.na(v_wrap), 0, v_wrap),
             v = pmax(v - v_wrap, 0)) %>%
      select(-v_wrap, -address) %>%
      tidyr::pivot_wider(names_from = stream, values_from = v)
    add("  wrap volume removed: %.4g (%.2f%% of eth streams)",
        sum(j$v_wrap), 100 * sum(j$v_wrap[grepl("^eth_", j$stream)]) /
          sum(j$v_all[grepl("^eth_", j$stream)]))
    out
  }
}

panel <- build_panel(daily, side_inf_weekly, scale_freeze,
                     pre_episode_adjust = wrap_adjust)
rr <- attr(panel, "recut_report")
if (!is.null(rr)) {
  add(""); add("=== episode recut, after wrap subtraction ===")
  add("  active weeks under the 28-week rule as written : %d", rr$active_weeks_rule)
  add("  active weeks if activity were volume-only      : %d", rr$active_weeks_volumeonly)
  add("  weeks held open by tx_count alone              : %d", rr$weeks_held_by_tx_count)
  add("  episodes, rule as written                      : %d", rr$episodes_rule)
  add("  episodes, volume-only predicate                : %d", rr$episodes_volumeonly)
  add("  The panel uses the rule AS WRITTEN. The volume-only column is reported")
  add("  so the predicate choice can be judged against a number, not assumed.")
}
add("panel: %d rows | %d episodes | %d addresses", nrow(panel),
    dplyr::n_distinct(panel$wallet),
    dplyr::n_distinct(sub("_ep\\d+$", "", as.character(panel$wallet))))
add("(the primary is %d rows / %d episodes -- a DIFFERENT roster, so these",
    nrow(primary), dplyr::n_distinct(primary$wallet))
add(" are expected to differ; this arm is a confirmatory refit, not a rebuild)")

saveRDS(panel, file.path(RERANK_OUT, "joint_model_data.rds"))
add(""); add("wrote joint_model_data.rds to %s", RERANK_OUT)
writeLines(L, file.path(RERANK_OUT, "rerank_report.txt"))
