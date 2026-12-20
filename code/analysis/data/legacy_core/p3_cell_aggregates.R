#!/usr/bin/env Rscript
# ============================================================
# p3_cell_aggregates.R -- per address x week x stream leg aggregates at each
# floor setting, from ONE scan. Feeds three things that would otherwise each
# need their own pass:
#
#   * P4's new side, UNFLOORED. The gate's premise is that neither the
#     delegatecall filter nor the wrap exclusion can reach an ERC-20 log. The $1
#     floor CAN, so the gate has to run BEFORE it -- on the unfloored stablecoin
#     aggregate, never on a floored panel against an unfloored reference.
#   * (b) of the conventions addendum: cells flipped positive -> zero.
#   * the floor identity: the built panel's floored cell must equal
#     (unfloored - dropped) here, per cell, per direction. That check is only
#     meaningful because these two numbers come from INDEPENDENT code paths --
#     this script and collect_tokenfix_activity.R. Computing both sides here
#     would make it a tautology.
#
#   ROSTER_RDS=<...basic_info.rds> PRICE_CSV=eth_price_weekly.csv \
#   OUT_DIR_P=<...> Rscript p3_cell_aggregates.R
#
# Emits, per address x week x stream, one column pair per floor:
#   v_ge_<f>  dollar volume of legs worth >= $f
#   n_ge_<f>  leg count of the same
# so v_ge_0 is unfloored, v_ge_1 is what the $1 build should contain, and
# (v_ge_0 - v_ge_1) is that cell's dropped dust.
# ============================================================

suppressMessages({ library(DBI); library(duckdb) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
stamp <- function(...) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), sprintf(...)))

ROSTER <- Sys.getenv("ROSTER_RDS")
if (!nzchar(ROSTER)) stop("set ROSTER_RDS")
if (!file.exists(ROSTER)) stop("missing roster: ", ROSTER)
ETH   <- Sys.getenv("ETH_DIR") %||% file.path(Sys.getenv("DATA_ROOT"), "eth")
PRICE <- Sys.getenv("PRICE_CSV") %||% "eth_price_weekly.csv"
CONV  <- Sys.getenv("CONVENTIONS_CSV") %||%
  file.path(Sys.getenv("DATA_ROOT"), "graph/most_active_wallets/tokenfix/token_scale_conventions.csv")
OUT   <- Sys.getenv("OUT_DIR_P") %||% "p3_cells"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
FLOORS <- as.numeric(strsplit(Sys.getenv("FLOORS", "0,1,100"), ",")[[1]])
FLOORS <- sort(unique(FLOORS[!is.na(FLOORS) & FLOORS >= 0]))
if (!0 %in% FLOORS) stop("FLOORS must include 0 -- it is the unfloored baseline")
# SC_ONLY skips the trace pass. The stablecoin side is minutes; the Ether side
# is ~30. When only P4's input is wanted, do not pay for the rest.
SC_ONLY <- identical(Sys.getenv("SC_ONLY"), "1")
DAY_LO <- "2020-01-06"; DAY_HI <- "2024-12-30"

# ---- the Ether leg definition: stated explicitly on every full run ----------
# UNTIL 2026-09-12 THE TRACE PASS HAD NO DELEGATECALL FILTER AND NO WRAP
# EXCLUSION, while every panel these cells describe has both: the nodcvol arm and
# all four cells (PRIMARY/R4/R5/R6) are built from EXCLUDE_DELEGATECALL=1 chunks,
# and rerank_panel_build.R subtracts legs whose counterparty is the WETH contract
# from the Ether streams. A full run would have reported (b)'s eth_in / eth_out --
# and item (e)'s -- on a leg set carrying the 12.57% / 16.81% phantom share and
# the wraps: numbers shaped like the panel's streams that are not the panel's
# streams. Caught before any full run on the final roster.
#
# NO DEFAULT FOR A FULL RUN. Defaulting either filter ON would silently change
# what the earlier full runs meant; defaulting OFF is the bug. A full run must
# say which it wants, and the report plus p3_ether_leg_definition.txt record the
# answer for the scripts that read these cells.
#   EXCLUDE_DELEGATECALL=1  trace legs whose call type is 'delegatecall' dropped;
#                           expression and whole-glob probe ported from
#                           collect_tokenfix_activity.R
#   EXCLUDE_WRAP=1          Ether legs -- trace AND WETH transfers -- whose
#                           counterparty is the WETH contract dropped, EXCEPT
#                           self-legs: flow_decomposition.R's class precedence
#                           puts 'self' above 'weth_contract'
# STABLECOIN LEGS ARE NEVER TOUCHED BY EITHER. Transfer logs have no delegatecall
# analogue, and the wrap rule is Ether-only (the 2026-09-09 carve-out). SC_ONLY
# runs may leave both unset and are then exactly what they were.
.flag <- function(v) { x <- Sys.getenv(v); if (nzchar(x)) x else NA_character_ }
for (v in c("EXCLUDE_DELEGATECALL", "EXCLUDE_WRAP")) {
  x <- .flag(v)
  if (!is.na(x) && !x %in% c("0", "1")) stop(v, " must be 0 or 1, not '", x, "'")
}
if (!SC_ONLY && (is.na(.flag("EXCLUDE_DELEGATECALL")) || is.na(.flag("EXCLUDE_WRAP"))))
  stop("a full run (SC_ONLY unset) must set EXCLUDE_DELEGATECALL and EXCLUDE_WRAP to 0 or 1.\n",
       "  The panel's Ether streams -- nodcvol and all four cells -- are 1 and 1. Unset,\n",
       "  the trace pass would carry delegatecall frames and wraps into eth_in / eth_out.")
EXCL_DC   <- identical(.flag("EXCLUDE_DELEGATECALL"), "1")
EXCL_WRAP <- identical(.flag("EXCLUDE_WRAP"), "1")
WETH <- "0xc02aaa39b223fe8d0a0e5c4f27ead9083c756cc2"
# Kept unless the counterparty is the WETH contract and the leg is not a self-leg.
# COALESCE because a NULL to_address (contract creation) must be KEPT: a bare
# NOT(NULL = ... AND ...) is NULL, and WHERE would drop the leg.
wrap_keep <- function(id, ctpy, only_if = NULL) {
  if (!EXCL_WRAP) return("")
  cond <- sprintf("COALESCE(%s, '') = '%s' AND COALESCE(%s, '') <> '%s'", ctpy, WETH, id, WETH)
  if (!is.null(only_if)) cond <- paste(only_if, "AND", cond)
  sprintf("AND NOT (%s)", cond)
}

for (f in c(PRICE, CONV)) if (!file.exists(f)) stop("missing ", f)
b <- readRDS(ROSTER)
cn <- intersect(c("wallet", "address", "id"), names(b))
addr <- unique(tolower(as.character(b[[cn[1]]])))
addr <- addr[!is.na(addr) & grepl("^0x[0-9a-f]{40}$", addr)]

con <- dbConnect(duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, sprintf("PRAGMA temp_directory='%s';",
                       Sys.getenv("DUCK_TMP") %||% file.path(Sys.getenv("SCRATCH"), "p3_cells")))
mem <- Sys.getenv("DUCK_MEM"); if (nzchar(mem))
  dbExecute(con, sprintf("PRAGMA memory_limit='%s';", mem))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")
duckdb_register(con, "roster", data.frame(wallet = addr), overwrite = TRUE)
stamp("roster: %d addresses | floors: %s | sc_only: %s",
      length(addr), paste(FLOORS, collapse = ","), SC_ONLY)

DC_FILTER_SQL <- ""
if (!SC_ONLY && EXCL_DC) {
  # Introspect: call_type in some vintages, calltype in others. NOT trace_type --
  # a different field (call/create/suicide/reward) that never carries
  # delegatecall, and it was picked by schema order on 2026-08-18.
  .tf <- Sys.glob(file.path(ETH, "trace", "*.parquet"))[1]
  if (is.na(.tf)) stop("EXCLUDE_DELEGATECALL=1 but no trace parquet under ", ETH)
  .sch <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", .tf))
  .cand <- .sch$column_name[tolower(.sch$column_name) %in% c("call_type", "calltype")]
  if (!length(.cand))
    stop("EXCLUDE_DELEGATECALL=1 but the trace parquet has no call-type column; columns: ",
         paste(.sch$column_name, collapse = ", "))
  DC_FILTER_SQL <- sprintf(
    "AND COALESCE(lower(CAST(%s AS VARCHAR)), '') <> 'delegatecall'", .cand[1])
  # Prove the filter bites, over the WHOLE glob: one partition probed 0 with the
  # correct column on 2026-08-18. LIMIT 1 in the subquery short-circuits.
  .n <- dbGetQuery(con, sprintf(
    "SELECT COUNT(*) AS n FROM (SELECT 1 FROM read_parquet('%s') WHERE lower(CAST(%s AS VARCHAR)) = 'delegatecall' LIMIT 1)",
    file.path(ETH, "trace", "*.parquet"), .cand[1]))$n
  if (.n == 0)
    stop("the call-type column '", .cand[1], "' matched zero delegatecall rows across the trace glob -- ",
         "the filter would be a no-op and eth_in / eth_out would silently keep the phantom legs")
  stamp("EXCLUDE_DELEGATECALL=1 -- trace legs filtered on %s <> 'delegatecall'", .cand[1])
}
ETHER_DEF <- if (SC_ONLY) {
  sprintf("SC_ONLY -- no trace pass; WETH-transfer cells %s WETH-contract counterparty legs",
          if (EXCL_WRAP) "exclude" else "include")
} else {
  sprintf("delegatecall frames %s | WETH-contract counterparty legs %s",
          if (EXCL_DC) "EXCLUDED" else "INCLUDED", if (EXCL_WRAP) "EXCLUDED" else "INCLUDED")
}
stamp("ether legs: %s", ETHER_DEF)

# comment.char and the column BY NAME -- the file heads with four '#' lines and
# its second column is n_days (= 7). Both bit on 2026-09-09.
pw <- utils::read.csv(PRICE, stringsAsFactors = FALSE, comment.char = "#")
cw <- intersect(c("week", "date"), names(pw))
cp <- intersect(c("vwap_usd", "price_usd", "eth_price", "px"), names(pw))
if (!length(cw) || !length(cp))
  stop(PRICE, " needs a week column and a named price column; found: ",
       paste(names(pw), collapse = ", "))
pw <- data.frame(week = as.Date(pw[[cw[1]]]), px = as.numeric(pw[[cp[1]]]))
pw <- pw[!is.na(pw$week) & !is.na(pw$px) & pw$px > 0, ]
if (stats::median(pw$px) < 50 || stats::median(pw$px) > 20000)
  stop(sprintf("median price %.4g from '%s' is not an ETH series", stats::median(pw$px), cp[1]))
wk <- seq(as.Date(DAY_LO), as.Date(DAY_HI) - 1, by = "week")
if (length(setdiff(format(wk), format(pw$week))))
  stop(PRICE, " does not cover every week in [", DAY_LO, ", ", DAY_HI, ")")
duckdb_register(con, "price_tbl", pw, overwrite = TRUE)

sfx <- function(t) gsub("[.]", "p", format(t, scientific = FALSE))
cases <- paste(vapply(FLOORS, function(t) sprintf(
  "SUM(CASE WHEN usd >= %.10g THEN usd ELSE 0 END) AS v_ge_%s,
   SUM(CASE WHEN usd >= %.10g THEN 1 ELSE 0 END)   AS n_ge_%s",
  t, sfx(t), t, sfx(t)), character(1)), collapse = ",\n")

# ---- which ERC-20 extract (note B, 2026-10-06) -------------------------------
# UNSET = THE RAW EXTRACT, and the ERC-20 query below is then character for
# character what it was: every inserted fragment is empty and the relation is
# the old read_parquet() text.
#   ERC20_SOURCE=dedup         note A's deduplicated copy, through erc20_source.R
#                              (beside this script; it pins DEDUP_SET_MD5)
#   ERC20_WEIGHT=multiplicity  each leg weighted by its key's multiplicity, which
#                              is what the RAW extract held: run beside the
#                              unweighted pass, it must reproduce the adopted cells
#                              -- the gate that the copy and this pass agree.
#                              SC_ONLY only; a trace leg has no multiplicity.
.er_src <- Sys.getenv("ERC20_SOURCE")
ER_REL <- sprintf("read_parquet('%s/erc20/*.parquet')", ETH)
ER_LABEL <- NA_character_
if (nzchar(.er_src) && !identical(.er_src, "raw")) {
  if (!file.exists("erc20_source.R"))
    stop("ERC20_SOURCE=", .er_src, " needs erc20_source.R beside this script")
  source("erc20_source.R")
  .es <- erc20_source(ETH); ER_REL <- .es$rel; ER_LABEL <- .es$label
}
ER_W <- Sys.getenv("ERC20_WEIGHT")
if (nzchar(ER_W)) {
  if (!identical(ER_W, "multiplicity")) stop("ERC20_WEIGHT must be unset or 'multiplicity', not '", ER_W, "'")
  if (!identical(.er_src, "dedup")) stop("ERC20_WEIGHT=multiplicity needs ERC20_SOURCE=dedup")
  if (!SC_ONLY && !identical(Sys.getenv("TRACE_WEIGHT"), "multiplicity"))
    stop("ERC20_WEIGHT=multiplicity is for SC_ONLY runs, or a full run whose traces are weighted too ",
         "(TRACE_SOURCE=dedup TRACE_WEIGHT=multiplicity): a raw trace leg carries no multiplicity")
  ER_LABEL <- paste(ER_LABEL, "| every leg WEIGHTED by its key's multiplicity (= the raw extract)")
}
W_E  <- if (nzchar(ER_W)) ",\n         CAST(multiplicity AS DOUBLE) AS w" else ""
W_J  <- if (nzchar(ER_W)) ", e.w" else ""
W_L1 <- if (nzchar(ER_W)) ", j.w AS w" else ""
W_L2 <- if (nzchar(ER_W)) ", j.w" else ""
cases_er <- if (!nzchar(ER_W)) cases else paste(vapply(FLOORS, function(t) sprintf(
  "SUM(CASE WHEN usd >= %.10g THEN usd * w ELSE 0 END) AS v_ge_%s,
   SUM(CASE WHEN usd >= %.10g THEN w ELSE 0 END)   AS n_ge_%s",
  t, sfx(t), t, sfx(t)), character(1)), collapse = ",\n")
if (!is.na(ER_LABEL)) stamp("erc20 : %s", ER_LABEL)

# ---- which trace extract (2026-10-06, Ben: deduplicate the traces) ------------
# UNSET = THE RAW EXTRACT, and the trace query below is then character for
# character what it was: every inserted fragment is empty and the relation is
# the old read_parquet() text.
#   TRACE_SOURCE=dedup         trace_dd_extract.R's copy, through trace_source.R
#                              (beside this script; it pins TRACE_DD_SET_MD5 and
#                              refuses a roster outside the copy's scope)
#   TRACE_WEIGHT=multiplicity  each trace leg weighted by its key's multiplicity --
#                              the raw rows -- as ERC20_WEIGHT does for ERC-20; a
#                              full run weights both extracts or neither
.tr_src <- Sys.getenv("TRACE_SOURCE")
TR_REL <- sprintf("read_parquet('%s/trace/*.parquet')", ETH)
TR_LABEL <- NA_character_
if (nzchar(.tr_src) && !identical(.tr_src, "raw")) {
  if (SC_ONLY) stop("TRACE_SOURCE=", .tr_src, " is set, but an SC_ONLY run reads no trace")
  if (!file.exists("trace_source.R"))
    stop("TRACE_SOURCE=", .tr_src, " needs trace_source.R beside this script")
  source("trace_source.R")
  .ts <- trace_source(ETH); trace_scope_check(.ts, addr); TR_REL <- .ts$rel; TR_LABEL <- .ts$label
}
TR_W <- Sys.getenv("TRACE_WEIGHT")
if (nzchar(TR_W)) {
  if (!identical(TR_W, "multiplicity")) stop("TRACE_WEIGHT must be unset or 'multiplicity', not '", TR_W, "'")
  if (!identical(.tr_src, "dedup")) stop("TRACE_WEIGHT=multiplicity needs TRACE_SOURCE=dedup")
  TR_LABEL <- paste(TR_LABEL, "| every leg WEIGHTED by its key's multiplicity (= the raw extract)")
}
if (!SC_ONLY && nzchar(ER_W) != nzchar(TR_W))
  stop("a full run weights both extracts or neither (ERC20_WEIGHT, TRACE_WEIGHT)")
W_TE <- if (nzchar(TR_W)) ",\n           CAST(multiplicity AS DOUBLE) AS w" else ""
W_T1 <- if (nzchar(TR_W)) ", t.w AS w" else ""
W_T2 <- if (nzchar(TR_W)) ", t.w" else ""
cases_tr <- if (!nzchar(TR_W)) cases else paste(vapply(FLOORS, function(t) sprintf(
  "SUM(CASE WHEN usd >= %.10g THEN usd * w ELSE 0 END) AS v_ge_%s,
   SUM(CASE WHEN usd >= %.10g THEN w ELSE 0 END)   AS n_ge_%s",
  t, sfx(t), t, sfx(t)), character(1)), collapse = ",\n")
if (!is.na(TR_LABEL)) stamp("traces: %s", TR_LABEL)

cv <- utils::read.csv(CONV, stringsAsFactors = FALSE, colClasses = "character")
cv$dec <- as.integer(cv$decimals %||% cv$dec)
cv$is_weth <- toupper(cv$symbol) == "WETH"
coins <- paste(sprintf("('%s',%d,%s)", tolower(cv$token_address), cv$dec,
                       ifelse(cv$is_weth, "TRUE", "FALSE")), collapse = ",")

stamp("[1/2] erc20 legs -> stablecoin and WETH cells ...")
er <- dbGetQuery(con, sprintf("
WITH coins(token_address, dec, is_weth) AS (VALUES %s),
e AS (
  SELECT lower(erc20_from) AS f, lower(erc20_to) AS tw, lower(token_address) AS ta,
         TRY_CAST(raw_value AS DOUBLE) AS raw_v,
         DATE_TRUNC('week', CAST(block_timestamp AS TIMESTAMP)) AS week%s
  FROM %s
  WHERE COALESCE(TRY_CAST(raw_value AS DOUBLE), 0) > 0
    AND block_timestamp >= TIMESTAMP '%s' AND block_timestamp < TIMESTAMP '%s'
    AND (lower(erc20_from) IN (SELECT wallet FROM roster)
      OR lower(erc20_to)   IN (SELECT wallet FROM roster))
), j AS (
  SELECT e.f, e.tw, e.week, c.is_weth, e.raw_v / POWER(10.0, c.dec) AS units%s
  FROM e JOIN coins c ON e.ta = c.token_address
), legs AS (
  SELECT j.f AS address, j.week,
         CASE WHEN j.is_weth THEN 'eth_out' ELSE 'sc_out' END AS stream,
         CASE WHEN j.is_weth THEN j.units * p.px ELSE j.units END AS usd%s
  FROM j JOIN price_tbl p ON p.week = j.week
  WHERE j.f IN (SELECT wallet FROM roster) %s
  UNION ALL
  SELECT j.tw, j.week,
         CASE WHEN j.is_weth THEN 'eth_in' ELSE 'sc_in' END,
         CASE WHEN j.is_weth THEN j.units * p.px ELSE j.units END%s
  FROM j JOIN price_tbl p ON p.week = j.week
  WHERE j.tw IN (SELECT wallet FROM roster) %s
)
SELECT address, CAST(week AS DATE) AS week, stream,
%s
FROM legs GROUP BY 1,2,3", coins, W_E, ER_REL, DAY_LO, DAY_HI, W_J, W_L1,
  wrap_keep("j.f", "j.tw", only_if = "j.is_weth"), W_L2,
  wrap_keep("j.tw", "j.f", only_if = "j.is_weth"), cases_er))
stamp("  erc20 cells: %d", nrow(er))

tr <- er[0, ]
if (!SC_ONLY) {
  stamp("[2/2] trace legs -> Ether cells (the long pass) ...")
  tr <- dbGetQuery(con, sprintf("
  WITH t AS (
    SELECT lower(from_address) AS f, lower(to_address) AS tw,
           CAST(try_cast(value_wei AS DECIMAL(38,0)) AS DOUBLE) / 1e18 AS eth,
           DATE_TRUNC('week', CAST(block_timestamp AS TIMESTAMP)) AS week%s
    FROM %s
    WHERE COALESCE(try_cast(value_wei AS DECIMAL(38,0)), 0) > 0
      %s
      AND block_timestamp >= TIMESTAMP '%s' AND block_timestamp < TIMESTAMP '%s'
      AND (lower(from_address) IN (SELECT wallet FROM roster)
        OR lower(to_address)   IN (SELECT wallet FROM roster))
  ), legs AS (
    SELECT t.f AS address, t.week, 'eth_out' AS stream, t.eth * p.px AS usd%s
    FROM t JOIN price_tbl p ON p.week = t.week WHERE t.f IN (SELECT wallet FROM roster) %s
    UNION ALL
    SELECT t.tw, t.week, 'eth_in', t.eth * p.px%s
    FROM t JOIN price_tbl p ON p.week = t.week WHERE t.tw IN (SELECT wallet FROM roster) %s
  )
  SELECT address, CAST(week AS DATE) AS week, stream,
  %s
  FROM legs GROUP BY 1,2,3", W_TE, TR_REL, DC_FILTER_SQL, DAY_LO, DAY_HI,
    W_T1, wrap_keep("t.f", "t.tw"), W_T2, wrap_keep("t.tw", "t.f"), cases_tr))
  stamp("  trace cells: %d", nrow(tr))
} else stamp("[2/2] trace pass SKIPPED (SC_ONLY=1)")

# Ether reaches the panel from BOTH paths -- trace value legs and WETH transfers
# -- and the panel folds them into one stream, so they are summed here for the
# same reason. Reporting them apart would give two numbers, neither of which is
# the stream anything downstream compares against.
all <- rbind(er, tr)
num <- setdiff(names(all), c("address", "week", "stream"))
agg <- stats::aggregate(all[, num, drop = FALSE],
                        by = list(address = all$address, week = all$week,
                                  stream = all$stream), FUN = sum)
stamp("combined cells: %d over %d addresses", nrow(agg), length(unique(agg$address)))

f_out <- file.path(OUT, "p3_cell_aggregates.csv")
utils::write.csv(agg, f_out, row.names = FALSE)
# Machine-readable, beside the cells: floor_accounting_e.R refuses to report
# Ether streams from cells whose leg definition is not the panel's.
writeLines(c(sprintf("SC_ONLY=%d", as.integer(SC_ONLY)),
             sprintf("EXCLUDE_DELEGATECALL=%s", if (SC_ONLY) "NA" else as.integer(EXCL_DC)),
             sprintf("EXCLUDE_WRAP=%d", as.integer(EXCL_WRAP)),
             sprintf("roster=%s", basename(ROSTER)),
             sprintf("roster_md5=%s", tools::md5sum(ROSTER)[[1]]),
             # only off the raw extract (note B): which ERC-20 copy, and whether weighted
             if (!is.na(ER_LABEL)) c(sprintf("ERC20_SOURCE=%s", .er_src),
                                     sprintf("ERC20_WEIGHT=%s", if (nzchar(ER_W)) ER_W else "none"),
                                     sprintf("DEDUP_SET_MD5=%s", .es$set_md5)),
             # only off the raw traces (2026-10-06): which trace copy, and whether weighted
             if (!is.na(TR_LABEL)) c(sprintf("TRACE_SOURCE=%s", .tr_src),
                                     sprintf("TRACE_WEIGHT=%s", if (nzchar(TR_W)) TR_W else "none"),
                                     sprintf("TRACE_DD_SET_MD5=%s", .ts$set_md5))),
           file.path(OUT, "p3_ether_leg_definition.txt"))

# ---- (b): cells the floor turns inactive -----------------------------------
L <- c(sprintf("p3_cell_aggregates.R on %s", format(Sys.time())),
       sprintf("roster: %s (%d addresses)", basename(ROSTER), length(addr)),
       sprintf("price : %s (md5 %s)", basename(PRICE), tools::md5sum(PRICE)[[1]]),
       sprintf("cells : %d | floors: %s%s", nrow(agg), paste(FLOORS, collapse = ", "),
               if (SC_ONLY) " | SC_ONLY (Ether cells absent)" else ""),
       sprintf("ether legs: %s", ETHER_DEF),
       if (!is.na(ER_LABEL)) sprintf("erc20 : %s", ER_LABEL),
       "", "=== (b) cells driven from positive to zero by the floor ===",
       sprintf("  %-9s %-9s %12s %12s %12s", "floor", "stream", "positive", "-> zero", "share"))
rows <- list()
# UNDER SC_ONLY THE ETHER ROWS ARE WETH-TRANSFER LEGS ALONE. The panel's Ether
# streams are trace legs PLUS WETH transfers, so an eth_ row here would be a
# fraction of the real one while looking like the whole thing -- a partial table
# that reads as complete, which is the failure mode this project keeps paying
# for. Emit them only when the trace pass actually ran.
streams_b <- sort(unique(agg$stream))
if (SC_ONLY) {
  dropped_streams <- grep("^eth_", streams_b, value = TRUE)
  streams_b <- setdiff(streams_b, dropped_streams)
  if (length(dropped_streams))
    L <- c(L, sprintf("  (%s omitted: SC_ONLY means Ether = WETH transfers only,",
                      paste(dropped_streams, collapse = ", ")),
           "   not the panel's trace + WETH streams. Rerun without SC_ONLY for those.)")
}
for (t in setdiff(FLOORS, 0)) {
  for (s in streams_b) {
    d <- agg[agg$stream == s, ]
    pos <- sum(d$v_ge_0 > 0)
    zer <- sum(d$v_ge_0 > 0 & d[[paste0("v_ge_", sfx(t))]] == 0)
    L <- c(L, sprintf("  $%-8.2f %-9s %12d %12d %11.4f%%", t, s, pos, zer,
                      100 * zer / max(pos, 1L)))
    rows[[length(rows) + 1L]] <- data.frame(
      item = "b_cells_to_zero", floor_usd = t, stream = s,
      positive_cells = pos, cells_to_zero = zer,
      share_of_positive = zer / max(pos, 1L), stringsAsFactors = FALSE)
  }
}
utils::write.csv(do.call(rbind, rows), file.path(OUT, "p3_b_cells_to_zero.csv"),
                 row.names = FALSE)
L <- c(L, "",
  "(b) is what the paper reports, not (a). A cell going to zero is a wallet-week",
  "that stops being active, which moves participation -- (a) only says how much",
  "dust there was.",
  "",
  sprintf("wrote %s", f_out),
  "  v_ge_0 is the UNFLOORED cell -- that is P4's new side, and the gate must run",
  "  on it rather than on a floored panel against an unfloored reference.",
  "  (v_ge_0 - v_ge_1) is the cell's dropped dust, for the floor identity.")
writeLines(L, file.path(OUT, "p3_cell_aggregates_report.txt"))
cat(paste(L, collapse = "\n"), "\n")
stamp("done -> %s", OUT)
