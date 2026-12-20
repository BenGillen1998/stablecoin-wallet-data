#!/usr/bin/env Rscript
# ============================================================
# build_dwell_roster.R -- materialise a WALLET_INFO_RDS for a rebuilt panel so
# sc_holding_collect.R can be pointed at that panel's roster.
#
#   PANEL_RDS=<.../joint_model_data.rds> OUT_ROSTER=<....rds> Rscript build_dwell_roster.R
#
# WHY THIS EXISTS. The dwell model (task C) reads FIFO pieces that were
# collected for the ORIGINAL top-1000 roster. Any re-ranked roster contains
# addresses that collect never saw, and their pieces do not exist -- not as
# zeros, not as censored slices, simply absent. dwell_aft.R would still run and
# would still report, over whichever wallets happened to have pieces.
#
# THE ROSTER IS TAKEN FROM THE PANEL, NOT FROM THE RANKING. Those are different
# sets and the difference is the point: the ranking picks 1,000 addresses, the
# coverage gate admits those with daily rows, and the episode cut can drop an
# address whose every week fell outside a completed episode. Task C is a
# statement about the wallets that are IN the fitted panel, so the panel is the
# authority. Pass ROSTER_SRC=coverage to take the pre-gate ranking instead --
# useful only for measuring what the gate removed.
#
# Writes: $OUT_ROSTER, a data.frame with a `wallet` column, which is the entire
# contract sc_holding_collect.R needs (it reads bi$wallet, lowercases, and
# drops non-addresses).
# ============================================================

`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
stamp <- function(...) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), sprintf(...)))

PANEL <- Sys.getenv("PANEL_RDS")
if (!nzchar(PANEL)) stop("set PANEL_RDS to the arm's joint_model_data.rds")
if (!file.exists(PANEL)) stop("missing panel: ", PANEL)
OUT   <- Sys.getenv("OUT_ROSTER") %||% "dwell_roster_basic_info.rds"
SRC   <- Sys.getenv("ROSTER_SRC") %||% "panel"
ORIG  <- Sys.getenv("ORIG_ROSTER_RDS")     # optional, for the overlap report
REPORT <- Sys.getenv("ROSTER_REPORT") %||% file.path(dirname(OUT), "dwell_roster_report.txt")
dir.create(dirname(OUT), recursive = TRUE, showWarnings = FALSE)

L <- character(0)
add <- function(...) { s <- sprintf(...); cat(s, "\n"); L <<- c(L, s) }
add("build_dwell_roster.R on %s", format(Sys.time()))
add("panel  : %s", PANEL)
add("  md5  : %s", tools::md5sum(PANEL)[[1]])
add("source : %s", SRC)

if (identical(SRC, "coverage")) {
  cov_csv <- file.path(dirname(PANEL), "rerank_coverage.csv")
  if (!file.exists(cov_csv)) stop("ROSTER_SRC=coverage but no rerank_coverage.csv beside the panel")
  # colClasses='character' -- read.csv turns a 0x... address into a numeric and
  # every downstream join then misses in silence.
  cv <- utils::read.csv(cov_csv, stringsAsFactors = FALSE, colClasses = "character")
  addrs <- tolower(cv$address)
} else {
  md <- readRDS(PANEL)
  if (is.list(md) && !is.data.frame(md) && !is.null(md$data)) md <- md$data
  if (!"wallet" %in% names(md)) stop("panel has no `wallet` column")
  # The panel keys on EPISODE ids (addr_epN). Strip to the address; a roster of
  # episode ids would match nothing in the erc20 parquet and the collector would
  # report zero wallets rather than fail.
  addrs <- unique(tolower(sub("_ep\\d+$", "", as.character(md$wallet))))
}

bad <- addrs[is.na(addrs) | !grepl("^0x[0-9a-f]{40}$", addrs)]
if (length(bad)) {
  add("dropping %d non-address id(s): %s", length(bad),
      paste(utils::head(bad, 5), collapse = ", "))
  addrs <- setdiff(addrs, bad)
}
addrs <- sort(unique(addrs))
add(""); add("roster: %d addresses", length(addrs))
if (!length(addrs)) stop("empty roster -- refusing to write it")

# Overlap with the original roster says how much of this collect is genuinely
# new work, and it is the number that decides whether the run is worth its
# walltime. It is reported, never used to subset: a partial collect would leave
# the FIFO chunks covering two rosters at once.
if (nzchar(ORIG) && file.exists(ORIG)) {
  ob <- readRDS(ORIG)
  ow <- tolower(as.character(ob$wallet))
  ow <- ow[!is.na(ow) & grepl("^0x[0-9a-f]{40}$", ow)]
  add(""); add("=== against the original roster (%s) ===", basename(ORIG))
  add("  original            : %d", length(unique(ow)))
  add("  shared              : %d", length(intersect(addrs, ow)))
  add("  new (no FIFO pieces): %d", length(setdiff(addrs, ow)))
  add("  gone                : %d", length(setdiff(ow, addrs)))
  add("  The shared wallets still need re-collecting: FIFO is per-wallet but the")
  add("  pieces live in chunk files whose membership is split over the sorted")
  add("  roster, so they cannot be lifted out of the original run selectively.")
} else if (nzchar(ORIG)) {
  add(""); add("NOTE: ORIG_ROSTER_RDS set but not found (%s) -- overlap not reported", ORIG)
}

saveRDS(data.frame(wallet = addrs, stringsAsFactors = FALSE), OUT)
add(""); add("wrote %s", OUT)
add("  md5: %s", tools::md5sum(OUT)[[1]])
writeLines(L, REPORT)
stamp("done")
