#!/usr/bin/env Rscript
# ============================================================
# p6_build_roles_roster.R -- a basic_info RDS carrying the four columns
# wallet_roles.R actually needs: wallet, rank, tx_total, wei_total.
#
#   ROSTER_RDS=<...basic_info.rds> NODC_PARQUET=<wallet_activity_nodelegate.parquet> \
#   OUT_ROSTER=<...rds> Rscript p6_build_roles_roster.R
#
# WHY IT IS NEEDED. build_flow_roster.R emits `wallet` alone -- that is all
# flow_decomposition.R reads. wallet_roles.R does
#     merge(out, bi[, c("wallet", "rank", "tx_total", "wei_total")])
# at line 388 and dies with "undefined columns selected" on a one-column roster.
# The activity columns are not decoration there: tx_share_pct and eth_share_pct
# in wallet_roles_summary.csv are computed from them, and tab:roles quotes both.
#
# THE MEASURES COME FROM THE RANKING SOURCE, on the NO-DELEGATECALL metric --
# tx_total_nodc and wei_total_nodc, the same columns the roster was selected by.
# Using the delegatecall-INCLUSIVE pair would put phantom volume back into the
# role shares after it had been removed from the roster, so tab:roles would
# describe a population selected one way and weighted another.
#
# RANK IS RECOMPUTED WITHIN THE ROSTER (1..N), not carried from the universe.
# wallet_roles.R only orders by it.
# ============================================================

suppressMessages({ library(DBI); library(duckdb) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
stamp <- function(...) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), sprintf(...)))

ROSTER <- Sys.getenv("ROSTER_RDS")
NODC   <- Sys.getenv("NODC_PARQUET")
OUT    <- Sys.getenv("OUT_ROSTER") %||% "roles_basic_info.rds"
if (!nzchar(ROSTER)) stop("set ROSTER_RDS")
if (!nzchar(NODC))   stop("set NODC_PARQUET (wallet_activity_nodelegate.parquet)")
for (f in c(ROSTER, NODC)) if (!file.exists(f)) stop("missing ", f)
dir.create(dirname(OUT), recursive = TRUE, showWarnings = FALSE)

b <- readRDS(ROSTER)
cn <- intersect(c("wallet", "address", "id"), names(b))
if (!length(cn)) stop("no address column in ", ROSTER)
addr <- unique(tolower(as.character(b[[cn[1]]])))
addr <- addr[!is.na(addr) & grepl("^0x[0-9a-f]{40}$", addr)]
stamp("roster: %d addresses", length(addr))

con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
d <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", NODC))$column_name
pick <- function(cands, what) {
  h <- cands[cands %in% d]
  if (!length(h)) stop("no ", what, " column in ", NODC, " (looked for ",
                       paste(cands, collapse = ", "), "); found: ",
                       paste(d, collapse = ", "))
  h[1]
}
c_id <- pick(c("wallet", "address", "id"), "address")
c_tx <- pick(c("tx_total_nodc", "tx_nodc"), "no-delegatecall tx count")
c_wei <- pick(c("wei_total_nodc", "wei_nodc"), "no-delegatecall wei total")
# Same refusal rerank_panel_build.R makes: a delegatecall-INCLUSIVE measure here
# would silently reintroduce the phantom volume into the role shares.
for (nm in c(c_tx, c_wei))
  if (!grepl("nodc|no_delegate", nm))
    stop("refusing to weight roles by '", nm, "' -- that is delegatecall-inclusive")
stamp("measures: %s / %s (id = %s)", c_tx, c_wei, c_id)

duckdb_register(con, "roster", data.frame(wallet = addr), overwrite = TRUE)
r <- dbGetQuery(con, sprintf(
  "SELECT lower(%s) AS wallet, %s AS tx_total, %s AS wei_total
   FROM read_parquet('%s')
   WHERE lower(%s) IN (SELECT wallet FROM roster)", c_id, c_tx, c_wei, NODC, c_id))

miss <- setdiff(addr, r$wallet)
if (length(miss)) {
  # A roster address absent from the ranking source cannot have been ranked by
  # it. Carrying it with zero activity would understate every share; dropping it
  # silently would shrink the roster. Stop.
  stop(sprintf("%d roster address(es) are absent from %s, e.g. %s.\n  The roster and the ranking source disagree -- they must be the same vintage.",
               length(miss), basename(NODC), paste(utils::head(miss, 3), collapse = ", ")))
}
r <- r[order(-r$tx_total, r$wallet), ]
r$rank <- seq_len(nrow(r))
r <- r[, c("wallet", "rank", "tx_total", "wei_total")]

tmp <- paste0(OUT, ".tmp.", Sys.getpid())
saveRDS(r, tmp)
if (!file.rename(tmp, OUT)) { unlink(tmp); stop("could not rename ", tmp, " -> ", OUT) }
stamp("wrote %s | %d rows | md5 %s", OUT, nrow(r), tools::md5sum(OUT)[[1]])
cat(sprintf("  tx_total  : min %s | median %s | max %s\n",
            format(min(r$tx_total), big.mark = ","),
            format(stats::median(r$tx_total), big.mark = ","),
            format(max(r$tx_total), big.mark = ",")))
cat(sprintf("  eth_total : %.4g ETH across the roster\n", sum(r$wei_total) / 1e18))
