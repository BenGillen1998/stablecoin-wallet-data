#!/usr/bin/env Rscript
# ============================================================
# p6_contract_flags.R -- decide EOA vs contract for each roster address, for the
# EOA/contract split tab:roles reports (task P6, sec:2.6).
#
#   ROSTER_RDS=<...basic_info.rds> OUT_DIR_P=<...> Rscript p6_contract_flags.R
#
# WHY THIS IS NOT A ONE-LINER. The clean answer is eth_getCode against an
# archive node, which we do not have here. So it is inferred from the chain data
# already on disk, using three signals that are each SUFFICIENT for "contract"
# and never fire for a plain EOA:
#
#   CREATE   the address is the to_address of a trace_type = 'create'. This is
#            the definitional one: the address came into existence as code.
#   DELEGATE the address is the to_address of a delegatecall / callcode /
#            staticcall. Those opcodes execute code at the target; an EOA target
#            would be a no-op no rational caller performs at scale.
#   TOKEN    the address appears as an erc20 token_address, i.e. it emitted
#            Transfer logs as the token itself.
#
# THE ASYMMETRY IS THE POINT, and it is stated in the output rather than hidden.
# Any signal firing PROVES contract. No signal firing does NOT prove EOA -- it
# means "no evidence of code in this window". A contract deployed before the
# trace history starts, that is never delegated into and issues no token, is
# indistinguishable here from an EOA. The emitted column is therefore
# `is_contract` with an explicit `evidence` column, and the report gives the
# count resting on no evidence so the paper can say "at least N" rather than a
# number it cannot support.
#
# COST: one pass over the trace parquet (~2 h; the erc20 pass is minutes). It is
# a full scan because the predicates are not partition keys.
# ============================================================

suppressMessages({ library(DBI); library(duckdb) })
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.character(a) && length(a) == 1L && (is.na(a) || !nzchar(a))) return(b)
  a
}
stamp <- function(...) cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), sprintf(...)))

ROSTER <- Sys.getenv("ROSTER_RDS")
if (!nzchar(ROSTER)) stop("set ROSTER_RDS to the roster basic_info.rds")
if (!file.exists(ROSTER)) stop("missing roster: ", ROSTER)
ETH <- Sys.getenv("ETH_DIR") %||% file.path(Sys.getenv("DATA_ROOT"), "eth")
OUT <- Sys.getenv("OUT_DIR_P") %||% "p6_out"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

b <- readRDS(ROSTER)
cn <- intersect(c("wallet", "address", "id"), names(b))
if (!length(cn)) stop("no address column in ", ROSTER)
addr <- unique(tolower(as.character(b[[cn[1]]])))
addr <- addr[!is.na(addr) & grepl("^0x[0-9a-f]{40}$", addr)]
stamp("roster: %d addresses from %s", length(addr), basename(ROSTER))

con <- dbConnect(duckdb::duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, sprintf("PRAGMA temp_directory='%s';",
                       Sys.getenv("DUCK_TMP") %||% file.path(Sys.getenv("SCRATCH"), "p6_flags")))
mem <- Sys.getenv("DUCK_MEM"); if (nzchar(mem))
  dbExecute(con, sprintf("PRAGMA memory_limit='%s';", mem))
duckdb_register(con, "roster", data.frame(wallet = addr), overwrite = TRUE)

tr_glob <- file.path(ETH, "trace", "*.parquet")
er_glob <- file.path(ETH, "erc20", "*.parquet")
sch <- function(g) dbGetQuery(con, sprintf(
  "DESCRIBE SELECT * FROM read_parquet('%s')", Sys.glob(g)[1]))$column_name

# Introspect both call-type spellings, as the collector does. NEVER trace_type
# for the delegate signal -- that is a different field (call/create/suicide/
# reward) and picking it by schema order cost a cluster round-trip on
# 2026-08-18. Here BOTH fields are wanted, for different signals, so name them
# separately and assert each.
ts <- sch(tr_glob)
cc <- ts[tolower(ts) %in% c("call_type", "calltype")]
tt <- ts[tolower(ts) %in% c("trace_type", "tracetype")]
if (!length(tt)) stop("trace parquet has no trace_type column -- cannot detect CREATE. Columns: ",
                      paste(ts, collapse = ", "))
if (!length(cc)) stamp("NOTE: no call_type column -- the DELEGATE signal is unavailable")
stamp("trace columns: trace_type = '%s' | call_type = '%s'", tt[1],
      if (length(cc)) cc[1] else "(absent)")

stamp("[1/3] CREATE signal (one trace scan) ...")
cre <- dbGetQuery(con, sprintf("
  SELECT DISTINCT lower(to_address) AS address
  FROM read_parquet('%s')
  WHERE lower(CAST(%s AS VARCHAR)) = 'create'
    AND lower(to_address) IN (SELECT wallet FROM roster)", tr_glob, tt[1]))$address
stamp("  create: %d", length(cre))

del <- character(0)
if (length(cc)) {
  stamp("[2/3] DELEGATE signal ...")
  del <- dbGetQuery(con, sprintf("
    SELECT DISTINCT lower(to_address) AS address
    FROM read_parquet('%s')
    WHERE lower(CAST(%s AS VARCHAR)) IN ('delegatecall','callcode','staticcall')
      AND lower(to_address) IN (SELECT wallet FROM roster)", tr_glob, cc[1]))$address
  stamp("  delegate: %d", length(del))
} else stamp("[2/3] DELEGATE signal SKIPPED (no call_type column)")

stamp("[3/3] TOKEN signal (erc20 scan, minutes) ...")
es <- sch(er_glob)
tk <- es[tolower(es) %in% c("token_address", "contract_address", "address")]
tok <- character(0)
if (!length(tk)) {
  stamp("  NOTE: no token-address column in the erc20 parquet -- TOKEN signal unavailable")
} else {
  tok <- dbGetQuery(con, sprintf("
    SELECT DISTINCT lower(%s) AS address FROM read_parquet('%s')
    WHERE lower(%s) IN (SELECT wallet FROM roster)", tk[1], er_glob, tk[1]))$address
  stamp("  token: %d", length(tok))
}

ev <- vapply(addr, function(a) paste(c(
  if (a %in% cre) "create", if (a %in% del) "delegate", if (a %in% tok) "token"),
  collapse = "+"), character(1))
res <- data.frame(address = addr, is_contract = nzchar(ev),
                  evidence = ifelse(nzchar(ev), ev, "none"),
                  stringsAsFactors = FALSE)
utils::write.csv(res, file.path(OUT, "p6_contract_flags.csv"), row.names = FALSE)

n_c <- sum(res$is_contract); n_n <- sum(!res$is_contract)
L <- c(
  sprintf("p6_contract_flags.R on %s", format(Sys.time())),
  sprintf("roster: %s (md5 %s)", ROSTER, tools::md5sum(ROSTER)[[1]]),
  sprintf("addresses: %d", nrow(res)),
  "",
  sprintf("  contract (some signal fired): %d (%.1f%%)", n_c, 100 * n_c / nrow(res)),
  sprintf("    create   : %d", length(cre)),
  sprintf("    delegate : %d", length(del)),
  sprintf("    token    : %d", length(tok)),
  sprintf("  no evidence of code         : %d (%.1f%%)", n_n, 100 * n_n / nrow(res)),
  "",
  "READ THE SECOND NUMBER AS 'NO EVIDENCE', NOT AS 'EOA'. A signal firing proves",
  "contract; none firing proves nothing. A contract deployed before the trace",
  "history begins, never delegated into and issuing no token, looks exactly like",
  "an EOA here. The paper can say 'at least N of the roster are contracts'; it",
  "cannot say the remainder are externally owned without eth_getCode.")
writeLines(L, file.path(OUT, "p6_contract_flags_report.txt"))
cat(paste(L, collapse = "\n"), "\n")
stamp("done -> %s", OUT)
