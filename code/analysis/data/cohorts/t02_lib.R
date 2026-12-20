# t02_lib.R -- helpers for the T2 cohort scripts: the plan, the DuckDB connection, the stage's relation, roster reading.
# Every constant of the design comes from analysis_plan.json (PLAN_JSON); printed reference numbers come from REFS_JSON.
suppressMessages({ library(DBI); library(duckdb); library(jsonlite) })
source("rt_lib.R")
PLAN <- jsonlite::fromJSON(Sys.getenv("PLAN_JSON", "analysis_plan.json"), simplifyVector = TRUE)
P <- PLAN$params
REFS <- if (nzchar(Sys.getenv("REFS_JSON"))) jsonlite::fromJSON(Sys.getenv("REFS_JSON"), simplifyVector = TRUE) else NULL
q <- function(s) gsub("'", "''", s)
f0 <- function(x) formatC(as.numeric(x), format = "f", digits = 0, big.mark = ",")
ADDR_RE <- "^0x[0-9a-f]{40}$"
SENT_SQL <- paste(sprintf("'%s'", P$sentinels), collapse = ",")
ZERO <- P$zero_address
CAP <- P$leg_cap_usd
FLOOR <- P$floor_usd
WINDOW_SQL <- sprintf("ts >= TIMESTAMP '%s' AND ts < TIMESTAMP '%s'", P$win_lo, P$win_hi)
stage_rel <- function(d) sprintf("read_parquet('%s/ym=*/part.parquet', hive_partitioning = false)", q(d))
duck_open <- function() {
  con <- dbConnect(duckdb::duckdb())
  tmp <- Sys.getenv("DUCK_TMP")
  if (nzchar(tmp)) { dir.create(tmp, recursive = TRUE, showWarnings = FALSE); dbExecute(con, sprintf("PRAGMA temp_directory='%s';", q(tmp))) }
  if (nzchar(Sys.getenv("DUCK_MEM"))) dbExecute(con, sprintf("PRAGMA memory_limit='%s';", Sys.getenv("DUCK_MEM")))
  if (nzchar(Sys.getenv("DUCK_THREADS"))) dbExecute(con, sprintf("PRAGMA threads=%d;", as.integer(Sys.getenv("DUCK_THREADS"))))
  dbExecute(con, "PRAGMA preserve_insertion_order=false;")
  con
}
# a CSV headed by # lines: skip exactly the leading # lines, never comment.char (a name tag can carry a #)
read_hdr <- function(path, ...) {
  L <- readLines(path, n = 100L, warn = FALSE, encoding = "UTF-8")
  k <- sum(cumprod(startsWith(L, "#")))
  utils::read.csv(path, skip = k, comment.char = "", stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE, ...)
}
read_roster <- function(path) {
  x <- read_hdr(path, colClasses = c(address = "character"))
  if (!"address" %in% names(x)) stop(path, " has no address column")
  if (any(!grepl(ADDR_RE, x$address))) stop(path, " holds a value that is not an address")
  if (anyDuplicated(x$address)) stop(path, " repeats an address")
  x
}
register_roster <- function(con, name, wallets) {
  duckdb_register(con, paste0(name, "_df"), data.frame(wallet = wallets, stringsAsFactors = FALSE), overwrite = TRUE)
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE %s AS SELECT DISTINCT wallet FROM %s_df", name, name))
}
tok_group <- function(t) ifelse(t %in% c("USDC", "USDT", "DAI"), t, "rest (16 others)")
# "prints as x": within half a printed unit (silent-failure trap 38)
prints_as <- function(got, x, unit) abs(got - x) <= unit / 2 * (1 + 1e-9)
