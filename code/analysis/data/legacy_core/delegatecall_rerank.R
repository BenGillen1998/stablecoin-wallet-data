#!/usr/bin/env Rscript
# ============================================================
# delegatecall_rerank.R -- RUN ON THE HPC. Follow-up item 4: delegatecall
# re-ranking audit. The trace-incidence ranking counts value-bearing legs
# INCLUDING delegatecall frames, which carry the caller's value without
# moving it (phantom volume; 143.6M panel-touching delegatecall legs, of
# which the Tornado library is only 5.3%). This script:
#
#   [1] recomputes the FULL-population per-wallet activity metric twice --
#       as-published (all call types, replicating the original generator:
#       value>0, both legs, NOT deduplicated, window 2020-2025) and
#       EXCLUDING delegatecall frames -- and writes both to parquet;
#   [2] reports membership changes in the top-500 / 1,000 / 2,000 under
#       the no-delegatecall metric (entrants/leavers with both ranks);
#   [3] reports per-address phantom shares for the CURRENT top-1000
#       (delegatecall legs and wei as a share of the wallet's total),
#       joined with wallet_roles.csv names.
#
# Sanity gate: the all-calls top-1000 recomputed here must match
# basic_info's set (symmetric difference reported; abort if > 4, the
# boundary-tie tolerance used by select_next1000).
#
# Outputs ($CHECK_OUT): wallet_activity_nodelegate.parquet,
#   rerank_membership_changes.csv, rerank_summary.txt,
#   delegatecall_phantom_share.csv
# Needs in the job dir: wallet_roles.csv
# ============================================================

suppressMessages({ library(DBI); library(duckdb) })
`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
stamp <- function(msg) cat(sprintf("[%s] %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), msg))

maw_dir <- Sys.getenv("MAW_DIR") %||%
  file.path(Sys.getenv("DATA_ROOT"), "graph/most_active_wallets")
eth_dir <- Sys.getenv("ETH_DIR") %||% file.path(Sys.getenv("DATA_ROOT"), "eth")
out_dir <- Sys.getenv("CHECK_OUT") %||% file.path(maw_dir, "paper_checks")
bi_path <- Sys.getenv("BASIC_INFO_RDS") %||%
  file.path(maw_dir, "1000_most_active_wallets_basic_info.rds")
n1k_path <- Sys.getenv("NEXT1000_RDS") %||%
  file.path(maw_dir, "top2000", "next1000_wallets_basic_info.rds")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

con <- dbConnect(duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, sprintf("PRAGMA temp_directory='%s';",
                       Sys.getenv("DUCK_TMP") %||% file.path(Sys.getenv("SCRATCH"), "paper_checks")))
mem <- Sys.getenv("DUCK_MEM"); if (nzchar(mem))
  dbExecute(con, sprintf("PRAGMA memory_limit='%s';", mem))
dbExecute(con, "PRAGMA preserve_insertion_order=false;")

glob <- sprintf("%s/trace/*.parquet", eth_dir)
sch <- dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')",
                               Sys.glob(glob)[1]))
ct_col <- sch$column_name[tolower(sch$column_name) %in% c("call_type", "calltype")][1]
if (is.na(ct_col)) stop("trace parquet has no call_type column -- cannot exclude delegatecalls")
stamp(sprintf("call-type column: %s", ct_col))

f_wa <- file.path(out_dir, "wallet_activity_nodelegate.parquet")
if (file.exists(f_wa) && Sys.getenv("RERANK") != "1") {
  stamp("[1] wallet_activity_nodelegate.parquet exists, skipping the full aggregation (RERANK=1 forces)")
} else {
  stamp("[1] full-population per-wallet aggregation, with and without delegatecall (heavy) ...")
  dbExecute(con, sprintf("
  COPY (
    WITH trace AS (
      SELECT lower(from_address) AS fw, lower(to_address) AS tw,
             CAST(try_cast(value_wei AS DECIMAL(38,0)) AS DOUBLE) AS wei,
             (COALESCE(lower(CAST(%s AS VARCHAR)), '') = 'delegatecall') AS is_dc
      FROM read_parquet('%s')
      WHERE COALESCE(try_cast(value_wei AS DECIMAL(38,0)), 0) > 0
        AND block_timestamp >= TIMESTAMP '2020-01-01'
        AND block_timestamp <  TIMESTAMP '2025-01-01'
    ),
    legs AS (
      SELECT fw AS wallet, wei, is_dc FROM trace WHERE fw IS NOT NULL
      UNION ALL
      SELECT tw, wei, is_dc FROM trace WHERE tw IS NOT NULL
    )
    SELECT wallet,
           COUNT(*)                                   AS tx_total_all,
           COUNT(*) FILTER (WHERE NOT is_dc)          AS tx_total_nodc,
           SUM(wei)                                   AS wei_total_all,
           SUM(wei) FILTER (WHERE NOT is_dc)          AS wei_total_nodc
    FROM legs GROUP BY wallet
  ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)", ct_col, glob, paste0(f_wa, ".tmp")))
  file.rename(paste0(f_wa, ".tmp"), f_wa)
  stamp("[1] wrote wallet_activity_nodelegate.parquet")
}

stamp("[2] rankings + membership comparison ...")
topk <- dbGetQuery(con, sprintf("
  WITH r AS (
    SELECT wallet, tx_total_all, tx_total_nodc,
           ROW_NUMBER() OVER (ORDER BY tx_total_all  DESC, wallet) AS rank_all,
           ROW_NUMBER() OVER (ORDER BY tx_total_nodc DESC, wallet) AS rank_nodc
    FROM read_parquet('%s')
  )
  SELECT * FROM r WHERE rank_all <= 3000 OR rank_nodc <= 3000", f_wa))
bi <- readRDS(bi_path)
orig_set <- tolower(as.character(bi$wallet))
orig_set <- orig_set[!is.na(orig_set) & grepl("^0x[0-9a-f]{40}$", orig_set)]
rec_set <- topk$wallet[topk$rank_all <= 1000]
sym <- length(union(setdiff(rec_set, orig_set), setdiff(orig_set, rec_set)))
stamp(sprintf("sanity: recomputed all-calls top-1000 vs basic_info symmetric difference = %d", sym))
if (sym > 4) stop("recomputed baseline ranking does not reproduce basic_info -- ",
                  "metric drift; do not trust the comparison")

lines_out <- c(sprintf("delegatecall re-ranking audit | %s", Sys.time()),
               sprintf("baseline sanity: symmetric difference vs basic_info = %d", sym))
changes <- list()
for (K in c(500, 1000, 2000)) {
  a <- topk$wallet[topk$rank_all  <= K]
  b <- topk$wallet[topk$rank_nodc <= K]
  drop_w <- setdiff(a, b); add_w <- setdiff(b, a)
  lines_out <- c(lines_out, sprintf(
    "top-%d: overlap %d | leave under no-delegatecall: %d | enter: %d",
    K, length(intersect(a, b)), length(drop_w), length(add_w)))
  if (length(drop_w) || length(add_w)) {
    m <- topk[topk$wallet %in% c(drop_w, add_w), ]
    m$K <- K
    m$direction <- ifelse(m$wallet %in% drop_w, "leaves", "enters")
    changes[[as.character(K)]] <- m
  }
}
ch <- if (length(changes)) do.call(rbind, changes) else
  data.frame(wallet = character(), K = integer(), direction = character())
utils::write.csv(ch[order(ch$K, ch$direction, ch$rank_all), , drop = FALSE],
                 file.path(out_dir, "rerank_membership_changes.csv"), row.names = FALSE)
writeLines(lines_out, file.path(out_dir, "rerank_summary.txt"))
cat(paste(lines_out, collapse = "\n"), "\n")

stamp("[3] per-address phantom shares for the current top-1000 ...")
duckdb_register(con, "panel_wallets", data.frame(wallet = orig_set), overwrite = TRUE)
ph <- dbGetQuery(con, sprintf("
  WITH trace AS (
    SELECT lower(from_address) AS fw, lower(to_address) AS tw,
           CAST(try_cast(value_wei AS DECIMAL(38,0)) AS DOUBLE) AS wei,
           (COALESCE(lower(CAST(%s AS VARCHAR)), '') = 'delegatecall') AS is_dc
    FROM read_parquet('%s')
    WHERE COALESCE(try_cast(value_wei AS DECIMAL(38,0)), 0) > 0
      AND block_timestamp >= TIMESTAMP '2020-01-01'
      AND block_timestamp <  TIMESTAMP '2025-01-01'
      AND (lower(from_address) IN (SELECT wallet FROM panel_wallets)
        OR lower(to_address)   IN (SELECT wallet FROM panel_wallets))
  ),
  legs AS (
    SELECT fw AS wallet, wei, is_dc FROM trace WHERE fw IN (SELECT wallet FROM panel_wallets)
    UNION ALL
    SELECT tw, wei, is_dc FROM trace WHERE tw IN (SELECT wallet FROM panel_wallets)
  )
  SELECT wallet,
         COUNT(*) AS legs_all,
         COUNT(*) FILTER (WHERE is_dc) AS legs_dc,
         SUM(wei) / 1e18 AS eth_all,
         COALESCE(SUM(wei) FILTER (WHERE is_dc), 0) / 1e18 AS eth_dc
  FROM legs GROUP BY wallet", ct_col, glob))
ph$share_legs_dc <- ph$legs_dc / ph$legs_all
ph$share_eth_dc  <- ph$eth_dc / ph$eth_all
roles_csv <- Sys.getenv("WALLET_ROLES_CSV") %||% "wallet_roles.csv"
if (file.exists(roles_csv)) {
  roles <- utils::read.csv(roles_csv, stringsAsFactors = FALSE, colClasses = "character")
  m <- match(ph$wallet, tolower(roles$wallet))
  ph$name_tag <- roles$name_tag[m]; ph$memo_group <- roles$memo_group[m]
}
ph <- ph[order(-ph$eth_dc), ]
utils::write.csv(ph, file.path(out_dir, "delegatecall_phantom_share.csv"), row.names = FALSE)
cat("\ntop 25 panel wallets by phantom (delegatecall) ETH volume:\n")
print(utils::head(ph[, c("wallet", "name_tag", "memo_group", "legs_all",
                         "share_legs_dc", "eth_all", "eth_dc", "share_eth_dc")], 25),
      row.names = FALSE, digits = 3)
stamp("DONE")
