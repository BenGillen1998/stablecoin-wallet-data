#!/usr/bin/env Rscript
# t03_engine.R -- one chunk of wallets, every rule. Array task of job_t03_engine.sh.
#   the chunk's block table from the certified events -> stack rules as pieces in the collector's schema (scratch), proportional rules as
#   aggregates in aft_aggregate.R's schema, the Stage 0 audits. A pair never spans chunks, so the union of chunks is exact.
# Env: CHUNK EVENTS INIT ROLES_CSV PAIR_SIZES OUT_DIR SCRATCH_DIR DUCK_MEM DUCK_THREADS DUCK_TMP
suppressMessages({ library(DBI); library(duckdb); library(data.table) })
source("rt_lib.R"); source("t03_plan.R"); source("t03_engine_lib.R"); source("t03_io_lib.R")
CHUNK <- as.integer(env_req("CHUNK")); OUT <- env_req("OUT_DIR"); SCR <- env_req("SCRATCH_DIR")
tag <- sprintf("chunk_%03d", CHUNK)
R <- new_report(file.path(OUT, "engine_reports", paste0(tag, ".txt")), sprintf("t03_engine.R %s", tag))
dir.create(dirname(R$path), recursive = TRUE, showWarnings = FALSE)
for (f in c("t03_engine.R", "t03_engine_lib.R", "t03_io_lib.R", "t03_plan.R", "rt_lib.R")) say(R, "script %-20s md5 %s", f, md5(f))
for (k in c("EVENTS", "INIT", "ROLES_CSV", "PAIR_SIZES")) say(R, "input  %-20s %s md5 %s", k, env_req(k), md5(env_req(k)))

con <- open_duck(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
INI <- read_stock(env_req("INIT"))
MAP <- chunk_map(env_req("PAIR_SIZES"), INI, PLAN$n_chunks)
ROLE <- read_roles(env_req("ROLES_CSV"))
chunk_wallets <- MAP$wallet[MAP$chunk == CHUNK]
say(R, "wallets in this chunk: %d of %d", length(chunk_wallets), nrow(MAP))
gate(R, "the chunk has wallets", length(chunk_wallets) > 0L)

# ---- the block table ---------------------------------------------------------------------------------------------------------------
stamp("block table ...")
dirs <- list(blocks = file.path(SCR, "blocks"), pieces = file.path(SCR, "pieces"), prop = file.path(OUT, "prop"), audit = file.path(OUT, "audit"))
for (d in dirs) dir.create(d, recursive = TRUE, showWarnings = FALSE)
f_blocks <- file.path(dirs$blocks, paste0(tag, ".parquet"))
out_files <- c(f_blocks, file.path(dirs$pieces, RULES$code[RULES$kind == "stack"], paste0(tag, ".parquet")),
               file.path(dirs$audit, paste0(tag, c("_vintage.csv", "_blocks.csv"))),
               file.path(dirs$prop, RULES$code[RULES$kind == "prop"], paste0(tag, "_acct.csv")))
gate(R, "nothing to overwrite: this chunk's outputs are absent", !any(file.exists(out_files)), paste(out_files[file.exists(out_files)], collapse = " "))
duckdb_register(con, "chunk_wallets", data.frame(wallet = chunk_wallets, stringsAsFactors = FALSE), overwrite = TRUE)
dbExecute(con, sprintf("CREATE OR REPLACE VIEW ev AS SELECT * FROM read_parquet('%s')", env_req("EVENTS")))
nh <- dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM ev WHERE ts >= TIMESTAMP '%s' AND tx_hash IS NULL AND wallet IN (SELECT wallet FROM chunk_wallets)", "2020-01-01"))$n
gate(R, "every in-window leg has a transaction hash", nh == 0)
copy_blocks(con, f_blocks)
BK <- as.data.table(dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s') ORDER BY wallet, symbol, t", f_blocks)))
say(R, "block rows %s | inflow $%.6e | outflow $%.6e", format(nrow(BK), big.mark = ","), sum(BK$r), sum(BK$s))
pairs <- union_pairs(BK, INI, chunk_wallets)
say(R, "pairs: %d (of which %d carry stock and no in-window event)", nrow(pairs), sum(pairs$start == 0L))

# ---- stack rules ---------------------------------------------------------------------------------------------------------------------
for (i in which(RULES$kind == "stack")) {
  ru <- RULES[i, ]; t0 <- Sys.time(); stamp(paste("rule", ru$code))
  L <- vector("list", nrow(pairs))
  for (p in seq_len(nrow(pairs))) {
    b <- pair_block(BK, pairs, p); e <- stack_engine(b, pairs$stock[p], ru, PLAN$wstart_s)
    if (length(e$amount)) L[[p]] <- c(list(wallet = rep(pairs$wallet[p], length(e$amount)), symbol = rep(pairs$symbol[p], length(e$amount))), e)
  }
  D <- rbindlist(L); rm(L)
  d <- file.path(dirs$pieces, ru$code); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  write_pieces(con, D, file.path(d, paste0(tag, ".parquet")), PLAN$wend_s)
  say(R, "rule %-10s %s pieces | %.1f s", ru$code, format(nrow(D), big.mark = ","), as.numeric(difftime(Sys.time(), t0, units = "secs")))
  rm(D); invisible(gc(FALSE))
}

# ---- Stage 0 --------------------------------------------------------------------------------------------------------------------------
stamp("audits ...")
f1 <- PLAN$floors[["primary"]]; f2 <- PLAN$floors[["secondary"]]
AV <- vector("list", nrow(pairs)); AB <- vector("list", nrow(pairs))
for (p in seq_len(nrow(pairs))) {
  if (pairs$start[p] == 0L) next
  b <- pair_block(BK, pairs, p)
  AV[[p]] <- c(list(wallet = pairs$wallet[p], symbol = pairs$symbol[p]), as.list(audit_fifo_(b$rrem, b$srem, pairs$stock[p], f1, f2)))
  AB[[p]] <- c(list(wallet = pairs$wallet[p], symbol = pairs$symbol[p]), as.list(block_audit(b, pairs$stock[p], PLAN$floors)))
}
fwrite(rbindlist(AV), file.path(dirs$audit, paste0(tag, "_vintage.csv")))
fwrite(rbindlist(AB), file.path(dirs$audit, paste0(tag, "_blocks.csv")))

# ---- proportional rules ----------------------------------------------------------------------------------------------------------------
G <- make_grid(PLAN)
modes <- c(PROP_S1 = "S1", PROP_S2 = "S2", PROP_NOPRI = "NOPRI")
for (i in which(RULES$kind == "prop")) {
  code <- RULES$code[i]; mode <- modes[[code]]; t0 <- Sys.time(); stamp(paste("rule", code))
  d <- file.path(dirs$prop, code); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  EX <- list(); CE <- list(); WY <- list(); AC <- list()
  HH <- matrix(0, length(PLAN$roles), G$M, dimnames = list(PLAN$roles, NULL))
  for (p in seq_len(nrow(pairs))) {
    w <- pairs$wallet[p]; sy <- pairs$symbol[p]; rl <- role_of(w, ROLE)
    if (pairs$start[p] == 0L) {            # stock and no in-window event: the stock is simply held
      AC[[p]] <- c(list(wallet = w, symbol = sy), as.list(stock_only_acct(pairs$stock[p]))); next
    }
    e <- prop_engine(pair_block(BK, pairs, p), pairs$stock[p], mode, PLAN, G)
    if (!is.null(e$exit) && nrow(e$exit)) EX[[p]] <- cbind(data.table(wallet = w, symbol = sy), e$exit)
    if (!is.null(e$cens)) CE[[p]] <- cbind(data.table(wallet = w, symbol = sy), e$cens)
    if (nrow(e$wy)) WY[[p]] <- cbind(data.table(wallet = w, symbol = sy), e$wy)
    AC[[p]] <- c(list(wallet = w, symbol = sy), as.list(e$acct))
    HH[rl, ] <- HH[rl, ] + e$hist
  }
  write_prop(con, rbindlist(EX), rbindlist(CE), rbindlist(WY, fill = TRUE), d, tag)
  fwrite(rbindlist(AC, fill = TRUE), file.path(d, paste0(tag, "_acct.csv")))
  fwrite(cbind(data.table(role = rownames(HH)), as.data.table(HH)), file.path(d, paste0(tag, "_hist.csv")))
  say(R, "rule %-10s %.1f s", code, as.numeric(difftime(Sys.time(), t0, units = "secs")))
  rm(EX, CE, WY, AC); invisible(gc(FALSE))
}
say(R, "DONE %s", tag)
flush_report(R)
cat("CHUNK DONE\n")
