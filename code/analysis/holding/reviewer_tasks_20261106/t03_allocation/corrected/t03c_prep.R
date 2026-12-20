#!/usr/bin/env Rscript
# t03c_prep.R -- the corrected arm's first step. Checks the opening-stock file's column and task 4's log, and sizes the pairs for the chunk map. No allocation.
# Env: EVENTS INIT OUT_DIR EXPECT_PAIRS EXPECT_NEG EXPECT_CLIPPED DUCK_MEM DUCK_THREADS DUCK_TMP
suppressMessages({ library(DBI); library(duckdb) })
source("rt_lib.R"); source("t03_plan.R"); source("t03_io_lib.R")
OUT <- env_req("OUT_DIR"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
R <- new_report(file.path(OUT, "t03c_prep_report.txt"), "t03c_prep.R: corrected arm, inputs")
f_sizes <- file.path(OUT, "pair_sizes.csv")
gate(R, "pair_sizes.csv is absent: nothing overwritten", !file.exists(f_sizes))
ini <- utils::read.csv(env_req("INIT"), stringsAsFactors = FALSE, colClasses = c(wallet = "character", symbol = "character"))
say(R, "opening stock %s md5 %s | columns: %s", env_req("INIT"), md5(env_req("INIT")), paste(names(ini), collapse = ", "))
gate(R, "a plain collect's file: init_used present, init_used_adopted absent, so read_stock reads init_used", "init_used" %in% names(ini) && !"init_used_adopted" %in% names(ini))
gate(R, "init_used = max(init_raw, 0) on every row", max(abs(ini$init_used - pmax(ini$init_raw, 0))) == 0, sprintf("worst %.3g", max(abs(ini$init_used - pmax(ini$init_raw, 0)))))
n_neg <- sum(ini$init_raw < 0); clipped <- sum(-ini$init_raw[ini$init_raw < 0])
want_p <- as.integer(env_req("EXPECT_PAIRS")); want_n <- as.integer(env_req("EXPECT_NEG")); want_c <- as.numeric(env_req("EXPECT_CLIPPED"))
gate(R, sprintf("task 4's log: %d pairs, %d negative, about $%.0f clipped", want_p, want_n, want_c), nrow(ini) == want_p && n_neg == want_n && abs(clipped - want_c) <= 0.5 * max(want_c, 1), sprintf("%d pairs, %d negative, clipped $%.2f", nrow(ini), n_neg, clipped))
st <- read_stock(env_req("INIT"))
say(R, "stock read: %d pairs above zero, total $%.6f", nrow(st), sum(st$stock))
con <- open_duck(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
dbExecute(con, sprintf("COPY (
  SELECT wallet, symbol, COUNT(*)::DOUBLE AS n_events, COUNT(DISTINCT ts)::DOUBLE AS n_blocks, COUNT(DISTINCT tx_hash)::DOUBLE AS n_tx,
         SUM(amount) FILTER (WHERE dir = 1) AS inflow, SUM(amount) FILTER (WHERE dir = -1) AS outflow, MIN(ts) AS first_ts, MAX(ts) AS last_ts
  FROM read_parquet('%s') WHERE ts >= TIMESTAMP '2020-01-01' GROUP BY 1, 2 ORDER BY n_events DESC
) TO '%s' (HEADER, DELIMITER ',')", env_req("EVENTS"), f_sizes))
P <- utils::read.csv(f_sizes, colClasses = c(wallet = "character", symbol = "character")); P[is.na(P)] <- 0
gate(R, "every wallet in the event table is a well-formed address", all(grepl("^0x[0-9a-f]{40}$", P$wallet)))
say(R, "pairs %d | wallets %d | events %.0f | blocks %.0f | inflow $%.6f | outflow $%.6f", nrow(P), length(unique(P$wallet)), sum(P$n_events), sum(P$n_blocks), sum(P$inflow), sum(P$outflow))
flush_report(R)
system(sprintf("md5sum %s", f_sizes))
cat("PREP DONE\n")
