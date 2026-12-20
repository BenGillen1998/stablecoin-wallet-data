#!/usr/bin/env Rscript
# t03_gates.R -- plan gates 2-10 on every rule, chunk by chunk, plus each rule's per-pair table against the certified pieces. No share is read here.
# Env: OUT_DIR SCRATCH_DIR INIT PAIR_SIZES CERT_PIECES DUCK_MEM DUCK_THREADS DUCK_TMP
suppressMessages({ library(DBI); library(duckdb); library(data.table) })
source("rt_lib.R"); source("t03_plan.R"); source("t03_engine_lib.R"); source("t03_io_lib.R"); source("t03_gates_lib.R")
# fread types a column by its text. Exposures reach 1e19, which fwrite prints as 20 digits, and fread then types the column as text in some chunk files (job 13782746 died on it).
# So every column but the keys is forced to double here, whatever fread guessed.
fr_num <- function(f) { x <- fread(f, colClasses = c(wallet = "character", symbol = "character"), integer64 = "double")
  for (k in setdiff(names(x), c("wallet", "symbol", "rule"))) if (!is.double(x[[k]])) set(x, j = k, value = as.numeric(x[[k]]))
  x }
OUT <- env_req("OUT_DIR"); SCR <- env_req("SCRATCH_DIR"); CERT <- env_req("CERT_PIECES")
dir.create(file.path(OUT, "gates"), recursive = TRUE, showWarnings = FALSE)
R <- new_report(file.path(OUT, "gates", "gates_report.txt"), "t03_gates.R: plan gates 2-10")
for (f in c("t03_gates.R", "t03_gates_lib.R", "t03_engine_lib.R", "t03_io_lib.R", "t03_plan.R")) say(R, "script %-20s md5 %s", f, md5(f))
con <- open_duck(); on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)
INI <- read_stock(env_req("INIT")); span <- PLAN$wend_s - PLAN$wstart_s
blocks <- sort(list.files(file.path(SCR, "blocks"), "^chunk_[0-9]+[.]parquet$", full.names = TRUE))
gate(R, sprintf("all %d chunks have a block table", PLAN$n_chunks), length(blocks) == PLAN$n_chunks, sprintf("found %d", length(blocks)))
tags <- sub("[.]parquet$", "", basename(blocks))

# ---- the block tables, against the certified totals, before anything is compared with them ------------------------------------------
tot <- dbGetQuery(con, sprintf("SELECT SUM(r) AS r, SUM(s) AS s, SUM(mtx) AS mtx, SUM(LEAST(r, s)) AS m, COUNT(*) AS n FROM read_parquet('%s/blocks/chunk_*.parquet')", SCR))
say(R, "block tables: %s blocks | inflow $%.6f | outflow $%.6f | same-tx $%.6f | same-block $%.6f", format(tot$n, big.mark = ","), tot$r, tot$s, tot$mtx, tot$m)
cert <- dbGetQuery(con, sprintf("
  SELECT wallet, symbol,
    COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial), 0) AS matched,
    COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial AND same_block IS TRUE), 0) AS zero,
    COALESCE(SUM(amount) FILTER (WHERE class = 'matched' AND NOT is_initial AND same_tx IS TRUE), 0) AS same_tx,
    COALESCE(SUM(amount) FILTER (WHERE class = 'anomalous_negative'), 0) AS anomalous,
    COALESCE(SUM(amount) FILTER (WHERE class = 'still_held' AND NOT is_initial), 0) AS held,
    COALESCE(SUM(amount) FILTER (WHERE class = 'unfunded_outflow'), 0) AS unfunded,
    COALESCE(SUM(amount) FILTER (WHERE is_initial AND class = 'matched'), 0) AS stock_matched,
    COALESCE(SUM(amount) FILTER (WHERE is_initial AND class = 'still_held'), 0) AS stock_held
  FROM read_parquet('%s/fifo_chunk_*.parquet') GROUP BY 1, 2", CERT))
say(R, "certified pieces: %d pairs | matched $%.6f | anomalous $%.6f | held $%.6f | unfunded $%.6f | stock drawn $%.6f | stock held $%.6f",
    nrow(cert), sum(cert$matched), sum(cert$anomalous), sum(cert$held), sum(cert$unfunded), sum(cert$stock_matched), sum(cert$stock_held))

stack <- RULES$code[RULES$kind == "stack"]
PP <- list(); BL <- list(); bad <- 0L
for (code in stack) {
  say(R, ""); say(R, "=== %s ===", code); t0 <- Sys.time()
  pc <- list(); bs <- list(); viol <- list()
  for (tg in tags) {
    ck <- piece_checks(con, file.path(SCR, "pieces", code, paste0(tg, ".parquet")), file.path(SCR, "blocks", paste0(tg, ".parquet")),
                       as.data.frame(INI), PLAN$wstart_s, PLAN$wend_s)
    pc[[tg]] <- ck$pair; bs[[tg]] <- cbind(chunk = tg, ck$block)
    v <- judge_pieces(ck, code, span)
    for (n in names(v)) viol[[paste(tg, n)]] <- v[[n]]
  }
  P <- rbindlist(pc); B <- rbindlist(bs); P[, rule := code]; PP[[code]] <- P; BL[[code]] <- cbind(rule = code, B)
  say(R, "blocks %s | out viol %d | in viol %d | zero>min %d | worst gap out $%.3g in $%.3g | worst of the pair's gross flow out %.2g in %.2g | %.0f s",
      format(sum(B$n_blocks), big.mark = ","), sum(B$n_out_viol), sum(B$n_in_viol), sum(B$n_zero_over_min), max(B$max_gap_out), max(B$max_gap_in),
      max(B$max_rel_out), max(B$max_rel_in), as.numeric(difftime(Sys.time(), t0, units = "secs")))
  say(R, "worst exposure gap, of gross flow x span: %.3g", max(abs(P$expo_lhs - P$expo_rhs) / (pmax(P$gross, 1) * span)))
  say(R, "matched $%.6f | same block $%.6f | anomalous $%.6f | held $%.6f | unfunded $%.6f | stock drawn $%.6f | stock held $%.6f",
      sum(P$matched), sum(P$zero), sum(P$anomalous), sum(P$held), sum(P$unfunded), sum(P$stock_matched), sum(P$stock_held))
  gate(R, sprintf("%s: gates 2, 3, 4, 6, 8 and same-block closed forms", code), length(viol) == 0L, paste(utils::head(unlist(viol), 5), collapse = " || "), hard = FALSE)
  if (length(viol)) bad <- bad + 1L
}
fwrite(rbindlist(BL), file.path(OUT, "gates", "block_gates_by_chunk.csv"))
fwrite(rbindlist(PP, fill = TRUE), file.path(OUT, "gates", "pair_table_stack_rules.csv"))

# ---- across rules, per pair: every non-v26 rule holds baseline's anomalous, unfunded and inflow; FIFO_BASE holds the certified pieces ---
say(R, ""); say(R, "=== per pair, across rules (gates 5, 7, 9) ===")
base <- PP$FIFO_BASE; key <- function(x) paste(x$wallet, x$symbol)
# a pair on one side only counts as zero on the other and is judged on dollars: dust stock can exist in one file and not the other (trap 39)
ck_col <- function(a, b, col, label, tol_rel = 1e-9) {
  ka <- key(a); kb <- key(b); all_k <- union(ka, kb)
  va <- a[[col]][match(all_k, ka)]; vb <- b[[col]][match(all_k, kb)]; va[is.na(va)] <- 0; vb[is.na(vb)] <- 0
  sc <- a$gross[match(all_k, ka)]; sc[is.na(sc)] <- 1; sc <- pmax(sc, 1)
  g <- abs(va - vb); n <- sum(g > tol_rel * sc); one <- sum(!(all_k %in% ka) | !(all_k %in% kb))
  gate(R, label, n == 0L, sprintf("%d pairs | %d on one side only | %d over %.0e of gross flow | worst $%.4g, %.2g of gross flow | totals $%.6f vs $%.6f",
       length(all_k), one, n, tol_rel, max(g), max(g / sc), sum(va), sum(vb)), hard = FALSE)
}
cc <- as.data.frame(cert); cc$gross <- NA
for (k in c("matched", "zero", "same_tx", "anomalous", "held", "unfunded", "stock_matched", "stock_held"))
  ck_col(as.data.frame(base), cc, k, sprintf("FIFO_BASE vs the certified pieces: %s per pair", k))
for (code in setdiff(stack, "FIFO_BASE")) {
  a <- as.data.frame(PP[[code]]); b <- as.data.frame(base)
  ck_col(a, b, "inflow", sprintf("%s: recorded inflow per pair = baseline's", code))
  ck_col(a, b, "outflow", sprintf("%s: recorded outflow per pair = baseline's", code))
  if (code != "V26") {
    ck_col(a, b, "anomalous", sprintf("%s: anomalous dollars per pair = baseline's", code))
    ck_col(a, b, "unfunded", sprintf("%s: terminal shortfall per pair = baseline's", code))
  }
  if (code %in% c("LIFO_S1", "LIFO_S2")) { ck_col(a, b, "zero", sprintf("%s: same-block dollars per pair = baseline's", code)); ck_col(a, b, "same_tx", sprintf("%s: same-tx dollars per pair = baseline's", code)) }
  if (code == "LIFO_S1") { ck_col(a, b, "matched", "LIFO_S1: matched dollars per pair = baseline's (the stock keeps its position)"); ck_col(a, b, "stock_matched", "LIFO_S1: stock drawn per pair = baseline's") }
}

# ---- proportional rules, from the engine's own accounting ---------------------------------------------------------------------------
say(R, ""); say(R, "=== proportional rules (gate 10, gate 9, gate 7) ===")
pr <- RULES$code[RULES$kind == "prop"]; W <- PLAN$ybin_w; PA <- list()
for (code in pr) {
  fs <- sort(list.files(file.path(OUT, "prop", code), "_acct[.]csv$", full.names = TRUE))
  gate(R, sprintf("%s: all %d chunks reported", code, PLAN$n_chunks), length(fs) == PLAN$n_chunks, sprintf("found %d", length(fs)))
  A <- rbindlist(lapply(fs, fr_num), fill = TRUE); A[, rule := code]; PA[[code]] <- A
  sc <- pmax(A$gross, 1)
  worst <- function(k) max(A[[k]] / sc, na.rm = TRUE)
  for (k in c("gap_in", "gap_out", "gap_end", "gap_bins", "gap_pool", "gap_x", "lost"))
    gate(R, sprintf("%s: %s per pair within 1e-9 of gross flow", code, k), worst(k) <= 1e-9, sprintf("worst %.3g of gross flow | total $%.4g", worst(k), sum(A[[k]], na.rm = TRUE)), hard = FALSE)
  gate(R, sprintf("%s: no negative exit bin", code), sum(A$neg_bins) == 0, sprintf("%d", sum(A$neg_bins)), hard = FALSE)
  ex <- A[exact_done == 1]
  say(R, "%s: exact pairwise moments on %d of %d pairs, holding %.4f of inflow; %s lots; %d checkpoints in all", code, nrow(ex), nrow(A), sum(ex$inflow) / sum(A$inflow), format(sum(A$n_lots), big.mark = ","), sum(A$n_checks))
  gate(R, sprintf("%s: exact W = binned W on those pairs", code), max(ex$exact_w_gap / pmax(ex$gross, 1)) <= 1e-9, sprintf("worst %.3g of gross flow", max(ex$exact_w_gap / pmax(ex$gross, 1))), hard = FALSE)
  gate(R, sprintf("%s: exact per-block conservation on those pairs", code), max(ex$exact_x_gap / pmax(ex$gross, 1)) <= 1e-9, sprintf("worst %.3g of gross flow", max(ex$exact_x_gap / pmax(ex$gross, 1))), hard = FALSE)
  e1 <- sum(ex$exact_s1_gap) / sum(ex$exact_mass); e1c <- sum(ex$exact_s1c_gap) / sum(ex$exact_mass); ww <- which.max(ex$exact_s1_gap / pmax(ex$exact_mass, 1e-300))
  gate(R, sprintf("%s: S1 error per exit dollar within w/2 = %.3f on those pairs", code, W / 2), max(ex$exact_s1_gap / pmax(ex$exact_mass, 1e-300)) <= W / 2 + 1e-9,
       sprintf("pooled %.3g fine, %.3g coarse (log hours per exit dollar); worst pair %.3g", e1, e1c, max(ex$exact_s1_gap / pmax(ex$exact_mass, 1e-300))), hard = FALSE)
  eg <- abs(A$expo_lhs - A$expo_rhs); et <- 0.0101 * A$expo_dated + 1e-9 * sc * span
  gate(R, sprintf("%s: exposure identity within the bin bound", code), !any(eg > et), sprintf("%d pairs over; pooled gap %.3g of the rule's dated exposure", sum(eg > et), sum(eg) / sum(A$expo_dated)), hard = FALSE)
  b <- as.data.frame(base); a <- as.data.frame(A)
  ck_col(a, b, "inflow", sprintf("%s: recorded inflow per pair = baseline's", code))
  ck_col(a, b, "outflow", sprintf("%s: recorded outflow per pair = baseline's", code))
  ck_col(a, b, "anomalous", sprintf("%s: anomalous dollars per pair = baseline's", code))
  ck_col(a, b, "unfunded", sprintf("%s: terminal shortfall per pair = baseline's", code))
  if (code %in% c("PROP_S1", "PROP_S2")) { a$zero <- a$atomic; ck_col(a, b, "zero", sprintf("%s: same-block dollars per pair = baseline's", code)); ck_col(a, b, "same_tx", sprintf("%s: same-tx dollars per pair = baseline's", code)) }
  if (code == "PROP_S1") ck_col(a, b, "stock_matched", "PROP_S1: stock drawn per pair = baseline's")
  sgap <- abs(a$stock_matched + a$stock_held - a$stock)
  gate(R, sprintf("%s: the stock lot's dollars = the certified stock", code), all(sgap <= 1e-9 * sc), sprintf("worst $%.3g", max(sgap)), hard = FALSE)
}
fwrite(rbindlist(PA, fill = TRUE), file.path(OUT, "gates", "pair_table_prop_rules.csv"))

say(R, ""); say(R, "%d gate(s), %d failed", R$n, R$bad)
flush_report(R)
if (R$bad > 0L) { cat("GATES FAILED: read", R$path, "\n"); quit(save = "no", status = 2) }
cat("GATES PASSED\n")
