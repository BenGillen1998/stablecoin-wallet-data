#!/usr/bin/env Rscript
# test_t03c.R -- LOCAL. The corrected arm's three new or changed scripts on the kept T3 fixture (T03E2E_ROOT, from test_t03_e2e.R):
#   t03c_prep.R, the patched t03_merge.R with no v26 reference, and t03c_order.R on the certified draws. Run from this folder.
suppressMessages({ library(DBI); library(duckdb) })
source("rt_lib.R"); source("t03_plan.R")
P <- 0L; F <- 0L
chk <- function(l, ok) { if (isTRUE(ok)) { cat("  ok    ", l, "\n", sep = ""); P <<- P + 1L } else { cat("  FAIL  ", l, "\n", sep = ""); F <<- F + 1L }; invisible(isTRUE(ok)) }
root <- normalizePath(Sys.getenv("T03E2E_ROOT"), winslash = "/"); here <- normalizePath(".", winslash = "/")
RS <- file.path(R.home("bin"), "Rscript"); SCN <- file.path(root, "scn"); SCD <- file.path(root, "scd"); OUTD <- file.path(root, "t03"); SCRD <- file.path(root, "scr")
KEYS <- c("EVENTS", "INIT", "OUT_DIR", "EXPECT_PAIRS", "EXPECT_NEG", "EXPECT_CLIPPED", "DUCK_TMP", "DUCK_MEM", "DUCK_THREADS", "SCRATCH_DIR", "ROLES_CSV", "PAIR_SIZES", "CERT_AGG", "CERT_BOOT", "V26_AGG", "V26_BOOT", "WALLET_SUMMARY", "TOP5_CSV", "PRINTED_GATES", "CERT_SAMPLE", "CERT_BLOCKS", "CERT_EVENTS")
run <- function(script, env) {
  old <- Sys.getenv(KEYS, unset = NA); Sys.unsetenv(KEYS); do.call(Sys.setenv, as.list(env))
  on.exit({ Sys.unsetenv(KEYS); k <- old[!is.na(old)]; if (length(k)) do.call(Sys.setenv, as.list(k)) })
  o <- suppressWarnings(system2(RS, script, stdout = TRUE, stderr = TRUE)); st <- attr(o, "status"); list(status = if (is.null(st)) 0L else st, out = o)
}
must <- function(r, l) { ok <- chk(l, r$status == 0L); if (!ok) cat(utils::tail(r$out, 30), sep = "\n"); invisible(ok) }
base <- c(EVENTS = file.path(SCN, "sc_events.parquet"), INIT = file.path(SCN, "sc_init_balance.csv"), ROLES_CSV = file.path(root, "roles.csv"), DUCK_TMP = file.path(root, "duck"), DUCK_THREADS = "2", DUCK_MEM = "2GB")
ini <- utils::read.csv(base[["INIT"]], colClasses = c(wallet = "character", symbol = "character"))
# ---- prep --------------------------------------------------------------------------------------------------------------------------
PD <- file.path(root, "prep"); unlink(PD, recursive = TRUE)
good <- c(base, OUT_DIR = PD, EXPECT_PAIRS = as.character(nrow(ini)), EXPECT_NEG = as.character(sum(ini$init_raw < 0)), EXPECT_CLIPPED = as.character(sum(-ini$init_raw[ini$init_raw < 0])))
must(run("t03c_prep.R", good), "t03c_prep.R runs on a plain collect's stock file")
chk("it wrote the pair sizes", file.exists(file.path(PD, "pair_sizes.csv")))
ps <- utils::read.csv(file.path(PD, "pair_sizes.csv"), colClasses = c(wallet = "character", symbol = "character"))
chk("the same pairs as the file the chain ran on", nrow(ps) == nrow(utils::read.csv(file.path(root, "pair_sizes.csv"))))
r <- run("t03c_prep.R", good); chk("a second run refuses to overwrite", r$status == 2L && any(grepl("nothing overwritten", r$out)))
PD2 <- file.path(root, "prep2"); unlink(PD2, recursive = TRUE)
r <- run("t03c_prep.R", replace(replace(good, "OUT_DIR", PD2), "EXPECT_PAIRS", "246")); chk("a wrong pair count stops it, for that reason", r$status == 2L && any(grepl("task 4's log", r$out)) && !file.exists(file.path(PD2, "pair_sizes.csv")))
fx <- file.path(root, "with_adopted.csv"); x <- ini; x$init_used_adopted <- x$init_used; utils::write.csv(x, fx, row.names = FALSE)
PD3 <- file.path(root, "prep3"); unlink(PD3, recursive = TRUE)
r <- run("t03c_prep.R", replace(replace(good, "OUT_DIR", PD3), "INIT", fx)); chk("a file carrying init_used_adopted stops it: the column has to be chosen deliberately", r$status == 2L && any(grepl("plain collect", r$out)))
# ---- the patched merge: no v26 reference ----------------------------------------------------------------------------------------------
file.rename(file.path(OUTD, "results"), file.path(OUTD, "results_ok"))
mr <- run("t03_merge.R", c(base, OUT_DIR = OUTD, SCRATCH_DIR = SCRD, PAIR_SIZES = file.path(root, "pair_sizes.csv"), CERT_AGG = file.path(SCN, "aft_agg"), CERT_BOOT = file.path(SCN, "aft", "aft_boot.rds"),
     WALLET_SUMMARY = file.path(SCN, "sc_wallet_summary.csv"), TOP5_CSV = file.path(SCN, "p7_top5.csv"), PRINTED_GATES = "0"))
must(mr, "the patched merge runs with V26_AGG unset")
tr <- readLines(file.path(OUTD, "results", "merge_report.txt"))
chk("gate 12 is reported as not applicable, in words", any(grepl("not applicable on this arm", tr)))
chk("gate 1 still runs and passes against the reference collect", any(grepl("GATE ok   agg_wallet_year = the certified cells", tr)) && any(grepl("GATE ok   coefficients reproduce", tr)))
a <- read_doc(file.path(OUTD, "results", "comparison_pooled.csv")); b <- read_doc(file.path(OUTD, "results_ok", "comparison_pooled.csv"))
chk("every rule is present", setequal(a$rule, RULES$code))
chk("the V26 row, now from the engine, matches the row read from the v26 collect", all(abs(a$d7_share[a$rule == "V26"] - b$d7_share[b$rule == "V26"]) < 1e-9, abs(a$same_block_share[a$rule == "V26"] - b$same_block_share[b$rule == "V26"]) < 1e-9))
chk("the other rules' rows are unchanged", all(abs(a$d7_share[a$rule != "V26"] - b$d7_share[match(a$rule[a$rule != "V26"], b$rule)]) == 0))
hd <- readLines(file.path(OUTD, "results", "comparison_pooled.csv"), n = 5); chk("the table's header says this is the corrected arm and nothing is adopted", any(grepl("corrected arm: comparison only, nothing adopted", hd)))
unlink(file.path(OUTD, "results"), recursive = TRUE); file.rename(file.path(OUTD, "results_ok"), file.path(OUTD, "results"))
# ---- the order sample, then the same draws re-read ----------------------------------------------------------------------------------
OC <- file.path(root, "order_cert"); unlink(OC, recursive = TRUE); dir.create(OC)
for (s in c("t03_order_sample.R")) file.copy(file.path(here, "..", s), file.path(here, s), overwrite = TRUE)
r <- run("t03_order_sample.R", c(base, OUT_DIR = OC, SCRATCH_DIR = SCRD)); must(r, "t03_order_sample.R on the fixture")
unlink(file.path(here, "t03_order_sample.R"))
OR <- file.path(root, "order_corr"); unlink(OR, recursive = TRUE); dir.create(OR)
r <- run("t03c_order.R", c(base, OUT_DIR = OR, SCRATCH_DIR = SCRD, CERT_SAMPLE = file.path(OC, "order_sample"), CERT_BLOCKS = file.path(SCRD, "blocks"), CERT_EVENTS = base[["EVENTS"]]))
must(r, "t03c_order.R runs")
cu <- read_doc(file.path(OR, "order_sample", "order_cross_units.csv"), colClasses = c(wallet = "character"))
tu <- read_doc(file.path(OR, "order_sample", "order_tx_units.csv"), colClasses = c(wallet = "character", tx_hash = "character"))
co <- read_doc(file.path(OR, "order_sample", "order_frame_coverage.csv"))
chk("same events: same cross-tx dollars on every draw", max(abs(cu$crossd_c - cu$crossd)) < 1e-9)
chk("same events: same K on every draw", max(abs(cu$K_c - cu$K)) < 1e-9)
chk("same events: same same-tx dollars on every draw", max(abs(tu$m_c - tu$m)) < 1e-9 && max(abs(tu$K_c - tu$K)) < 1e-9)
chk("same events: the frame covers every corrected dollar", all(abs(co$share_in_frame - 1) < 1e-12))
chk("the draws keep their order and number", identical(cu$draw, seq_len(PLAN$ORDER$n_cross)) && identical(tu$draw, seq_len(PLAN$ORDER$n_tx)))
cat(sprintf("\n%d passed, %d failed\n", P, F)); if (F) quit(status = 1)
