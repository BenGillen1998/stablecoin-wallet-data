#!/usr/bin/env Rscript
# p1_same_roster_counts.R -- corrected-data paper update, P1, first deliverable (for P5's same-roster recoding comparison).
# Per-wallet stablecoin-active weeks and near-balance weeks on the baseline roster, baseline and no epsilon recoding, on the CORRECTED panel v2,
# with the certified panel run through the same function first as a reconciliation gate. The definitions are those of
# code/stability_20261104/weekly/export_counts.R (the certified Table 3A "No epsilon recoding" row and the stability analysis):
#   active  : H_S == 1 (the panel's stablecoin-active wallet-weeks; inactive weeks are never assigned an imbalance)
#   baseline: near = active & M_S < 0.1        (M_S: imbalance after the panel's epsilon/balance recoding)
#   no_epsilon: near = active & M_S_raw < 0.1  (M_S_raw: |in - out| / (in + out) of the panel's $1-floored streams, before recoding)
#   Rscript p1_same_roster_counts.R <certified hier_panel.rds> <corrected hier_panel.rds> <out dir>
a <- commandArgs(TRUE); if (length(a) != 3L) stop("usage: Rscript p1_same_roster_counts.R <certified panel> <corrected panel> <out dir>")
CERTP <- a[1]; CORRP <- a[2]; OUT <- a[3]; dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
md5 <- function(f) unname(tools::md5sum(f)); L <- character(0); say <- function(...) { s <- sprintf(...); L <<- c(L, s); cat(s, "\n") }
fails <- 0L; gate <- function(lab, ok, detail = "") { if (!isTRUE(ok)) fails <<- fails + 1L; say("GATE %s %s%s", if (isTRUE(ok)) "ok  " else "FAIL", lab, if (nzchar(detail)) paste0(" | ", detail) else "") }
CATS <- c("Centralized exchange", "Market maker", "DeFi protocol", "Bridge", "Other (labeled)", "Unidentified")
reduce <- function(d, outcome, variant, scope) {
  wallet <- tolower(as.character(d$base)); role <- as.character(d$role); active <- d$H_S == 1
  pr <- unique(data.frame(wallet = wallet, role = role, stringsAsFactors = FALSE))
  if (anyDuplicated(pr$wallet)) stop("a wallet carries two roles")
  if (any(!grepl("^0x[0-9a-f]{40}$", pr$wallet))) stop("invalid wallet id")
  if (anyNA(active) || any(!is.finite(outcome[active])) || any(outcome[active] < 0 | outcome[active] > 1)) stop("invalid active outcome")
  z <- data.frame(wallet = wallet, n_active = as.integer(active), n_near = as.integer(active & outcome < 0.1))
  z <- aggregate(cbind(n_active, n_near) ~ wallet, z, sum); z <- merge(pr, z, by = "wallet", sort = TRUE)
  data.frame(variant = variant, wallet = z$wallet, role = z$role, n_active = z$n_active, n_near = z$n_near, scope = scope, stringsAsFactors = FALSE)
}
by_cat <- function(z, panel, variant) {
  r <- lapply(c(CATS, "All"), function(g) { k <- if (g == "All") rep(TRUE, nrow(z)) else z$role == g
    data.frame(panel = panel, variant = variant, category = g, wallets = sum(k), wallets_active = sum(z$n_active[k] > 0), active_weeks = sum(z$n_active[k]), near_weeks = sum(z$n_near[k]),
               share_pct = 100 * sum(z$n_near[k]) / sum(z$n_active[k]), stringsAsFactors = FALSE) })
  do.call(rbind, r)
}
load_panel <- function(p) { d <- readRDS(p)
  need <- c("base", "week", "role", "H_S", "M_S", "M_S_raw", "balanced_S")
  if (!is.data.frame(d) || !all(need %in% names(d))) stop("panel lacks columns: ", paste(setdiff(need, names(d)), collapse = ","))
  if (anyDuplicated(paste(d$base, d$week))) stop("duplicate wallet-week in ", p)
  d }
say("p1_same_roster_counts.R -- %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
say("script md5 %s", md5(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
say("input certified %s md5 %s", CERTP, md5(CERTP)); say("input corrected %s md5 %s", CORRP, md5(CORRP))
# ---- the certified panel: the definitions must reproduce the printed and the stability numbers
C <- load_panel(CERTP)
gate("certified panel md5 73c24db7", identical(md5(CERTP), "73c24db7639192c9c323d783a11c457c"))
gate("certified panel 122,511 rows, 49,617 active", nrow(C) == 122511L && sum(C$H_S == 1) == 49617L, sprintf("%d, %d", nrow(C), sum(C$H_S == 1)))
cb <- reduce(C, C$M_S, "baseline", "baseline"); ce <- reduce(C, C$M_S_raw, "no_epsilon", "same_roster_same_activity")
sb <- sum(cb$n_near) / sum(cb$n_active); se <- sum(ce$n_near) / sum(ce$n_active)
gate("certified baseline share is the stability analysis's 0.701574057278755", abs(sb - 0.701574057278755) < 1e-12, sprintf("%.15f", sb))
gate("certified no-epsilon share is the stability analysis's 0.701050043331922", abs(se - 0.701050043331922) < 1e-12, sprintf("%.15f", se))
CC <- rbind(by_cat(cb, "certified", "baseline"), by_cat(ce, "certified", "no_epsilon"))
printed <- list(baseline = c(66.4, 97.4, 82.9, 40.0, 69.4, 69.9, 70.2), no_epsilon = c(66.4, 97.4, 82.9, 40.0, 69.4, 69.8, 70.1))
for (v in names(printed)) { got <- CC$share_pct[CC$variant == v]
  gate(sprintf("certified %s by category prints as Table 3A's row", v), all(abs(round(got, 1) - printed[[v]]) < 1e-9), paste(sprintf("%.1f", got), collapse = " ")) }
# ---- the corrected panel v2
D <- load_panel(CORRP)
gate("corrected panel md5 236ea13b", identical(md5(CORRP), "236ea13b4c61f2e79a12fbdc7f5b6a11"))
gate("corrected panel keeps the certified rows: 122,511 rows, 49,617 active, the same wallet-weeks", nrow(D) == 122511L && sum(D$H_S == 1) == 49617L &&
       identical(paste(tolower(D$base), format(as.Date(D$week))), paste(tolower(C$base), format(as.Date(C$week)))) && identical(D$H_S, C$H_S))
gate("corrected panel keeps the roster and the categories", identical(tolower(as.character(D$base)), tolower(as.character(C$base))) && identical(as.character(D$role), as.character(C$role)))
gate("corrected panel has 10,678 weeks at I = 0 (the assignment's count)", sum(D$H_S == 1 & D$M_S == 0) == 10678L, sprintf("%d", sum(D$H_S == 1 & D$M_S == 0)))
db <- reduce(D, D$M_S, "baseline", "baseline"); de <- reduce(D, D$M_S_raw, "no_epsilon", "same_roster_same_activity")
gate("1,000 wallets in each variant, wallet lists identical", nrow(db) == 1000L && identical(db$wallet, de$wallet) && identical(db$role, de$role) && identical(db$n_active, de$n_active))
DC <- rbind(by_cat(db, "corrected_v2", "baseline"), by_cat(de, "corrected_v2", "no_epsilon"))
recoded <- sum(D$H_S == 1 & D$balanced_S == 1 & D$M_S_raw > 0); moved <- sum(D$H_S == 1 & D$M_S < 0.1 & D$M_S_raw >= 0.1)
say("corrected: weeks recoded to I = 0 with M_S_raw > 0: %d | of them with M_S_raw >= 0.1 (leave near-balance without recoding): %d", recoded, moved)
gate("baseline minus no-epsilon near count equals the weeks recoding moves below 0.1", sum(db$n_near) - sum(de$n_near) == moved - sum(D$H_S == 1 & D$M_S >= 0.1 & D$M_S_raw < 0.1))
# ---- the export, in the stability exporter's long format (variant, wallet, role, n_active, n_near, scope), plus definitions as # lines
f <- file.path(OUT, "same_roster_wallet_counts.csv")
hdr <- c("# same_roster_wallet_counts.csv -- corrected-data paper update, P1 (code/corrected_update_20261107/p1_cohorts/p1_same_roster_counts.R).",
  sprintf("# Source: corrected weekly panel v2 %s, md5 %s. Roster: the baseline 1,000 wallets (all listed, including wallets with no stablecoin-active week).", CORRP, md5(CORRP)),
  "# n_active: the wallet's stablecoin-active wallet-weeks (H_S == 1). Inactive weeks are never assigned an imbalance.",
  "# variant baseline: n_near counts active weeks with M_S < 0.1 (M_S is the panel's recoded imbalance: 0 when the week is balanced within epsilon 1e-6 at the $0 or $1 floor on the P3 cells or on the streams).",
  "# variant no_epsilon: n_near counts active weeks with M_S_raw < 0.1 (M_S_raw = |in - out| / (in + out) of the panel's $1-floored stablecoin streams, before recoding). Same roster, same active weeks.",
  "# These are the definitions of code/stability_20261104/weekly/export_counts.R and of the certified Table 3A 'No epsilon recoding' row, reproduced on the certified panel by this script (see p1_same_roster_counts_report.txt).",
  "# Columns as the stability exporter's wallet_counts.csv; strip the # lines before csv.DictReader (bootstrap_observed.py does not skip them).")
tmp <- tempfile(fileext = ".csv"); utils::write.csv(rbind(db, de), tmp, row.names = FALSE)
writeLines(c(hdr, readLines(tmp)), f)
utils::write.csv(rbind(CC, DC), file.path(OUT, "same_roster_shares_by_category.csv"), row.names = FALSE)
say("corrected baseline   %d / %d = %.6f%% | no epsilon %d / %d = %.6f%%", sum(db$n_near), sum(db$n_active), 100 * sum(db$n_near) / sum(db$n_active), sum(de$n_near), sum(de$n_active), 100 * sum(de$n_near) / sum(de$n_active))
for (i in seq_len(nrow(DC))) with(DC[i, ], say("  %-10s %-22s active %6d near %6d share %7.3f%%", variant, category, active_weeks, near_weeks, share_pct))
say("wrote %s md5 %s", f, md5(f)); writeLines(sprintf("%s  same_roster_wallet_counts.csv", md5(f)), file.path(OUT, "same_roster_wallet_counts.csv.md5"))
say("%d gate(s) failed", fails); writeLines(L, file.path(OUT, "p1_same_roster_counts_report.txt"))
if (fails > 0L) quit(save = "no", status = 1)
cat("P1_COUNTS_COMPLETE\n")
