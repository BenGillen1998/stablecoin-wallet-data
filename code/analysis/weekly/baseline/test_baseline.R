#!/usr/bin/env Rscript
# Lightweight validation: exact input/frame invariants, bootstrap identity,
# previous point prediction reproduction, and failure checks; no model refits.
args <- commandArgs(TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
HERE <- dirname(normalizePath(script, mustWork = TRUE))
source(file.path(HERE, "baseline_lib.R")); baseline_load_libraries(HERE)
root <- normalizePath(file.path(HERE, "../../.."), mustWork = TRUE)
original <- file.path(root, "code/no_epsilon_rerun_20261123/inputs/original_hier_panel.rds")
previous <- file.path(root, "code/table3_model_checks_20261112/results/no_epsilon-14056589/result.rds")
if (length(args) >= 1L) original <- args[1]
if (length(args) >= 2L) previous <- args[2]
for (file in c("baseline_lib.R", "baseline_worker.R", "baseline_merge.R")) parse(file.path(HERE, file))
old <- readRDS(previous)
# Test-only metadata uses the exact frozen settings preserved in the prior fit;
# production uses the separately pinned original point_LN.rds metadata file.
original_meta <- file.path(dirname(original), "original_point_LN.rds")
meta <- if (file.exists(original_meta)) readRDS(original_meta) else {
  z <- old[c("keys", "bases", "centre", "events", "eps")]; z$base <- old$models$LN; z
}
temp <- tempfile("baseline-fixture-"); dir.create(temp)
mp <- file.path(temp, "metadata.rds"); saveRDS(meta, mp)
manifest <- file.path(temp, "manifest.csv")
paths <- c(original_panel = original, metadata = mp, previous_noepsilon = previous)
write.csv(data.frame(name = names(paths), path = unname(paths), md5 = unname(tools::md5sum(paths))), manifest, row.names = FALSE)
inp <- baseline_inputs(manifest); fr <- baseline_frames(inp$H, inp$metadata)
stopifnot(nrow(fr$all) == 49617, nrow(fr$d1) == 45190, nrow(fr$di) == 40676)
stopifnot(identical(inp$H$M_S, inp$H$M_S_raw), length(TP_IDS) == 500, !anyDuplicated(TP_IDS))
# Frozen centering must agree with the original panel's all-active mean.
stopifnot(abs(mean(fr$all$log_amount_c)) < 1e-10)
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(BASELINE_SEED + 1L); raw_draw <- resample_wallets(inp$H)
H0 <- readRDS(original); H0$source_row <- seq_len(nrow(H0))
set.seed(BASELINE_SEED + 1L); original_draw <- resample_wallets(H0)
stopifnot(identical(raw_draw$source_row, original_draw$source_row),
          identical(raw_draw$wallet_episode, original_draw$wallet_episode))
invisible(baseline_frames(raw_draw, inp$metadata))
T <- baseline_marginal(old$models$LN, fr$all, direct = TRUE)
s <- tp_std(fr$all, old$models$LN, T$table)
old_share <- standardized_share(fr$all, "LN", old$models$LN)$shares
gap <- max(abs(s$lt_marg - old_share$probability[match(s$category, old_share$category)]))
stopifnot(gap < 1e-6)
weights <- table(factor(as.character(fr$all$role), levels = T5_GROUPS))
all <- sum(s$lt_marg * as.numeric(weights[s$category])) / sum(weights)
stopifnot(abs(all - .647964368717442) < 1e-6)
mode <- tp_quantities("LN", old$models$LN, NULL, fr, NULL, c(T5_GROUPS, "All"))$shares
stopifnot(abs(mode$I_lt_0.1[mode$category == "All"] - .649567751066279) < 1e-8)
stopifnot(length(baseline_contrasts(s, "Bridge")) == 10L)
bad <- inp$H; bad$M_S[which(bad$H_S == 1L)[1]] <- .5
stopifnot(inherits(try(baseline_frames(bad, inp$metadata), silent = TRUE), "try-error"))
cat(sprintf("PASS input counts, exact raw values, frozen bases/centering, prescribed IDs, sample pairing, direct prediction integration; old point share gap %.3g; fitted All %.9f%%\n", gap, 100 * all))
