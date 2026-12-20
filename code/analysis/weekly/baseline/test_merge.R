#!/usr/bin/env Rscript
# Synthetic ensemble tests strict completeness, pairing provenance and exports.
# This creates only temporary fixture outputs, never scientific results.
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
HERE <- dirname(normalizePath(script, mustWork = TRUE))
source(file.path(HERE, "baseline_lib.R")); baseline_load_libraries(HERE)
root <- normalizePath(file.path(HERE, "../../.."), mustWork = TRUE)
tmp <- tempfile("noepsilon-merge-test-"); dir.create(tmp)
out <- file.path(tmp, "output"); dir.create(out); dir.create(file.path(out, "reps"))
cert <- file.path(tmp, "certified"); dir.create(cert)
Sys.setenv(BASELINE_DIRECT_REPS = cert)
paths <- c(original_panel = file.path(root, "code/no_epsilon_rerun_20261123/inputs/original_hier_panel.rds"),
           metadata = file.path(root, "code/no_epsilon_rerun_20261123/inputs/original_point_LN.rds"))
manifest <- file.path(tmp, "inputs.csv")
write.csv(data.frame(name = names(paths), path = unname(paths), md5 = unname(tools::md5sum(paths))), manifest, row.names = FALSE)
prov <- baseline_provenance(HERE, manifest)
st <- data.frame(category = T5_GROUPS, E_marg = seq(.1, .35, .05), lt_marg = seq(.85, .6, -.05),
                 P0_marg = .15, P1_marg = .1, E_u0 = .2, lt_u0 = .7, P0_u0 = .1, P1_u0 = .05)
cal <- data.frame(category = c(T5_GROUPS, "All"), I0 = .15, I_lt_0.02 = .35, I_lt_0.1 = .65,
                  I1 = .1, mean_I = .2, interior_lt_0.1 = .6, interior_lt_0.02 = .25)
par <- data.frame(part = c("Z0", "INT"), term = "(Intercept)", estimate = c(-.6, -1.2))
pt <- list(ok = TRUE, provenance = prov, std_exact = st, shares = cal, parameters = par)
saveRDS(pt, file.path(out, "point.rds"))
set.seed(613)
for (id in TP_IDS) {
  fn <- file.path(cert, sprintf("rep_%05d.rds", id)); saveRDS(list(sample_rows = 1:10), fn)
  x <- pt; x$rep_id <- id; x$seed <- BASELINE_SEED + id; x$sample_rows <- 1:10; x$seconds <- 1
  x$certified_sample <- list(path = fn, md5 = unname(tools::md5sum(fn)), rep_id = id)
  for (nm in names(st)[-1]) x$std_exact[[nm]] <- st[[nm]] + rnorm(6, sd = .01)
  for (nm in names(cal)[-1]) x$shares[[nm]] <- cal[[nm]] + rnorm(7, sd = .01)
  x$parameters$estimate <- par$estimate + rnorm(2, sd = .1)
  x$counts <- data.frame(category = T5_GROUPS, n = 10)
  x$diagnostics <- list(Z0 = list(max_abs_grad = 1e-5, restart_gain = 1e-8),
                        Z1 = list(max_abs_grad = 1e-5, restart_gain = 1e-8))
  saveRDS(x, file.path(out, "reps", sprintf("rep_%05d.rds", id)))
}
run_merge <- function() system2(file.path(R.home("bin"), "Rscript.exe"),
  c(shQuote(file.path(HERE, "baseline_merge.R")), shQuote(manifest), shQuote(out)),
  stdout = file.path(tmp, "merge.log"), stderr = file.path(tmp, "merge.log"))
if (.Platform$OS.type != "windows") run_merge <- function() system2(file.path(R.home("bin"), "Rscript"),
  c(shQuote(file.path(HERE, "baseline_merge.R")), shQuote(manifest), shQuote(out)),
  stdout = file.path(tmp, "merge.log"), stderr = file.path(tmp, "merge.log"))
last <- file.path(out, "reps", sprintf("rep_%05d.rds", tail(TP_IDS, 1)))
stopifnot(file.rename(last, paste0(last, ".held")), run_merge() != 0L,
          !file.exists(file.path(out, "merged", "COMPLETE")), file.rename(paste0(last, ".held"), last))
status <- run_merge()
if (status != 0L) { cat(readLines(file.path(tmp, "merge.log")), sep = "\n"); stop("Synthetic full merge failed") }
stopifnot(file.exists(file.path(out, "merged", "COMPLETE")))
ss <- read.csv(file.path(out, "merged", "standardized_draws.csv"))
ff <- read.csv(file.path(out, "merged", "fit_status.csv"))
ci <- read.csv(file.path(out, "merged", "category_contrasts_bridge.csv"))
stopifnot(nrow(ss) == 3000L, nrow(ff) == 500L, nrow(ci) == 10L,
          all(ci$lower < ci$estimate & ci$estimate < ci$upper),
          all(ci$n_draws == 500L), identical(ff$rep_id, TP_IDS))
cat("PASS synthetic merge: missing draw rejected; all500 accepted fixture draws exported; separate10-contrast sup-t families valid\n")
