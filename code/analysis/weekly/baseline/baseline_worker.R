#!/usr/bin/env Rscript
# Rscript baseline_worker.R point|pilot|array MANIFEST OUT [ids|task n_tasks]
args <- commandArgs(TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
HERE <- dirname(normalizePath(script, mustWork = TRUE))
source(file.path(HERE, "baseline_lib.R")); baseline_load_libraries(HERE)
baseline_assert(length(args) >= 3L, "Usage: mode manifest output [ids|task n_tasks]")
MODE <- args[1]; MANIFEST <- args[2]; OUT <- args[3]
baseline_assert(MODE %in% c("point", "pilot", "array"), "Unknown worker mode")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
provenance <- baseline_provenance(HERE, MANIFEST)
inp <- baseline_inputs(MANIFEST); P <- inp$metadata; H <- inp$H
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
grid_compile()
writeLines(capture.output(sessionInfo()), file.path(OUT, paste0("sessionInfo_", MODE, "_", Sys.getpid(), ".txt")))
point_file <- file.path(OUT, "point.rds")
check_existing <- function(x) baseline_assert(identical(x$provenance, provenance), "Output provenance differs: use a new output directory")
if (MODE == "point") {
  if (file.exists(point_file)) {
    existing <- readRDS(point_file); check_existing(existing)
    baseline_assert(isTRUE(existing$ok), "Existing point is not accepted")
    cat("POINT_ALREADY_COMPLETE\n"); quit(save = "no", status = 0)
  }
  fr <- baseline_frames(H, P)
  starts <- if (!is.null(inp$previous)) inp$previous$models$LN else P$base
  x <- baseline_one(fr, P, starts, point = TRUE, direct = TRUE)
  if (!is.null(inp$previous)) {
    old <- inp$previous$models$LN
    gaps <- vapply(c("Z0", "Z1", "INT"), function(k) abs(x$base[[k]]$logLik - old[[k]]$logLik), 0)
    baseline_assert(all(gaps < 1e-4), paste("Previous no-epsilon point likelihood not reproduced", paste(gaps, collapse = ",")))
    previous_shares <- standardized_share(fr$all, "LN", old)$shares
    gap <- max(abs(x$std_exact$lt_marg - previous_shares$probability[match(x$std_exact$category, previous_shares$category)]))
    baseline_assert(gap < 1e-4, paste("Previous no-epsilon point shares not reproduced", gap))
    x$previous_point_check <- list(loglik_gaps = gaps, max_probability_gap = gap)
  }
  x$provenance <- provenance; x$input_audit <- inp$audit; x$sample_rows <- H$source_row
  x$rep_id <- 0L; x$seed <- NA_integer_
  baseline_atomic(x, point_file)
  write.csv(inp$audit, file.path(OUT, "input_audit.csv"), row.names = FALSE)
  write.csv(x$std_exact, file.path(OUT, "standardized_point.csv"), row.names = FALSE)
  write.csv(x$shares, file.path(OUT, "calibration_point.csv"), row.names = FALSE)
  write.csv(x$counts, file.path(OUT, "counts_point.csv"), row.names = FALSE)
  write.csv(x$parameters, file.path(OUT, "parameters_point.csv"), row.names = FALSE)
  write.csv(x$integration_audit, file.path(OUT, "integration_point.csv"), row.names = FALSE)
  cat(sprintf("POINT_COMPLETE seconds=%.2f fitted_All=%.8f\n", x$seconds, 100 * x$fitted_all_share))
  quit(save = "no", status = 0)
}
baseline_assert(file.exists(point_file), "Run point mode first")
pt <- readRDS(point_file); check_existing(pt); baseline_assert(isTRUE(pt$ok), "Point not accepted")
certified_files <- file.path(provenance$direct_reps, sprintf("rep_%05d.rds", TP_IDS))
baseline_assert(all(file.exists(certified_files)), "At least one of the 500 certified sample files is absent")
pilot_file <- file.path(OUT, "pilot_pass.rds")
if (MODE == "array") {
  baseline_assert(file.exists(pilot_file), "Pilot gate has not passed")
  pp <- readRDS(pilot_file); check_existing(pp)
  baseline_assert(all(BASELINE_PILOT %in% pp$rep_ids), "Required pilot draws missing")
  baseline_assert(length(args) == 5L, "array requires task and n_tasks")
  task <- as.integer(args[4]); n_tasks <- as.integer(args[5])
  baseline_assert(!is.na(task) && !is.na(n_tasks) && task >= 1L && task <= n_tasks && n_tasks <= length(TP_IDS), "Bad array position")
  ids <- TP_IDS[seq.int(task, length(TP_IDS), by = n_tasks)]
} else {
  ids <- if (length(args) >= 4L) as.integer(strsplit(args[4], ",", fixed = TRUE)[[1]]) else BASELINE_PILOT
  baseline_assert(!anyNA(ids) && !anyDuplicated(ids) && all(ids %in% TP_IDS), "Bad pilot IDs")
}
dir.create(file.path(OUT, "reps"), recursive = TRUE, showWarnings = FALSE)
for (id in ids) {
  path <- file.path(OUT, "reps", sprintf("rep_%05d.rds", id))
  if (file.exists(path)) {
    z <- readRDS(path); check_existing(z)
    baseline_assert(z$rep_id == id && z$seed == BASELINE_SEED + id, "Cached draw identity mismatch")
    if (isTRUE(z$ok)) { cat(sprintf("SKIP accepted draw %d\n", id)); next }
    stop("Unexpected failed result in accepted path: ", path)
  }
  set.seed(BASELINE_SEED + id)
  S <- resample_wallets(H)
  certified_sample <- baseline_certified_sample(S, id, provenance)
  fr <- baseline_frames(S, P)
  cat(sprintf("START draw=%d seed=%d n=%d %s\n", id, BASELINE_SEED + id, nrow(S), Sys.time())); flush.console()
  x <- tryCatch(baseline_one(fr, P, pt$base, point = FALSE, direct = id %in% BASELINE_PILOT),
                error = function(e) list(ok = FALSE, error = conditionMessage(e)))
  x$rep_id <- id; x$seed <- BASELINE_SEED + id; x$sample_rows <- as.integer(S$source_row)
  x$certified_sample <- certified_sample
  x$provenance <- provenance
  if (!isTRUE(x$ok)) {
    baseline_atomic(x, paste0(path, ".failed"))
    stop("Draw ", id, " failed without substitution: ", x$error)
  }
  baseline_atomic(x, path)
  cat(sprintf("DONE draw=%d seconds=%.2f gradients=%.3g/%.3g\n", id, x$seconds,
              x$diagnostics$Z0$max_abs_grad, x$diagnostics$Z1$max_abs_grad)); flush.console()
  rm(x, S, fr); invisible(gc(verbose = FALSE))
}
if (MODE == "pilot") {
  fs <- file.path(OUT, "reps", sprintf("rep_%05d.rds", BASELINE_PILOT))
  if (all(file.exists(fs))) {
    xx <- lapply(fs, readRDS)
    for (x in xx) { check_existing(x); baseline_assert(isTRUE(x$ok), "Pilot draw not accepted") }
    baseline_atomic(list(provenance = provenance, rep_ids = BASELINE_PILOT,
                         seconds = vapply(xx, function(x) x$seconds, 0)), pilot_file)
    cat("PILOT_PASS\n")
  } else cat("PILOT_PARTIAL: required draws remain\n")
}
cat("WORKER_COMPLETE\n")
