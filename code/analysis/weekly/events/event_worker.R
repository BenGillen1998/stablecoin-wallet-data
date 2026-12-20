#!/usr/bin/env Rscript
# PANEL BASELINE_PANEL FROZEN_POINT DIRECT_REPS OUT RAW_PANEL_MD5 IDS CORES
# IDS supports comma-separated integers and inclusive ranges, e.g. 1,26,501,5000.
args <- commandArgs(TRUE)
if (length(args) != 8L) stop("PANEL BASELINE_PANEL FROZEN_POINT DIRECT_REPS OUT RAW_PANEL_MD5 IDS CORES required")
this <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(this, "event_common.R"))
ids <- unlist(lapply(strsplit(args[7], ",", fixed = TRUE)[[1]], function(x) {
  a <- strsplit(x, ":", fixed = TRUE)[[1]]
  if (!length(a) || length(a) > 2L || any(!grepl("^[0-9]+$", a))) stop("Invalid IDS")
  if (length(a) == 1L) as.integer(a) else seq.int(as.integer(a[1]), as.integer(a[2]))
}), use.names = FALSE)
cores <- as.integer(args[8]); DIRECT <- args[4]; OUT <- args[5]
stopifnot(length(ids) > 0L, !anyDuplicated(ids), all(ids >= 1L & ids <= 5000L),
          length(cores) == 1L, is.finite(cores), cores >= 1L, cores <= 48L)
C <- ne_load(args[1], args[2], args[3], OUT, args[6])
point <- readRDS(file.path(OUT, "point_LN.rds"))
stopifnot(isTRUE(point$ok_event), identical(point$raw_panel_md5, C$raw_panel_md5),
          identical(point$code_md5, C$code_md5), identical(point$eps, 0))
REPS <- file.path(OUT, "reps"); dir.create(REPS, recursive = TRUE, showWarnings = FALSE)
rm(point); invisible(gc(FALSE))
one <- function(r) {
  seed <- 20260915L + r; path <- file.path(REPS, sprintf("rep_%05d.rds", r))
  direct_path <- file.path(DIRECT, sprintf("rep_%05d.rds", r))
  direct_md5 <- ne_md5(direct_path)
  if (file.exists(path)) {
    previous <- readRDS(path)
    stopifnot(identical(previous$rep_id, r), identical(previous$seed, seed),
      identical(previous$code_md5, C$code_md5), identical(previous$raw_panel_md5, C$raw_panel_md5),
      identical(previous$direct_md5, direct_md5))
    if (isTRUE(previous$ok_event)) return(list(rep_id = r, ok = TRUE, resumed = TRUE))
    if (!identical(Sys.getenv("NE_RETRY_FAILED"), "1"))
      return(list(rep_id = r, ok = FALSE, error = "Retained failed draw; set NE_RETRY_FAILED=1 to retry same sample"))
    backup <- paste0(path, ".failed-", format(Sys.time(), "%Y%m%dT%H%M%S"), "-", Sys.getpid())
    if (!file.copy(path, backup, overwrite = FALSE)) stop("Could not preserve failed-draw diagnostics")
  }
  elapsed_start <- proc.time()[["elapsed"]]
  z <- tryCatch({
    # Explicit seed and original stratified whole-wallet sampler. No replacement IDs.
    set.seed(seed); S <- resample_wallets(C$H)
    dr <- readRDS(direct_path)
    stopifnot(identical(dr$seed, seed), isTRUE(dr$ok),
      identical(as.integer(S$source_row), as.integer(dr$sample_rows)))
    ids_event <- as.character(C$P$events$id)
    dF <- setNames(vapply(ids_event, function(e) ne_coef(dr$A2$cond, paste0("assetStablecoin:EV", e)), 0), ids_event)
    fr <- tp_frames(S, C$P$keys, 0, C$P$centre, C$P$events, C$P$bases)
    ne_frame_gate(S, fr)
    ans <- ne_fit(fr, C$P, dF, r, seed)
    ans$source_row_gate <- TRUE
    ans$sample_rows <- as.integer(S$source_row)
    ans$input_rows <- nrow(S)
    ans
  }, error = function(e) list(rep_id = r, seed = seed, eps = 0, ok_event = FALSE,
                              error = conditionMessage(e)))
  z$code_md5 <- C$code_md5; z$raw_panel_md5 <- C$raw_panel_md5
  z$direct_path <- direct_path; z$direct_md5 <- direct_md5
  z$wall_seconds <- proc.time()[["elapsed"]] - elapsed_start
  ne_save(z, path)
  cat(sprintf("DRAW %d %s elapsed=%.1f\n", r, if (isTRUE(z$ok_event)) "PASS" else "FAIL", z$wall_seconds))
  flush.console()
  list(rep_id = r, ok = isTRUE(z$ok_event), seconds = z$wall_seconds,
       error = if (is.null(z$error)) "" else z$error)
}
results <- if (cores == 1L) lapply(ids, one) else {
  if (.Platform$OS.type == "windows") stop("Use one core on Windows; fork workers run on Slurm/Linux")
  parallel::mclapply(ids, one, mc.cores = cores, mc.preschedule = FALSE, mc.set.seed = FALSE)
}
ok <- vapply(results, function(z) is.list(z) && isTRUE(z$ok), TRUE)
tag <- sprintf("%05d-%05d", min(ids), max(ids))
saveRDS(list(ids = ids, results = results, code_md5 = C$code_md5, session = capture.output(sessionInfo())),
        file.path(OUT, paste0("task_", tag, ".rds")))
if (!all(ok)) stop(sum(!ok), " prescribed draws failed; diagnostics retained and no samples replaced")
cat(sprintf("TASK_PASS %d exact prescribed draws\n", length(ids)))
