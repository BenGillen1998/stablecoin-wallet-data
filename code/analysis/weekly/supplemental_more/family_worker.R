#!/usr/bin/env Rscript
# point|pilot|array DIRECT_REPS OB_BOOT FAMILY_POINTS_RDS OUT [TASK N_TASKS]
# Four-family conditional-mode agreement; all three-part endpoints use Laplace.
a <- commandArgs(TRUE)
if (!length(a) %in% c(5L, 7L)) stop("MODE DIRECT_REPS OB_BOOT FAMILY_POINTS_RDS OUT [TASK N_TASKS]")
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sm_common.R"))
MODE <- a[1]; DIRECT <- a[2]; OB <- a[3]; FP <- a[4]; OUT <- a[5]
stopifnot(MODE %in% c("point", "pilot", "array"))
C <- sm_inputs(); P <- C$P; H <- C$H; pins <- sm_pins("family_worker.R")
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
ids <- if (MODE == "point") 0L else if (MODE == "pilot") c(1L, 113L, 333L, 374L) else {
  task <- as.integer(a[6]); nt <- as.integer(a[7]); stopifnot(task >= 1L, task <= nt, nt <= 500L)
  TP_IDS[seq.int(task, length(TP_IDS), by = nt)]
}
sm_write_session(OUT, paste0("family_", MODE, "_", min(ids)), C$inputs)
if (MODE != "point") {
  point <- readRDS(file.path(OUT, "point.rds"))
  stopifnot(isTRUE(point$ok), identical(point$code_md5, pins), identical(point$raw_md5, SM_RAW_MD5))
}
if (MODE == "array") for (r in c(1L, 113L, 333L, 374L)) {
  pilot <- readRDS(file.path(OUT, "reps", sprintf("rep_%05d.rds", r)))
  stopifnot(isTRUE(pilot$ok), identical(pilot$code_md5, pins), identical(pilot$raw_md5, SM_RAW_MD5),
            identical(pilot$rep_id, r), identical(pilot$seed, 20260915L + r))
}
for (id in ids) {
  path <- if (id == 0L) file.path(OUT, "point.rds") else file.path(OUT, "reps", sprintf("rep_%05d.rds", id))
  seed <- if (id == 0L) NA_integer_ else 20260915L + id
  if (file.exists(path)) {
    old <- readRDS(path)
    stopifnot(isTRUE(old$ok), identical(old$code_md5, pins), identical(old$raw_md5, SM_RAW_MD5),
              identical(old$rep_id, id), identical(old$seed, seed))
    current_external <- if (id == 0L) c(point = sm_md5(FP)) else c(
      direct = sm_md5(file.path(DIRECT, sprintf("rep_%05d.rds", id))),
      ob = sm_md5(file.path(OB, "reps", sprintf("rep_%05d.rds", id))))
    stopifnot(identical(old$external_md5, current_external))
    next
  }
  S <- if (id == 0L) H else { set.seed(seed); resample_wallets(H) }
  if (id == 0L) {
    op <- readRDS(FP); stopifnot(identical(op$input_md5, SM_RAW_MD5)); ob <- op$models$OB
    external <- c(point = sm_md5(FP))
  } else {
    ds <- file.path(DIRECT, sprintf("rep_%05d.rds", id)); dh <- sm_direct_gate(S, ds, id)
    of <- file.path(OB, "reps", sprintf("rep_%05d.rds", id)); op <- readRDS(of)
    stopifnot(isTRUE(op$ok), identical(op$seed, seed), identical(op$input_md5, SM_RAW_MD5),
              identical(op$source_rows_md5, dh), op$n_active == sum(S$H_S == 1L))
    ob <- op$ob; external <- c(direct = dh, ob = sm_md5(of))
  }
  fr <- sm_frames(S, P); t0 <- proc.time()[["elapsed"]]
  x <- list(rep_id = id, seed = seed, ok = FALSE, raw_md5 = SM_RAW_MD5, code_md5 = pins,
            external_md5 = external, sample_rows = as.integer(S$source_row), attempts = list(), snapshots = list())
  # Save each completed component before moving on, so failures retain all fits.
  for (tag in c("Z0", "Z1", "LN", "B1", "G1")) {
    z <- tryCatch(sm_part_fit(tag, fr, P), error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    x$attempts[[tag]] <- z$attempts
    if (isTRUE(z$ok)) x$snapshots[[tag]] <- z$snapshot else x$errors[[tag]] <- z$error
    sm_save(x, paste0(path, ".checkpoint"))
  }
  if (length(x$snapshots) == 5L) {
    d <- fr$all; X <- tp_design(d, FALSE); eta <- tp_eta(ob, X, d$wallet_episode)
    rows <- list(data.frame(family = "OB", lt = mean(ob_lt(eta, ob$psi, ob$phi)),
                           E = mean(ob_mean(eta, ob$psi, ob$phi))))
    for (tag in c("LN", "B1", "G1")) {
      parts <- list(Z0 = x$snapshots$Z0, Z1 = x$snapshots$Z1, INT = x$snapshots[[tag]])
      sh <- tp_quantities(tag, parts, NULL, fr, NULL, "All")$shares
      rows[[length(rows) + 1L]] <- data.frame(family = tag, lt = sh$I_lt_0.1, E = sh$mean_I)
    }
    x$summary <- do.call(rbind, rows); x$observed <- c(lt = mean(d$value < .1), E = mean(d$value))
    x$ob <- ob; x$ok <- all(is.finite(as.matrix(x$summary[-1]))) &&
      all(as.matrix(x$summary[-1]) >= 0 & as.matrix(x$summary[-1]) <= 1)
  }
  x$seconds <- proc.time()[["elapsed"]] - t0
  sm_save(x, path); cat("FAMILY", id, "ok", x$ok, "seconds", x$seconds, "\n"); flush.console()
  sm_assert(x$ok, paste("Family draw failed without replacement:", id))
  rm(x, S, fr, op); invisible(gc(FALSE))
}
cat("FAMILY_WORKER_COMPLETE\n")
