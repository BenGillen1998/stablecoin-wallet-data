# Release-only path bootstrap; statistical expressions below are unchanged.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)[1])
  d <- dirname(normalizePath(f, winslash="/", mustWork=TRUE))
  while (!file.exists(file.path(d, "portable_paths.R"))) {
    parent <- dirname(d)
    if (identical(parent,d)) stop("Cannot locate weekly/portable_paths.R")
    d <- parent
  }
  sys.source(file.path(d,"portable_paths.R"), .GlobalEnv)
})
# Shared input gates and historical methods for retained supplementary results.
SM_DIR <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
SM_M <- weekly_data("")
SM_R <- weekly_reference("")
SM_RAW_MD5 <- "45efb2c76525f20abf0effaa396102c9"
sm_md5 <- function(p) { if (!file.exists(p)) stop("Missing input: ", p); unname(tools::md5sum(p)) }
sm_assert <- function(x, msg) if (length(x) != 1L || !isTRUE(x)) stop(msg, call. = FALSE)
SM_LIBS <- c(hier_lib.R = "57ba827158bd7e589a926c8e97de7dd1",
  hier_fit_lib.R = "e69875af8cb87f8e3f62122dcf553ea8", hier_boot_lib.R = "563a139a30b8c926b3fc29698aabf71b",
  event_windows.R = "10e2eed86a7d1710899f621ed3eb3b3c", tp_lib.R = "e99f930802a36838c1f81ac05f90f2f0",
  t05_lib.R = "614bf662e51e86f086c22ad6eb0603ff")
for (nm in names(SM_LIBS)) {
  p <- file.path(SM_DIR, "vendor", nm)
  sm_assert(identical(sm_md5(p), SM_LIBS[[nm]]), paste("Library pin mismatch", nm)); source(p)
}
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
sm_pins <- function(entry) {
  files <- c("sm_common.R", entry, paste0("vendor/", names(SM_LIBS)))
  if (grepl("dependence", entry)) files <- c(files, "entity_protocol.R", "vendor/t06_original_worker.R")
  setNames(vapply(file.path(SM_DIR, files), sm_md5, ""), files)
}
sm_save <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".", Sys.getpid(), ".tmp"); saveRDS(x, tmp, version = 3)
  sm_assert(file.rename(tmp, path), paste("Atomic rename failed", path))
}
sm_inputs <- function() {
  raw <- Sys.getenv("NOEPS_PANEL", file.path(SM_M, "no_epsilon_rerun_20261123/inputs/hier_panel.rds"))
  old <- Sys.getenv("NOEPS_OLD_PANEL", file.path(SM_R, "hierarchy_fourcell_PRIMARY_bal_rl_dd_gfix2/hier_panel.rds"))
  meta <- Sys.getenv("NOEPS_METADATA", file.path(SM_M, "reviewer_20261106/tc/three_part/point_LN.rds"))
  expected <- c(SM_RAW_MD5, "236ea13b4c61f2e79a12fbdc7f5b6a11", "d743c0e140d538fa585a79716b5efb39")
  hashes <- vapply(c(raw, old, meta), sm_md5, "")
  sm_assert(identical(unname(hashes), expected), "Input hash mismatch")
  H <- readRDS(raw); B <- readRDS(old); P <- readRDS(meta)
  invariant <- c("base", "wallet_episode", "t_num", "tenure", "role", "A_E", "A_S", "H_E", "H_S",
                 "Z", "B", "C", "ETHPRICE_z", "T6MFF_z", "M_S_raw")
  for (v in invariant) sm_assert(identical(H[[v]], B[[v]]), paste("Frozen field changed", v))
  stopifnot(nrow(H) == 122511L, sum(H$H_S) == 49617L,
            identical(H$M_S, H$M_S_raw), identical(P$events, EVENTS_FORMAL))
  H$source_row <- B$source_row <- seq_len(nrow(H))
  fr <- sm_frames(H, P)
  stopifnot(sum(fr$all$value == 0) == 4427L, sum(fr$all$value == 1) == 4514L,
            nrow(fr$di) == 40676L, sum(fr$all$value < .1) == 34811L)
  list(H = H, B = B, P = P, fr = fr, inputs = data.frame(name = c("raw", "original", "metadata"),
    path = c(raw, old, meta), md5 = unname(hashes)))
}
sm_frames <- function(H, P, events = P$events) {
  fr <- tp_frames(H, P$keys, 0, P$centre, events, P$bases)
  v <- H$M_S_raw[H$H_S == 1L]
  stopifnot(identical(as.numeric(fr$all$value), as.numeric(v)), nrow(fr$d1) == sum(v > 0),
    nrow(fr$di) == sum(v > 0 & v < 1), all(is.finite(fr$di$ly)), all(is.finite(fr$di$odds)))
  fr
}
sm_direct_gate <- function(S, path, id) {
  dr <- readRDS(path)
  stopifnot(identical(dr$seed, 20260915L + id), isTRUE(dr$ok),
            identical(as.integer(S$source_row), as.integer(dr$sample_rows)))
  invisible(sm_md5(path))
}
sm_part_fit <- function(tag, fr, P, events = FALSE) {
  f <- tp_fit(tag, fr, P$bases, events)
  ans <- list(ok = !is.null(f$fit), attempts = f$attempts)
  if (ans$ok) {
    ans$snapshot <- tp_snapshot(f$fit)
    ans$eta_gap <- tp_check_eta(f$fit, ans$snapshot, fr[[TP_SPEC[[tag]]$data]], events)
  }
  ans
}
sm_ladder <- function(rhs, d, BS, family, disp_rhs = NULL) {
  attempts <- list()
  for (tag in names(TP_CONTROLS)) {
    warnings <- character(); t0 <- proc.time()[["elapsed"]]
    m <- tryCatch(withCallingHandlers(fit_in_frame(rhs, d, BS, family = family,
      disp_rhs = disp_rhs, control = TP_CONTROLS[[tag]]), warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }), error = function(e) e)
    if (inherits(m, "error")) attempts[[tag]] <- list(ok = FALSE, error = conditionMessage(m), warnings = warnings)
    else {
      health <- fit_health(m, tag); ok <- fit_verdict(health)$ok
      attempts[[tag]] <- list(ok = ok, health = health, warnings = warnings,
                             seconds = proc.time()[["elapsed"]] - t0)
      if (ok) return(list(ok = TRUE, fit = m, attempts = attempts))
    }
  }
  list(ok = FALSE, fit = NULL, attempts = attempts)
}
sm_write_session <- function(out, name, inputs) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write.csv(inputs, file.path(out, paste0(name, "_inputs.csv")), row.names = FALSE)
  writeLines(capture.output(sessionInfo()), file.path(out, paste0(name, "_sessionInfo.txt")))
}
