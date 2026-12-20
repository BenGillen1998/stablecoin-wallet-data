# Shared no-epsilon event run, with unchanged $1 filtering and sampling frame.
# Source by absolute path; no dependencies on the submit directory or scratch.
ne_script_dir <- function() {
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f) != 1L) stop("Run this entry point using Rscript")
  dirname(normalizePath(sub("^--file=", "", f)))
}
NE_DIR <- ne_script_dir()
ne_md5 <- function(p) {
  if (!file.exists(p)) stop("Missing input: ", p)
  unname(tools::md5sum(p))
}
NE_VENDOR_PINS <- c(hier_lib.R = "57ba827158bd7e589a926c8e97de7dd1",
  hier_fit_lib.R = "e69875af8cb87f8e3f62122dcf553ea8",
  hier_boot_lib.R = "563a139a30b8c926b3fc29698aabf71b",
  event_windows.R = "10e2eed86a7d1710899f621ed3eb3b3c",
  tp_lib.R = "e99f930802a36838c1f81ac05f90f2f0")
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
for (f in names(NE_VENDOR_PINS)) {
  p <- file.path(NE_DIR, "vendor", f)
  stopifnot(identical(ne_md5(p), NE_VENDOR_PINS[[f]]))
  source(p)
}
source(file.path(NE_DIR, "event_predictions.R"))
NE_CODE_FILES <- c("event_common.R", "event_predictions.R", "event_point.R", "event_worker.R",
                   paste0("vendor/", names(NE_VENDOR_PINS)))
ne_code_pins <- function() setNames(vapply(file.path(NE_DIR, NE_CODE_FILES), ne_md5, ""), NE_CODE_FILES)
ne_save <- function(x, path) {
  tmp <- paste0(path, ".", Sys.getpid(), ".tmp")
  saveRDS(x, tmp, version = 3)
  if (!file.rename(tmp, path)) stop("Atomic output rename failed: ", path)
}
ne_load <- function(panel_path, baseline_panel, frozen_point, out, expected_panel_md5) {
  if (!grepl("^[a-f0-9]{32}$", expected_panel_md5)) stop("Supply the audited raw panel MD5")
  stopifnot(identical(ne_md5(panel_path), expected_panel_md5),
    identical(ne_md5(baseline_panel), "236ea13b4c61f2e79a12fbdc7f5b6a11"),
    identical(ne_md5(frozen_point), "d743c0e140d538fa585a79716b5efb39"))
  H <- readRDS(panel_path); B <- readRDS(baseline_panel); P <- readRDS(frozen_point)
  stopifnot(nrow(H) == 122511L, sum(H$H_S) == 49617L, nrow(H) == nrow(B),
    identical(P$family, "LN"), identical(P$events, EVENTS_FORMAL))
  # These equalities justify reusing A2 and the same wallet-bootstrap draws.
  invariant <- c("wallet_episode", "t_num", "tenure", "ETHPRICE_z", "T6MFF_z", "role",
                 "A_E", "A_S", "H_E", "H_S", "Z", "B", "C")
  for (v in invariant) {
    if (!v %in% names(B) || !identical(H[[v]], B[[v]])) stop("Changed frozen column: ", v)
  }
  stopifnot("M_S_raw" %in% names(H), "M_S_raw" %in% names(B),
            identical(H$M_S_raw, B$M_S_raw), identical(H$M_S, H$M_S_raw))
  k <- H$H_S == 1L
  stopifnot(all(is.finite(H$M_S[k])), all(H$M_S[k] >= 0 & H$M_S[k] <= 1))
  H$source_row <- seq_len(nrow(H)); B$source_row <- seq_len(nrow(B))
  # eps=0 is explicit; tp_frames splits exactly at 0 and 1, without clamping.
  fr <- tp_frames(H, P$keys, 0, P$centre, P$events, P$bases)
  ne_frame_gate(H, fr)
  oldfr <- tp_frames(B, P$keys, P$eps, P$centre, P$events, P$bases)
  stopifnot(identical(tp_design(fr$all, TRUE), tp_design(oldfr$all, TRUE)),
            identical(fr$all$EV, oldfr$all$EV))
  # Frozen centering must agree with the unchanged original full-panel value.
  cen <- frame_centres(H, H[, P$keys, drop = FALSE], "magnitude", 0)
  stopifnot(isTRUE(all.equal(cen, P$centre, tolerance = 1e-14)))
  provenance <- data.frame(input = c("raw_panel", "baseline_panel", "frozen_point"),
    path = c(panel_path, baseline_panel, frozen_point),
    md5 = vapply(c(panel_path, baseline_panel, frozen_point), ne_md5, ""), stringsAsFactors = FALSE)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  list(H = H, P = P, fr = fr, provenance = provenance, code_md5 = ne_code_pins(),
       raw_panel_md5 = expected_panel_md5)
}
ne_frame_gate <- function(S, fr) {
  d <- fr$all; src <- which(S$H_S == 1L)
  stopifnot(nrow(d) == length(src),
    identical(as.numeric(d$value), as.numeric(S$M_S_raw[src])),
    nrow(fr$d1) == sum(S$M_S_raw[src] > 0),
    nrow(fr$di) == sum(S$M_S_raw[src] > 0 & S$M_S_raw[src] < 1),
    all(is.finite(fr$di$ly)), all(d$z0 == (d$value == 0)),
    all(fr$d1$z1 == (fr$d1$value == 1)),
    sum(fr$di$value > 0 & fr$di$value <= 1e-6) ==
      sum(S$M_S_raw[src] > 0 & S$M_S_raw[src] <= 1e-6))
  invisible(TRUE)
}
ne_fit <- function(fr, P, dF, rep_id, seed, check_all_rows = FALSE) {
  ans <- list(rep_id = rep_id, seed = seed, eps = 0, ok_event = FALSE,
              dF = dF, attempts = list(), parts = list(), eta_gap = list(), cells = tp_cells(fr$all))
  t0 <- proc.time()[["elapsed"]]
  for (tag in c("Z0", "Z1", "LN")) {
    part <- if (tag == "LN") "INT" else tag
    z <- tp_fit(tag, fr, P$bases, TRUE)
    ans$attempts[[part]] <- z$attempts
    if (!is.null(z$fit)) {
      snap <- tp_snapshot(z$fit)
      validation <- tryCatch({
        gap <- tp_check_eta(z$fit, snap, fr[[TP_SPEC[[tag]]$data]], TRUE)
        if (check_all_rows) {
          native <- as.numeric(predict(z$fit, newdata = fr$all, type = "link", allow.new.levels = TRUE))
          manual <- tp_eta(snap, tp_design(fr$all, TRUE), fr$all$wallet_episode)
          stopifnot(max(abs(native - manual)) < 1e-5)
        }
        if (tag == "LN") stopifnot(abs(exp(unname(snap$disp)) - sigma(z$fit)) < 1e-12)
        list(ok = TRUE, gap = gap)
      }, error = function(e) list(ok = FALSE, error = conditionMessage(e)))
      if (validation$ok) {
        ans$parts[[part]] <- snap; ans$eta_gap[[part]] <- validation$gap
      } else ans$validation_errors[[part]] <- validation$error
    }
    rm(z); invisible(gc(FALSE))
  }
  ans$ok_event <- identical(names(ans$parts), c("Z0", "Z1", "INT"))
  if (ans$ok_event) {
    calculation <- tryCatch({
      contrasts <- tp_quantities("LN", NULL, ans$parts, fr, dF, P$groups)$contrasts
      predictions <- ne_predictions(fr$all[rowSums(fr$all$EV) > 0, ], ans$parts, dF, rep_id, seed)
      list(ok = TRUE, contrasts = contrasts, predictions = predictions,
           gap = ne_compare_original_mean(predictions, contrasts))
    }, error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    if (calculation$ok) {
      ans$contrasts <- calculation$contrasts; ans$predictions <- calculation$predictions
      ans$prediction_gate <- calculation$gap
    } else { ans$ok_event <- FALSE; ans$error <- calculation$error }
  }
  ans$seconds <- proc.time()[["elapsed"]] - t0
  ans
}
