#!/usr/bin/env Rscript
# entity|placebo OLD_T06 OUT TASK N_TASKS [IDS]
# Reuses unchanged A2 only after reconstructing the same sample/design.
a <- commandArgs(TRUE); if (!length(a) %in% c(5L, 6L)) stop("MODE OLD_T06 OUT TASK N_TASKS [comma-separated IDS]")
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sm_common.R")); source(file.path(here, "entity_protocol.R"))
MODE <- a[1]; OLD <- a[2]; OUT <- a[3]; task <- as.integer(a[4]); nt <- as.integer(a[5])
stopifnot(MODE %in% c("entity", "placebo"), task >= 1L, task <= nt,
          nt <= if (MODE == "entity") 500L else 144L)
C <- sm_inputs(); H <- C$H; B <- C$B; P <- C$P; oldpins <- sm_old_dependence_pins()
pins <- sm_pins("dependence_worker.R"); RNGkind("Mersenne-Twister", "Inversion", "Rejection")
flow_centre <- frame_centres(B, B[, P$keys, drop = FALSE], "throughput", 0)
PL <- sm_placements(P$events)
stopifnot(identical(readRDS(file.path(OLD, "placebo_placements.rds")), PL))
if (MODE == "entity") {
  roles <- Sys.getenv("NOEPS_ROLES", file.path(SM_R, "fourcell_PRIMARY_dd/p6_relabel/wallet_roles.csv"))
  EM <- sm_entity_map(roles); H <- sm_add_entities(H, EM); B <- sm_add_entities(B, EM)
  write_map <- file.path(OUT, "entity_map.csv"); dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(write_map)) write.csv(EM, write_map, row.names = FALSE)
  ids <- 1:500
} else ids <- 1:144
ids <- if (length(a) == 6L) as.integer(strsplit(a[6], ",", fixed = TRUE)[[1]]) else ids[seq.int(task, length(ids), by = nt)]
stopifnot(length(ids) > 0L, !anyDuplicated(ids), all(ids >= 1L), all(ids <= if (MODE == "entity") 500L else 144L))
sm_write_session(OUT, paste0(MODE, "_", min(ids)), C$inputs)
if (!file.exists(file.path(OUT, "placebo_placements.rds"))) sm_save(PL, file.path(OUT, "placebo_placements.rds"))
for (id in ids) {
  filename <- if (MODE == "entity") sprintf("rep_%05d.rds", id) else sprintf("pl_%04d.rds", id)
  path <- file.path(OUT, MODE, filename); old_path <- file.path(OLD, MODE, filename)
  old <- readRDS(old_path); seed <- if (MODE == "entity") 20261106L + id else NA_integer_
  stopifnot(isTRUE(old$ok_a2), isTRUE(old$ok_parts), identical(unname(old$script_md5), oldpins))
  if (file.exists(path)) {
    x <- readRDS(path)
    stopifnot(isTRUE(x$ok), identical(x$code_md5, pins), identical(x$old_md5, sm_md5(old_path)),
              identical(x$raw_md5, SM_RAW_MD5), identical(x$id, id),
              identical(x$seed, seed), identical(x$mode, MODE)); next
  }
  EF <- P$events; t0 <- proc.time()[["elapsed"]]
  if (MODE == "entity") {
    stopifnot(identical(old$seed, seed), identical(old$rep_id, id))
    set.seed(seed); S <- sm_resample_entities(H)
    set.seed(seed); S0 <- sm_resample_entities(B)
    stopifnot(identical(S$source_row, S0$source_row), identical(S$wallet_episode, S0$wallet_episode))
    dF <- setNames(unname(old$a2[paste0("assetStablecoin:EV", EF$id)]), as.character(EF$id))
  } else {
    pl <- PL[PL$id == id, ]; stopifnot(old$id == id, old$t_lo == pl$t_lo, old$t_hi == pl$t_hi, old$len == pl$len)
    EF <- rbind(EF[, c("id", "t_lo", "t_hi")], data.frame(id = "PL", t_lo = pl$t_lo, t_hi = pl$t_hi))
    S <- H; S0 <- B; dF <- setNames(rep(0, 7), EF$id); dF[["PL"]] <- old$dF
  }
  # Since every total-flow input is identical, its old fit is unchanged. The
  # original protocol, map, seeds and placements are pinned above; old files
  # did not store row vectors, so the original sample is reconstructed here.
  stopifnot(identical(sm_flow_frame(S, P, EF, flow_centre), sm_flow_frame(S0, P, EF, flow_centre)), all(is.finite(dF)))
  fr <- sm_frames(S, P, EF)
  if (MODE == "entity") stopifnot(nrow(fr$all) == old$rows)
  x <- list(id = id, seed = seed, mode = MODE, ok = FALSE, code_md5 = pins,
    raw_md5 = SM_RAW_MD5, old_path = old_path, old_md5 = sm_md5(old_path), flow_frame_gate = TRUE,
    sample_rows = as.integer(S$source_row), dF = dF, attempts = list(), parts = list())
  if (MODE == "placebo") { x$t_lo <- pl$t_lo; x$t_hi <- pl$t_hi; x$len <- pl$len }
  for (tag in c("Z0", "Z1", "LN")) {
    part <- if (tag == "LN") "INT" else tag
    z <- tryCatch(sm_part_fit(tag, fr, P, TRUE), error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    x$attempts[[part]] <- z$attempts
    if (isTRUE(z$ok)) x$parts[[part]] <- z$snapshot else x$errors[[part]] <- z$error
    sm_save(x, paste0(path, ".checkpoint"))
  }
  if (length(x$parts) == 3L) {
    d <- fr$all; eta <- lapply(x$parts, function(s) tp_eta(s, tp_design(d, TRUE), d$wallet_episode))
    x$contrasts <- tp_event_contrasts(x$parts, dF, d$EV, eta$Z0, eta$Z1, eta$INT,
      tp_disp(x$parts$INT, TP_SPEC$LN, d), "LN", ids = if (MODE == "entity") P$events$id else "PL")
    x$ok <- all(is.finite(x$contrasts$mean_I_change_hat))
  }
  x$seconds <- proc.time()[["elapsed"]] - t0; sm_save(x, path)
  cat(MODE, id, "ok", x$ok, "seconds", x$seconds, "\n"); flush.console()
  sm_assert(x$ok, paste("Dependence fit failed; no replacement", MODE, id))
  rm(x, S, S0, fr); invisible(gc(FALSE))
}
cat("DEPENDENCE_WORKER_COMPLETE\n")
