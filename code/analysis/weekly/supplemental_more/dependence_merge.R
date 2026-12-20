#!/usr/bin/env Rscript
# DEPENDENCE_OUT CORE_EVENTS_OUT. Only the two dependence summaries in the paper.
a <- commandArgs(TRUE); if (length(a) != 2L) stop("DEPENDENCE_OUT CORE_EVENTS_OUT")
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sm_common.R")); OUT <- a[1]; EVENT <- a[2]; pins <- sm_pins("dependence_worker.R")
P <- readRDS(file.path(EVENT, "point_LN.rds")); stopifnot(isTRUE(P$ok_event), identical(P$raw_panel_md5, SM_RAW_MD5))
cid <- P$contrasts$contrast_id; hat <- P$contrasts$mean_I_change_hat
entity <- matrix(NA_real_, 12L, 500L); wallet <- entity
for (r in 1:500) {
  x <- readRDS(file.path(OUT, "entity", sprintf("rep_%05d.rds", r)))
  stopifnot(isTRUE(x$ok), identical(x$code_md5, pins), x$id == r, x$seed == 20261106L + r,
            identical(x$raw_md5, SM_RAW_MD5), isTRUE(x$flow_frame_gate))
  stopifnot(identical(x$contrasts$contrast_id, cid)); entity[, r] <- x$contrasts$mean_I_change_hat
}
for (j in seq_along(TP_IDS)) {
  r <- TP_IDS[j]; x <- readRDS(file.path(EVENT, "reps", sprintf("rep_%05d.rds", r)))
  stopifnot(isTRUE(x$ok_event), identical(x$code_md5, P$code_md5), identical(x$raw_panel_md5, SM_RAW_MD5),
    identical(x$seed, 20260915L + r), identical(x$contrasts$contrast_id, cid))
  wallet[, j] <- x$contrasts$mean_I_change_hat
}
eb <- tp_sup_t(entity, hat, "t06:entity_mean_12")
wb <- tp_sup_t(wallet, hat, "event_mean_12")
res <- data.frame(contrast_id = cid, estimate_pp = 100 * hat,
  entity_sd_pp = 100 * eb$sd, wallet_sd_pp = 100 * wb$sd, sd_ratio = eb$sd / wb$sd,
  entity_supt_lo_pp = 100 * eb$lo, entity_supt_hi_pp = 100 * eb$hi,
  wallet_supt_lo_pp = 100 * wb$lo, wallet_supt_hi_pp = 100 * wb$hi, n_entity = 500L, n_wallet = 500L)
write.csv(res, file.path(OUT, "entity_vs_wallet_contrasts.csv"), row.names = FALSE)
PL <- readRDS(file.path(OUT, "placebo_placements.rds")); stopifnot(nrow(PL) == 144L)
placebo <- lapply(PL$id, function(id) {
  x <- readRDS(file.path(OUT, "placebo", sprintf("pl_%04d.rds", id)))
  stopifnot(isTRUE(x$ok), identical(x$code_md5, pins), identical(x$raw_md5, SM_RAW_MD5), x$id == id)
  data.frame(id = id, len = x$len, t_lo = x$t_lo, t_hi = x$t_hi,
    contrast = x$contrasts$contrast, change_pp = 100 * x$contrasts$mean_I_change_hat)
})
PT <- do.call(rbind, placebo)
ps <- do.call(rbind, lapply(seq_along(cid), function(j) {
  bits <- strsplit(cid[j], "::", fixed = TRUE)[[1]]; len <- if (bits[1] == "E2") 1L else 3L
  z <- PT$change_pp[PT$len == len & PT$contrast == bits[2]]; stopifnot(length(z) == 72L)
  data.frame(contrast_id = cid[j], estimate_pp = 100 * hat[j], placebo_n = length(z),
    placebo_mean_pp = mean(z), placebo_sd_pp = sd(z),
    placebo_q025_pp = quantile(z, .025, names = FALSE, type = 7),
    placebo_q975_pp = quantile(z, .975, names = FALSE, type = 7))
}))
write.csv(PT, file.path(OUT, "placebo_contrasts.csv"), row.names = FALSE)
write.csv(ps, file.path(OUT, "placebo_summary.csv"), row.names = FALSE)
writeLines(c("500 of 500 entity samples and the original 500 retained wallet IDs; none omitted.",
  "Separate 12-contrast sup-t families under each resampling scheme; coverage is not joint across schemes.",
  "144 overlapping non-event placements are a descriptive scale, not independent replications or an exact test.",
  "The unchanged old total-flow fits were reused after deterministic sample/design gates."), file.path(OUT, "INFERENCE.txt"))
cat("DEPENDENCE_MERGE_COMPLETE\n")
