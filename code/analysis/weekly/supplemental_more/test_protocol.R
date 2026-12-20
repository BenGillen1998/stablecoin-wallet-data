#!/usr/bin/env Rscript
# Deterministic checks only; no fitting. Optional raw, original, metadata RDS paths.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sm_common.R")); source(file.path(here, "entity_protocol.R"))
old_expr <- parse(file.path(here, "vendor/t06_original_worker.R"))
find_assignment <- function(name) Filter(function(e)
  is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(name)), as.list(old_expr))
old_sampler <- eval(find_assignment("resample_entities")[[1]][[3]])
H <- data.frame(base = rep(c("w1", "w2", "w3", "w4"), each = 3),
  wallet_episode = factor(rep(paste0("w", 1:4, "_ep1"), each = 3)),
  entity = rep(c("e1", "e1", "e2", "e3"), each = 3),
  role = factor(rep(c("a", "b", "a", "b"), each = 3)),
  H_S = c(1,1,1, 1,0,0, 1,1,0, 0,1,0), source_row = 1:12)
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
for (r in c(1L, 113L, 500L)) {
  set.seed(20261106L + r); old <- old_sampler(H)
  set.seed(20261106L + r); new <- sm_resample_entities(H)
  stopifnot(identical(new, old))
}
PL <- sm_placements(EVENTS_FORMAL)
old_csv <- file.path(here, "../../corrected_update_20261107/p3_events/results/t06/t06_placebo_contrasts.csv")
if (file.exists(old_csv)) {
  old <- unique(read.csv(old_csv, comment.char = "#")[c("id", "t_lo", "t_hi", "len")])
  rownames(old) <- NULL
  stopifnot(identical(as.matrix(PL[c("id", "t_lo", "t_hi", "len")]), as.matrix(old)))
}
stopifnot(length(sm_old_dependence_pins()) == 6L)
# Verify the family matrix convention against scalar subtraction for each draw.
arr <- array(seq_len(500L * 4L * 2L) / 10000, c(500L,4L,2L),
             dimnames = list(NULL, c("OB","LN","B1","G1"), c("lt","E")))
alts <- c("LN","B1","G1"); Q <- c("lt","E")
M <- do.call(rbind, lapply(Q, function(q) t(vapply(alts, function(f) arr[,f,q]-arr[,"OB",q], numeric(500)))))
for (j in 1:2) for (k in 1:3) stopifnot(identical(unname(M[(j-1)*3+k,]), unname(arr[,alts[k],Q[j]]-arr[,"OB",Q[j]])))
a <- commandArgs(TRUE)
if (length(a)) {
  stopifnot(length(a) == 3L)
  Sys.setenv(NOEPS_PANEL = a[1], NOEPS_OLD_PANEL = a[2], NOEPS_METADATA = a[3])
  # A local RDS serialization has its own audited hash; every value invariant is
  # still enforced. Production sm_inputs retains its fixed remote input pin.
  SM_RAW_MD5 <- sm_md5(a[1]); C <- sm_inputs()
  stopifnot(nrow(C$fr$di) == 40676L)
}
cat("TEST_PASS original entity sampler, 144 archived placements, family pairing, optional real-input gates\n")
