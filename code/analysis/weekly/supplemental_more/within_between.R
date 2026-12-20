#!/usr/bin/env Rscript
# FAMILY_POINTS_RDS OUT. Only the existing ordered-beta imbalance point slopes.
a <- commandArgs(TRUE); if (length(a) != 2L) stop("FAMILY_POINTS_RDS OUT")
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "sm_common.R")); C <- sm_inputs(); P <- C$P; OUT <- a[2]
OP <- readRDS(a[1]); stopifnot(identical(OP$input_md5, SM_RAW_MD5)); base <- OP$models$OB
path <- file.path(OUT, "within_between.rds")
if (file.exists(path)) {
  cached <- readRDS(path)
  stopifnot(isTRUE(cached$ok), identical(cached$raw_md5, SM_RAW_MD5),
    identical(cached$code_md5, sm_pins("within_between.R")), identical(cached$original_point_md5, sm_md5(a[1])))
  cat("WITHIN_BETWEEN_ALREADY_COMPLETE\n"); quit(save = "no", status = 0)
}
d <- C$fr$all
em <- ave(d$log_amount, d$wallet_episode, FUN = function(x) mean(x[is.finite(x)]))
d$log_amount_w <- d$log_amount - em
d$log_amount_b <- d$log_amount_c - d$log_amount_w
stopifnot(max(abs(d$log_amount_w + d$log_amount_b - d$log_amount_c)) < 1e-9)
rhs <- "value ~ CAL + TEN + ETHPRICE_z + T6MFF_z + log_amount_w + log_amount_b + role + (1 | wallet_episode)"
fit <- sm_ladder(rhs, d, P$bases, ordbeta(link = "logit"))
x <- list(ok = fit$ok, attempts = fit$attempts, raw_md5 = SM_RAW_MD5,
          code_md5 = sm_pins("within_between.R"), original_point_md5 = sm_md5(a[1]))
if (fit$ok) {
  x$snapshot <- ob_snapshot(fit$fit)
  x$likelihood_gain <- x$snapshot$logLik - base$logLik
  x$ok <- is.finite(x$likelihood_gain) && x$likelihood_gain >= -1e-4
  x$slopes <- data.frame(model = "Ordered beta", original = unname(base$cond["log_amount_c"]),
    within = unname(x$snapshot$cond["log_amount_w"]), between = unname(x$snapshot$cond["log_amount_b"]))
}
sm_save(x, path)
sm_assert(x$ok, "Within/between fit failed convergence or nesting gate; diagnostics retained")
write.csv(x$slopes, file.path(OUT, "within_between_slopes.csv"), row.names = FALSE)
sm_write_session(OUT, "within_between", C$inputs)
cat("WITHIN_BETWEEN_COMPLETE; point slopes only; direction is not fitted\n")
