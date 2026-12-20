# cu_holding_lib.R -- P5 of the corrected-data paper update (claude_tasks.md): paired duration-family draws on T4's corrected holding
# reconstruction. NEW code only. Source after the unchanged copies:
#   aft_lib.R      certified, md5 38538a878629f0f190805b950da0d2c0 (also the library of T4's corrected aft_fit.R run)
#   holding_lib.R  stability r2, md5 6c90d320d31ebdce626b9e60ff3fa144 (fit_family_bins with normalised-likelihood Newton polish)
#   repair_lib.R   stability repair_overlay_newton, md5 b1c96cb6d769c2156f169be919c46907 (repair_family: direct Newton, >= 2 agreeing starts)
# Frozen before production (2026-11-07):
#   variants  baseline lognormal (exact sufficient-statistic fit) | loglogistic | weibull (2%-binned, baseline screening inherited)
#   ladder    lognormal: fit_exact_retry (point start, then cold). families: survreg+polish from the point fit -> cold tight retry ->
#             repair_family direct Newton (acceptance: finite retained coefficients, max normalised score < 1e-6, positive-definite
#             information; >= 2 distinct valid starts agreeing within 1e-6 on targets and scale, 1e-10 on normalised log-likelihood)
#   no replacement, no dropped draw: a draw that fails every step is recorded as failed and leaves the family unvalidated
CU_FAMILIES <- c('loglogistic', 'weibull')
CU_VARIANTS <- c('baseline', CU_FAMILIES)

fit_family_ladder <- function(S, bins, baseline, point, dist) {
  f <- fit_family_bins(S, bins, baseline, dist, start = point$fits[[dist]])
  if (isTRUE(f$ok)) { f$retried <- FALSE; f$recovered <- FALSE; f$step <- 'standard'; return(f) }
  g <- fit_family_bins(S, bins, baseline, dist, start = NULL, tight = TRUE)
  if (isTRUE(g$ok)) { g$retried <- TRUE; g$recovered <- FALSE; g$step <- 'cold_tight'; g$first_failure <- f$why; return(g) }
  rep <- tryCatch(repair_family(S, bins, baseline, point, g, dist), error = function(e) list(ok = FALSE, why = paste('repair error:', conditionMessage(e))))
  if (isTRUE(rep$ok)) {
    h <- rep$fit; h$retried <- TRUE; h$recovered <- TRUE; h$step <- 'direct_newton'
    h$first_failure <- f$why; h$second_failure <- g$why; h$recovery_checks <- rep$checks; h$recovery_selected <- rep$selected_attempt
    h$recovery_attempts <- lapply(rep$attempts, function(a) a[intersect(names(a), c('ok', 'why', 'max_grad', 'newton_iterations', 'normalized_loglik', 'initialization_rule'))])
    return(h)
  }
  list(ok = FALSE, why = paste('ladder exhausted |', f$why, '|', g$why, '|', rep$why %||% ''), retried = TRUE, recovered = FALSE,
       step = 'failed', dropped = baseline$dropped, max_grad = NA_real_)
}

# one paired draw: the same wallet multiplicities m for all three variants
paired_draw_cu <- function(S0, B, m, point) {
  stopifnot(length(m) == length(S0$wallets), all(m >= 0))
  fits <- list(baseline = fit_exact_retry(S0, m, point$fits$baseline))
  fits$baseline$step <- if (isTRUE(fits$baseline$retried)) 'cold' else 'standard'
  bins <- weight_bins(B, m)
  for (dist in CU_FAMILIES) {
    if (!isTRUE(fits$baseline$ok)) { fits[[dist]] <- list(ok = FALSE, why = 'baseline screening fit failed', step = 'failed'); next }
    fits[[dist]] <- fit_family_ladder(S0, bins, fits$baseline, point, dist)
  }
  terms <- paste0('role:', STABILITY_ROLES)
  for (v in names(fits)) {
    f <- fits[[v]]
    if (isTRUE(f$ok) && (!all(terms %in% names(f$coef)) || any(!is.finite(f$coef[terms])))) {
      fits[[v]]$ok <- FALSE; fits[[v]]$why <- 'target category coefficient non-estimable'
    }
  }
  list(fits = fits, ok = all(vapply(fits, function(f) isTRUE(f$ok), TRUE)))
}

draw_rows_cu <- function(result, id, seed) {
  terms <- paste0('role:', STABILITY_ROLES)
  b <- result$fits$baseline
  bc <- if (isTRUE(b$ok)) unname(b$coef[terms]) else rep(NA_real_, 5)
  do.call(rbind, lapply(CU_VARIANTS, function(v) {
    f <- result$fits[[v]]; cf <- if (isTRUE(f$ok)) unname(f$coef[terms]) else rep(NA_real_, 5)
    data.frame(replicate = id, seed = seed, variant = v, metric = 'holding_beta', category = STABILITY_ROLES,
               value = cf, difference = cf - bc, fit_ok = isTRUE(f$ok), joint_ok = isTRUE(result$ok),
               step = f$step %||% '', retried = isTRUE(f$retried), recovered = isTRUE(f$recovered),
               max_gradient = f$max_grad %||% NA_real_, iterations = if (is.null(f$iterations)) NA_integer_ else f$iterations,
               newton_iterations = f$newton_iterations %||% NA_integer_, sigma = f$sigma %||% NA_real_,
               dropped = paste(f$dropped, collapse = '|'), failure = f$why %||% '', stringsAsFactors = FALSE)
  }))
}

# the per-wallet observed seven-day counts and the top five (point step only; no fitting)
top_five <- function(S) {
  inflow <- S$WA$eligible + S$WA$anomalous
  S$wallets[order(-inflow, S$wallets)][seq_len(5)]
}
