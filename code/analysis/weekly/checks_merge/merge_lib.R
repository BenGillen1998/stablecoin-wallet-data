# Pure validation and summaries. No fitting, input mutation, or incomplete merges.
cm_assert <- function(x, message) if (!isTRUE(x)) stop(message, call. = FALSE)
cm_q95 <- function(x) unname(quantile(x, c(.025, .975), type = 7))
cm_finite <- function(x, label) cm_assert(is.numeric(x) && length(x) > 0L && all(is.finite(x)), paste("Nonfinite/missing", label))
cm_fields <- function(x, n, label) cm_assert(all(n %in% names(x)), paste("Missing fields:", label))
cm_read_csv <- function(path, comment.char = "") {
  head <- names(read.csv(path, nrows = 0L, comment.char = comment.char, stringsAsFactors = FALSE, check.names = FALSE))
  chars <- intersect(head, c("base", "wallet", "address", "wallet_episode", "period", "md5", "source_rows_md5", "raw_panel_md5"))
  read.csv(path, comment.char = comment.char, stringsAsFactors = FALSE, check.names = FALSE,
           colClasses = if (length(chars)) setNames(rep("character", length(chars)), chars) else NA)
}
cm_same <- function(a, b, label) cm_assert(identical(unname(a), unname(b)), paste("Mismatch:", label))
cm_hashes <- function(actual, expected, label) {
  cm_assert(!is.null(names(actual)) && !anyDuplicated(names(actual)), paste("Missing/duplicate hash names:", label))
  cm_same(actual, expected, label)
  cm_same(names(actual), names(expected), paste(label, "paths"))
}
cm_health <- function(s, label) {
  cm_fields(s, c("cond", "re_sd", "logLik", "health"), label)
  cm_finite(s$cond, paste(label, "coefficients")); cm_finite(s$logLik, paste(label, "likelihood"))
  h <- s$health
  cm_assert(isTRUE(h$pdHess) && identical(h$conv, 0L) && length(h$max_grad) == 1L && is.finite(h$max_grad) && h$max_grad <= 1,
            paste("Unaccepted fit:", label))
  cm_assert(length(s$re_sd) == 1L && is.finite(s$re_sd) && s$re_sd >= 0, paste("Invalid random-effect SD:", label))
}
cm_expected_folds <- function(d, scheme, seed = 20261106L) {
  # Exact original worker algorithm, including factor levels and row ordering.
  set.seed(seed)
  if (scheme == "wallet") {
    w <- unique(d[, c("base", "role")]); w <- w[order(w$base), ]; w$fold <- NA_integer_
    for (g in levels(w$role)) { k <- which(w$role == g); w$fold[k] <- sample(rep_len(1:5, length(k))) }
    f <- w$fold[match(d$base, w$base)]
  } else {
    cm_assert(scheme == "block", "Unknown fold scheme")
    first <- tapply(d$t_num, as.character(d$wallet_episode), min)
    b <- paste(as.character(d$wallet_episode), (d$t_num - first[as.character(d$wallet_episode)]) %/% 8L)
    u <- sort(unique(b)); fu <- sample(rep_len(1:5, length(u))); f <- fu[match(b, u)]
  }
  cm_assert(all(f %in% 1:5), "Missing fold assignments")
  data.frame(rid = d$source_row, base = as.character(d$base), wallet_episode = as.character(d$wallet_episode),
             t_num = d$t_num, role = as.character(d$role), fold = as.integer(f), stringsAsFactors = FALSE)
}
cm_validate_cv <- function(x, assignment, expected, d, scheme, fold, script_hashes, input_hashes) {
  cm_fields(x, c("scheme", "fold", "rows", "periods", "diag", "fits", "n_train", "n_test", "script_md5", "input_md5"), "CV bundle")
  cm_assert(identical(x$scheme, scheme) && identical(x$fold, as.integer(fold)), "Wrong CV fold identity")
  cm_hashes(x$script_md5, script_hashes, "CV code"); cm_hashes(x$input_md5, input_hashes, "CV input")
  cm_same(names(assignment), names(expected), "assignment columns")
  cm_assert(nrow(assignment) == nrow(expected), "Incomplete fold assignment file")
  for (nm in names(expected)) cm_assert(identical(as.character(assignment[[nm]]), as.character(expected[[nm]])), paste("Changed assignments", nm))
  r <- x$rows; p <- x$periods; ix <- which(expected$fold == fold)
  cm_assert(nrow(r) == length(ix) && x$n_test == length(ix) && x$n_train == nrow(d) - length(ix), "CV row counts differ")
  cm_fields(r, c("rid", "base", "period", "role", "t_num", "log_amount", "I", "scheme", "fold"), "CV rows")
  cm_assert(!anyDuplicated(r$rid) && identical(as.integer(r$rid), as.integer(expected$rid[ix])), "Wrong/duplicate held-out rows")
  for (nm in c("base", "role", "t_num")) cm_assert(identical(as.character(r[[nm]]), as.character(expected[[nm]][ix])), paste("CV identity", nm))
  cm_assert(identical(as.character(r$period), expected$wallet_episode[ix]), "Wrong held-out period")
  cm_assert(identical(as.numeric(r$I), as.numeric(d$value[ix])) && identical(as.numeric(r$log_amount), as.numeric(d$log_amount[ix])), "Changed response/total flow")
  cm_assert(all(r$scheme == scheme) && all(r$fold == fold), "Row fold label mismatch")
  pred <- c("E_tp", "lt_tp", "P0_tp", "P1_tp", "E_ob", "lt_ob", "P0_ob", "P1_ob", "E_tp_pi", "lt_tp_pi", "E_ob_pi", "lt_ob_pi")
  cm_fields(r, c(pred, "lpd_tp", "lpd_ob"), "CV predictions")
  for (nm in c(pred, "lpd_tp", "lpd_ob")) cm_finite(r[[nm]], nm)
  cm_assert(all(as.matrix(r[pred]) >= -1e-12 & as.matrix(r[pred]) <= 1 + 1e-12), "CV probability outside [0,1]")
  cm_fields(p, c("period", "base", "role", "n_te", "n_tr", "lpd_tp", "lpd_ob"), "CV period scores")
  cm_assert(!anyDuplicated(p$period) && setequal(as.character(p$period), unique(r$period)), "Missing/duplicate period scores")
  ii <- match(p$period, r$period)
  cm_assert(identical(as.character(p$base), as.character(r$base[ii])) && identical(as.character(p$role), as.character(r$role[ii])), "Period wallet/category mismatch")
  te <- table(r$period); tr <- table(expected$wallet_episode[expected$fold != fold])
  ntr <- as.integer(tr[match(p$period, names(tr))]); ntr[is.na(ntr)] <- 0L
  cm_assert(identical(as.integer(p$n_te), as.integer(te[p$period])) && identical(as.integer(p$n_tr), ntr), "Period train/test count mismatch")
  for (nm in c("lpd_tp", "lpd_ob")) cm_finite(p[[nm]], paste("period", nm))
  cm_assert(identical(names(x$fits), c("Z0", "Z1", "LN", "OB")), "Wrong CV components")
  for (nm in names(x$fits)) cm_health(x$fits[[nm]], paste(scheme, fold, nm))
  dg <- x$diag; cm_assert(identical(dg$part, c("Z0", "Z1", "LN", "OB")), "Wrong CV diagnostic parts")
  for (nm in c("grid", "laplace", "seconds", "max_grad", "re_sd")) cm_finite(dg[[nm]], paste("fold diagnostic", nm))
  cm_assert(max(abs(dg$grid[dg$part == "LN"] - dg$laplace[dg$part == "LN"])) < .5, "Gaussian quadrature check failed")
  cm_assert(max(abs(dg$laplace - vapply(x$fits, function(s) s$logLik, 0))) < 1e-8, "CV likelihood diagnostics mismatch")
  invisible(TRUE)
}
cm_score_cv <- function(rows, periods, seed = 20261106L, B = 2000L) {
  # The RNG is seeded ONCE, then consumed in wallet, block order, as in t05_merge.R.
  set.seed(seed); out <- list(); draw_values <- list(); fold_out <- list()
  for (sch in c("wallet", "block")) {
    d <- rows[rows$scheme == sch, ]; p <- periods[periods$scheme == sch, ]
    cm_assert(nrow(d) > 0L && !anyDuplicated(d$rid), "Incomplete/duplicate CV scheme")
    wl <- sort(unique(d$base)); rl <- d$role[match(wl, d$base)]; ix <- match(d$base, wl); nw <- tabulate(ix, length(wl))
    sum_w <- function(v) as.numeric(rowsum(v, factor(ix, levels = seq_along(wl)))[, 1])
    byp <- function(col) { z <- rowsum(p[[col]], factor(match(p$base, wl), levels = seq_along(wl))); z[is.na(z)] <- 0; as.numeric(z) }
    scores <- list(period_lpd = list(tp = byp("lpd_tp"), ob = byp("lpd_ob"), higher = TRUE),
      point_lpd = list(tp = sum_w(d$lpd_tp), ob = sum_w(d$lpd_ob), higher = TRUE),
      brier_near = list(tp = sum_w((d$lt_tp - (d$I < .1))^2), ob = sum_w((d$lt_ob - (d$I < .1))^2), higher = FALSE),
      squared_error_I = list(tp = sum_w((d$E_tp - d$I)^2), ob = sum_w((d$E_ob - d$I)^2), higher = FALSE),
      brier_near_plugin = list(tp = sum_w((d$lt_tp_pi - (d$I < .1))^2), ob = sum_w((d$lt_ob_pi - (d$I < .1))^2), higher = FALSE),
      squared_error_I_plugin = list(tp = sum_w((d$E_tp_pi - d$I)^2), ob = sum_w((d$E_ob_pi - d$I)^2), higher = FALSE))
    draws <- replicate(B, unlist(lapply(split(seq_along(wl), rl), function(g) g[sample.int(length(g), length(g), replace = TRUE)]), use.names = FALSE))
    for (s in names(scores)) {
      a <- scores[[s]]; v <- a$tp - a$ob; est <- sum(v) / sum(nw)
      bs <- apply(draws, 2L, function(i) sum(v[i]) / sum(nw[i])); ci <- cm_q95(bs)
      out[[length(out) + 1L]] <- data.frame(scheme = sch, score = s, weeks = sum(nw), wallets = length(wl),
        three_part_per_week = sum(a$tp) / sum(nw), ordered_beta_per_week = sum(a$ob) / sum(nw), tp_minus_ob_per_week = est,
        pct_lo = ci[1], pct_hi = ci[2], better = if (a$higher) "higher" else "lower",
        tp_better_interval_excludes_zero = if (a$higher) ci[1] > 0 else ci[2] < 0,
        ob_better_interval_excludes_zero = if (a$higher) ci[2] < 0 else ci[1] > 0, n_draws = B, stringsAsFactors = FALSE)
      draw_values[[paste(sch, s, sep = ":")]] <- bs
    }
    for (f in 1:5) {
      rr <- d[d$fold == f, ]; pp <- p[p$fold == f, ]; n <- nrow(rr)
      fold_out[[length(fold_out) + 1L]] <- data.frame(scheme = sch, fold = f, weeks = n, wallets = length(unique(rr$base)), periods = nrow(pp),
        logit_normal_log_score = sum(pp$lpd_tp) / n, ordered_beta_log_score = sum(pp$lpd_ob) / n,
        logit_normal_brier = mean((rr$lt_tp - (rr$I < .1))^2), ordered_beta_brier = mean((rr$lt_ob - (rr$I < .1))^2))
    }
  }
  list(scores = do.call(rbind, out), folds = do.call(rbind, fold_out), draws = as.data.frame(draw_values, check.names = FALSE))
}
CM_STD <- c("E_marg", "lt_marg", "P0_marg", "P1_marg", "E_u0", "lt_u0", "P0_u0", "P1_u0")
CM_COND <- c("mean_I", "balanced", "offsetting", "one_sided")
cm_validate_ob <- function(x, id, scripts, raw_hash, source_hash, n_active, groups) {
  cm_assert(isTRUE(x$ok) && identical(as.integer(x$rep_id), as.integer(id)) && identical(x$seed, 20260915L + as.integer(id)), "OB draw failed or identity differs")
  cm_hashes(x$script_md5, scripts, "OB worker code")
  cm_same(x$input_md5, raw_hash, "OB raw panel"); cm_same(x$source_rows_md5, source_hash, "OB source draw")
  cm_assert(identical(as.integer(x$n_active), as.integer(n_active)), "OB active-observation count mismatch")
  cm_health(x$ob, paste("OB draw", id))
  cm_assert(length(x$eta_gap) == 1L && is.finite(x$eta_gap) && x$eta_gap >= 0 && x$eta_gap <= 1e-8, "OB snapshot prediction mismatch")
  cm_assert(is.finite(x$ob$phi) && x$ob$phi > 0 && length(x$ob$psi) == 2L && all(is.finite(x$ob$psi)) && diff(x$ob$psi) > 0, "Invalid OB parameters")
  cm_fields(x$std_ob, c("category", CM_STD), "OB standardized table")
  cm_assert(identical(as.character(x$std_ob$category), groups), "OB category identities/order differ")
  z <- as.matrix(x$std_ob[CM_STD]); cm_assert(is.numeric(z) && all(is.finite(z)) && all(z >= -1e-12 & z <= 1 + 1e-12), "Invalid OB standardized probabilities")
  cm_same(names(x$conditional), CM_COND, "OB conditional quantities")
  cm_finite(x$conditional, "OB calibration"); cm_assert(all(x$conditional >= 0 & x$conditional <= 1), "OB calibration outside [0,1]")
  invisible(TRUE)
}
cm_ob_summary <- function(point, reps, point_cond, obs_point, obs_draws, sup_t) {
  groups <- as.character(point$category); cmp <- setdiff(groups, "Unidentified"); K <- length(reps)
  cm_assert(K == 500L && nrow(obs_draws) == K, "OB inference requires exactly 500 retained draws")
  abs_out <- list(); con_out <- list(); ten_M <- list(); ten_h <- list(); arrays <- list()
  for (q in CM_STD) {
    A <- vapply(reps, function(x) x$std_ob[[q]][match(groups, x$std_ob$category)], numeric(length(groups)))
    h <- point[[q]]; ci <- t(apply(A, 1L, cm_q95)); arrays[[q]] <- A
    abs_out[[q]] <- data.frame(category = groups, quantity = q, estimate = h, boot_mean = rowMeans(A), boot_sd = apply(A, 1L, sd), pct_lo = ci[, 1], pct_hi = ci[, 2], n_draws = K)
    i <- match(cmp, groups); M <- sweep(A[i, , drop = FALSE], 2L, A[match("Unidentified", groups), ], "-")
    hh <- h[i] - h[match("Unidentified", groups)]; c2 <- t(apply(M, 1L, cm_q95))
    con_out[[q]] <- data.frame(model = "ob", quantity = q, category = cmp, estimate = hh, boot_mean = rowMeans(M), boot_sd = apply(M, 1L, sd),
      pct_lo = c2[, 1], pct_hi = c2[, 2], excludes_zero = c2[, 1] > 0 | c2[, 2] < 0, estimate_inside = hh >= c2[, 1] & hh <= c2[, 2], n_draws = K, supt_lo = NA_real_, supt_hi = NA_real_)
    if (q %in% c("E_marg", "lt_marg")) { ten_M[[q]] <- M; ten_h[[q]] <- hh }
  }
  st <- sup_t(do.call(rbind, ten_M), unlist(ten_h, use.names = FALSE), "t05:std10:ob")
  j <- 0L
  for (q in names(ten_M)) { ix <- seq_len(length(cmp)) + j; con_out[[q]]$supt_lo <- st$lo[ix]; con_out[[q]]$supt_hi <- st$hi[ix]; j <- j + length(cmp) }
  ca <- lapply(CM_COND, function(q) {
    v <- vapply(reps, function(x) unname(x$conditional[[q]]), 0); ci <- cm_q95(v); gap <- v - obs_draws[, q]; gc <- cm_q95(gap)
    data.frame(quantity = q, observed = unname(obs_point[[q]]), fitted = unname(point_cond[[q]]), pct_lo = ci[1], pct_hi = ci[2],
      gap = unname(point_cond[[q]] - obs_point[[q]]), gap_lo = gc[1], gap_hi = gc[2], boot_sd = sd(v), n_draws = K)
  })
  list(absolute = do.call(rbind, abs_out), contrasts = do.call(rbind, con_out), calibration = do.call(rbind, ca),
       standardized_draws = arrays, sup_t = st)
}
cm_compare <- function(new, old, keys, values) {
  key <- function(d) do.call(paste, c(d[keys], sep = "\r"))
  a <- key(new); b <- key(old)
  cm_assert(!anyDuplicated(a) && !anyDuplicated(b) && all(a %in% b), "Missing/duplicate old comparison rows")
  old <- old[match(a, b), , drop = FALSE]; z <- new[keys]
  for (nm in values) { cm_finite(new[[nm]], paste("new", nm)); cm_finite(old[[nm]], paste("old", nm)); z[[paste0(nm, "_old")]] <- old[[nm]]; z[[paste0(nm, "_raw")]] <- new[[nm]]; z[[paste0(nm, "_change")]] <- new[[nm]] - old[[nm]] }
  z
}
