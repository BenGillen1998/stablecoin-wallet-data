#!/usr/bin/env Rscript
# t05_cv.R -- reviewer task 5, held-out prediction (analysis_plan.md section 2). One fold of one scheme: fit the three logit-normal parts and the ordered beta on the training weeks,
# then score the held-out weeks. Period effects are integrated over their posterior given the period's training weeks, the prior if there are none; parameters fixed at the fit.
#   Rscript cv_worker.R <wallet|block> <fold 1..5> <OUT>
# Adapted only for validated raw-response input and explicit provenance; fold and scoring algorithms retained.
suppressMessages({ library(glmmTMB); library(splines) })
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"checks_common.R"));load_libs()
a<-commandArgs(TRUE);if(length(a)!=3L)stop("Use wallet|block FOLD OUT")
SCHEME<-a[1];FOLD<-as.integer(a[2]);OUT<-a[3];new_out(OUT)
stopifnot(SCHEME%in%c("wallet","block"),FOLD%in%1:5,isTRUE(l10n_info()[["UTF-8"]]))
raw<-load_raw();H<-raw$H;P<-raw$P;BS<-P$bases;EPS<-P$eps;EF<-P$events;CEN<-P$centre;KEYS<-P$keys
fr<-raw$fr;d<-fr$all;d$rid<-d$source_row;d$base<-H$base[match(d$source_row,H$source_row)]
# Same row identities and covariates imply the unchanged certified fold code
# below produces the exact same wallet and eight-week-block assignments.
old<-tp_frames(raw$H0,KEYS,EPS,CEN,EF,BS)$all
stopifnot(identical(d$source_row,old$source_row),identical(d$role,old$role),identical(d$t_num,old$t_num),identical(d$wallet_episode,old$wallet_episode))
# ---- the folds: fixed by the seed, independent of the fold being run
set.seed(T5_SEED)
if (SCHEME == "wallet") { w <- unique(d[, c("base", "role")]); w <- w[order(w$base), ]; w$fold <- NA_integer_; for (g in levels(w$role)) { k <- which(w$role == g); w$fold[k] <- sample(rep_len(1:5, length(k))) }; d$fold <- w$fold[match(d$base, w$base)]
} else { first <- tapply(d$t_num, as.character(d$wallet_episode), min); b <- paste(as.character(d$wallet_episode), (d$t_num - first[as.character(d$wallet_episode)]) %/% 8L); u <- sort(unique(b)); fu <- sample(rep_len(1:5, length(u))); d$fold <- fu[match(b, u)] }
write.csv(d[,c("rid","base","wallet_episode","t_num","role","fold")],file.path(OUT,"fold_assignments.csv"),row.names=FALSE)
tr <- d$fold != FOLD; te <- !tr; dtr <- d[tr, , drop = FALSE]
mk <- function(dd) { dd$wallet_episode <- droplevels(dd$wallet_episode); d1 <- dd[dd$value > 0, , drop = FALSE]; d1$wallet_episode <- droplevels(d1$wallet_episode); d1$z1 <- as.integer(d1$value == 1); di <- dd[dd$value > 0 & dd$value < 1, , drop = FALSE]; di$wallet_episode <- droplevels(di$wallet_episode); di$ly <- qlogis(di$value); list(all = dd, d1 = d1, di = di) }
frt <- mk(dtr); stamp(sprintf("%s fold %d: train %d weeks (%d I>0, %d interior), test %d weeks", SCHEME, FOLD, nrow(frt$all), nrow(frt$d1), nrow(frt$di), sum(te)))
# ---- the fits
fit_or_die <- function(f, lab) { if (is.null(f$fit)) stop("no acceptable fit for ", lab, ": ", paste(vapply(f$attempts, function(a) paste(c(a$message, a$error), collapse = ";"), ""), collapse = " | ")); f }
fits <- list(); for (tag in c("Z0", "Z1", "LN")) { t0 <- proc.time()[["elapsed"]]; f <- fit_or_die(tp_fit(tag, frt, BS, FALSE), tag); fits[[tag]] <- tp_snapshot(f$fit); fits[[tag]]$seconds <- proc.time()[["elapsed"]] - t0; fits[[tag]]$attempts <- names(f$attempts); rm(f); invisible(gc(verbose = FALSE)); stamp(sprintf("  %s done", tag)) }
t0 <- proc.time()[["elapsed"]]; f <- fit_or_die(ob_fit(frt$all, BS), "OB"); fits$OB <- ob_snapshot(f$fit); fits$OB$seconds <- proc.time()[["elapsed"]] - t0; fits$OB$attempts <- names(f$attempts); rm(f); invisible(gc(verbose = FALSE)); stamp("  OB done")
# ---- fixed-effect predictors on all weeks
X <- tp_design(d, FALSE); fx <- lapply(fits[c("Z0", "Z1", "LN", "OB")], function(s) as.numeric(X %*% s$cond))
sig <- exp(unname(fits$LN$disp)); psi <- fits$OB$psi; phi <- fits$OB$phi
G <- list(Z0 = t5_grid(fits$Z0$re_sd, 0.05), Z1 = t5_grid(fits$Z1$re_sd, 0.05), LN = t5_grid(fits$LN$re_sd, 0.02), OB = t5_grid(fits$OB$re_sd, 0.03))
# interpolated conditional curves
mt <- local({ eg <- seq(-120, 120, by = 0.02); v <- ln_mean(eg, rep(sig, length(eg))); approxfun(eg, v, rule = 2) })
obE <- local({ eg <- seq(-150, 150, by = 0.01); approxfun(eg, ob_mean(eg, psi, phi), rule = 2) }); obL <- local({ eg <- seq(-150, 150, by = 0.01); approxfun(eg, ob_lt(eg, psi, phi), rule = 2) })
v <- d$value; ep <- as.character(d$wallet_episode); per <- split(seq_len(nrow(d)), ep); lq <- qlogis(T5_Q)
nt <- sum(te); R <- data.frame(rid = d$rid[te], base = d$base[te], period = ep[te], role = as.character(d$role)[te], t_num = d$t_num[te], log_amount = d$log_amount[te], I = v[te], fold = FOLD, scheme = SCHEME, stringsAsFactors = FALSE)
for (k in c("E_tp", "lt_tp", "P0_tp", "P1_tp", "lpd_tp", "E_ob", "lt_ob", "P0_ob", "P1_ob", "lpd_ob", "E_tp_pi", "lt_tp_pi", "E_ob_pi", "lt_ob_pi")) R[[k]] <- NA_real_
te_pos <- rep(NA_integer_, nrow(d)); te_pos[te] <- seq_len(nt)
PER <- vector("list", length(per)); names(PER) <- names(per); tm <- c(Z0 = 0, Z1 = 0, LN = 0, OB = 0)
for (pn in names(per)) { i <- per[[pn]]; itr <- i[tr[i]]; ite <- i[te[i]]
  y0 <- as.integer(v == 0); nz <- function(ix) ix[v[ix] > 0]; int <- function(ix) ix[v[ix] > 0 & v[ix] < 1]; ly <- ifelse(v > 0 & v < 1, qlogis(pmin(pmax(v, 1e-300), 1 - 1e-16)), NA_real_)
  # Z0
  p0 <- t5_posterior(if (length(itr)) ll_bin(fx$Z0[itr], y0[itr], G$Z0$u) else NULL, G$Z0); tm[["Z0"]] <- tm[["Z0"]] + p0$marg
  p1 <- t5_posterior(if (length(nz(itr))) ll_bin(fx$Z1[nz(itr)], as.integer(v[nz(itr)] == 1), G$Z1$u) else NULL, G$Z1); tm[["Z1"]] <- tm[["Z1"]] + (if (length(nz(itr))) p1$marg else 0)
  pI <- t5_posterior(if (length(int(itr))) ll_gau(fx$LN[int(itr)], ly[int(itr)], G$LN$u, sig) else NULL, G$LN); tm[["LN"]] <- tm[["LN"]] + (if (length(int(itr))) pI$marg else 0)
  pO <- t5_posterior(if (length(itr)) ll_ob(fx$OB[itr], v[itr], G$OB$u, psi, phi) else NULL, G$OB); tm[["OB"]] <- tm[["OB"]] + p0$marg * 0 + (if (length(itr)) pO$marg else 0)
  if (!length(ite)) next
  pos <- te_pos[ite]
  # predictive means of each part on all held-out weeks
  pr0 <- as.numeric(plogis(outer(fx$Z0[ite], G$Z0$u, "+")) %*% p0$W); pr1 <- as.numeric(plogis(outer(fx$Z1[ite], G$Z1$u, "+")) %*% p1$W)
  MI <- outer(fx$LN[ite], G$LN$u, "+"); prm <- as.numeric(matrix(mt(MI), nrow(MI), ncol(MI)) %*% pI$W); prF <- as.numeric(pnorm((lq - MI) / sig) %*% pI$W)
  Pm <- (1 - pr0) * (1 - pr1); R$P0_tp[pos] <- pr0; R$P1_tp[pos] <- (1 - pr0) * pr1; R$E_tp[pos] <- (1 - pr0) * pr1 + Pm * prm; R$lt_tp[pos] <- pr0 + Pm * prF
  # plug-in at the posterior mode (u = the prior mode 0 for a period the part never saw)
  e0p <- fx$Z0[ite] + p0$mode; e1p <- fx$Z1[ite] + p1$mode; eIp <- fx$LN[ite] + pI$mode; rp <- tp_resp_mode(e0p, e1p, eIp, sig); R$E_tp_pi[pos] <- rp$E; R$lt_tp_pi[pos] <- rp$lt
  eOp <- fx$OB[ite] + pO$mode; R$E_ob_pi[pos] <- ob_mean(eOp, psi, phi); R$lt_ob_pi[pos] <- ob_lt(eOp, psi, phi)
  # three-part densities on the mixed measure: pointwise predictive, and period level (each part's own period effect, parts independent)
  ll0 <- ll_bin(fx$Z0[ite], y0[ite], G$Z0$u); lpd0 <- as.numeric(log(exp(ll0) %*% p0$W)); per0 <- lse(log(p0$W + 1e-320) + colSums(ll0))
  ix1 <- nz(ite); lpd1 <- rep(0, length(ite)); per1 <- 0; if (length(ix1)) { ll1 <- ll_bin(fx$Z1[ix1], as.integer(v[ix1] == 1), G$Z1$u); lpd1[match(ix1, ite)] <- as.numeric(log(exp(ll1) %*% p1$W)); per1 <- lse(log(p1$W + 1e-320) + colSums(ll1)) }
  ixI <- int(ite); lpdI <- rep(0, length(ite)); perI <- 0; jac <- 0; if (length(ixI)) { llI <- ll_gau(fx$LN[ixI], ly[ixI], G$LN$u, sig); lj <- -log(v[ixI] * (1 - v[ixI])); lpdI[match(ixI, ite)] <- as.numeric(log(exp(llI) %*% pI$W)) + lj; perI <- lse(log(pI$W + 1e-320) + colSums(llI)); jac <- sum(lj) }
  R$lpd_tp[pos] <- lpd0 + lpd1 + lpdI
  # ordered beta
  MO <- outer(fx$OB[ite], G$OB$u, "+"); R$E_ob[pos] <- as.numeric(matrix(obE(MO), nrow(MO), ncol(MO)) %*% pO$W); R$lt_ob[pos] <- as.numeric(matrix(obL(MO), nrow(MO), ncol(MO)) %*% pO$W)
  R$P0_ob[pos] <- as.numeric(plogis(MO - psi[1], lower.tail = FALSE) %*% pO$W); R$P1_ob[pos] <- as.numeric(plogis(MO - psi[2]) %*% pO$W)
  llO <- ll_ob(fx$OB[ite], v[ite], G$OB$u, psi, phi); R$lpd_ob[pos] <- as.numeric(log(exp(llO) %*% pO$W)); perO <- lse(log(pO$W + 1e-320) + colSums(llO))
  PER[[pn]] <- data.frame(period = pn, base = d$base[ite[1]], role = as.character(d$role[ite[1]]), n_te = length(ite), n_tr = length(itr), lpd_tp = per0 + per1 + perI + jac, lpd_ob = perO, stringsAsFactors = FALSE)
}
PERD <- do.call(rbind, PER[!vapply(PER, is.null, TRUE)])
stopifnot(all(is.finite(R$E_tp)), all(is.finite(R$E_ob)), all(is.finite(R$lpd_tp)), all(is.finite(R$lpd_ob)), all(is.finite(PERD$lpd_tp)), all(is.finite(PERD$lpd_ob)))
# the grid's marginal log-likelihood of the training weeks against the fit's Laplace value: a check that the quadrature and the likelihood are the fit's
diag <- data.frame(part = c("Z0", "Z1", "LN", "OB"), grid = tm[c("Z0", "Z1", "LN", "OB")], laplace = vapply(c("Z0", "Z1", "LN", "OB"), function(k) fits[[k]]$logLik, 0), seconds = vapply(c("Z0", "Z1", "LN", "OB"), function(k) fits[[k]]$seconds, 0), max_grad = vapply(c("Z0", "Z1", "LN", "OB"), function(k) fits[[k]]$health$max_grad, 0), re_sd = vapply(c("Z0", "Z1", "LN", "OB"), function(k) fits[[k]]$re_sd, 0), row.names = NULL)
print(diag, digits = 8)
res <- list(scheme = SCHEME, fold = FOLD, rows = R, periods = PERD, diag = diag, fits = lapply(fits, function(s) s[c("cond", "disp", "re_sd", "logLik", "df", "attempts", "seconds", "health", intersect(c("psi", "phi"), names(s)))]), n_train = nrow(frt$all), n_test = nt, script_md5 = vapply(c(file.path(HERE,"cv_worker.R"),file.path(HERE,"checks_common.R"),file.path(LIB,c("t05_lib.R","tp_lib.R"))),file_md5,""), input_md5 = vapply(c(RAW_PANEL,raw$metadata_path),file_md5,""))
f <- file.path(OUT, sprintf("cv_%s_%d.rds", SCHEME, FOLD)); tmp <- paste0(f, ".tmp"); saveRDS(res, tmp); stopifnot(file.rename(tmp, f)); write_provenance(OUT,c(metadata=raw$metadata_path,worker=file.path(HERE,"cv_worker.R"),common=file.path(HERE,"checks_common.R")));cat("CV_FOLD_COMPLETE\n")
