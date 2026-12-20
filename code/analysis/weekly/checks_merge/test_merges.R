# Local deterministic tests; no models are fitted and no remote files are read.
HERE <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]), winslash = "/"))
source(file.path(HERE, "merge_lib.R")); source(file.path(HERE, "production_lib.R")); source(file.path(HERE, "source_lib.R"))
ROOT <- normalizePath(file.path(HERE, "../../.."), winslash = "/")
for (p in list.files(HERE, pattern = "\\.R$", full.names = TRUE)) parse(p)
bad <- function(expr, label) { z <- tryCatch({ force(expr); NULL }, error = identity); if (!inherits(z, "error")) stop("Expected rejection: ", label) }
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
# Unequal weekly counts ensure a mean over wallets cannot accidentally pass as a mean over weeks.
nw <- rep(3:5, 10); wallet <- rep(sprintf("wallet%02d", 1:30), nw)
d <- data.frame(source_row = seq_along(wallet), base = wallet, wallet_episode = factor(paste0(wallet, "_ep1")),
  t_num = unlist(lapply(nw, function(n) seq(1L, by = 8L, length.out = n))), role = factor(rep(rep(c("Unidentified", "Bridge"), each = 15), nw), levels = c("Unidentified", "Bridge")))
d$value <- rep(c(0, .04, .2, .85, 1), length.out = nrow(d)); d$log_amount <- log(2 + d$source_row^2)
sh <- c(worker = "abc", common = "def"); ih <- c(panel = "raw", metadata = "meta")
healthy <- list(cond = c(intercept = .1), re_sd = .2, logLik = 3, health = list(pdHess = TRUE, conv = 0L, max_grad = .01))
fixtures <- list(); assignments <- list()
for (sch in c("wallet", "block")) for (f in 1:5) {
  ass <- cm_expected_folds(d, sch); assignments[[sch]] <- ass; ix <- which(ass$fold == f)
  rr <- data.frame(rid = d$source_row[ix], base = d$base[ix], period = as.character(d$wallet_episode[ix]), role = as.character(d$role[ix]),
    t_num = d$t_num[ix], log_amount = d$log_amount[ix], I = d$value[ix], fold = f, scheme = sch)
  rr$E_tp <- .1 + .6 * (rr$rid %% 13) / 13; rr$E_ob <- .15 + .6 * (rr$rid %% 11) / 11
  rr$lt_tp <- .4 + .35 * (rr$rid %% 7) / 7; rr$lt_ob <- .3 + .35 * (rr$rid %% 9) / 9
  rr$E_tp_pi <- rr$E_tp + .01; rr$E_ob_pi <- rr$E_ob - .01; rr$lt_tp_pi <- rr$lt_tp + .01; rr$lt_ob_pi <- rr$lt_ob - .01
  rr$P0_tp <- rr$P0_ob <- .1; rr$P1_tp <- rr$P1_ob <- .15; rr$lpd_tp <- .01 * rr$rid; rr$lpd_ob <- .008 * rr$rid
  pp <- do.call(rbind, lapply(unique(rr$period), function(ep) {
    q <- rr[rr$period == ep, ]; data.frame(period = ep, base = q$base[1], role = q$role[1], n_te = nrow(q), n_tr = sum(ass$wallet_episode == ep & ass$fold != f),
      lpd_tp = sum(q$lpd_tp) + .1, lpd_ob = sum(q$lpd_ob) - .1)
  }))
  dg <- data.frame(part = c("Z0", "Z1", "LN", "OB"), grid = 3, laplace = 3, seconds = 1, max_grad = .01, re_sd = .2)
  x <- list(scheme = sch, fold = as.integer(f), rows = rr, periods = pp, diag = dg, fits = setNames(rep(list(healthy), 4), dg$part),
    n_train = nrow(d) - length(ix), n_test = length(ix), script_md5 = sh, input_md5 = ih)
  cm_validate_cv(x, ass, ass, d, sch, f, sh, ih); fixtures[[length(fixtures) + 1L]] <- x
}
x <- fixtures[[1]]; ass <- assignments$wallet
z <- x; z$rows$rid[2] <- z$rows$rid[1]; bad(cm_validate_cv(z, ass, ass, d, "wallet", 1L, sh, ih), "duplicate held-out week")
z <- x; z$rows$I[1] <- .1234; bad(cm_validate_cv(z, ass, ass, d, "wallet", 1L, sh, ih), "recoded CV response")
z <- x; z$periods$n_tr[1] <- 1L; bad(cm_validate_cv(z, ass, ass, d, "wallet", 1L, sh, ih), "incorrect training conditioning")
z <- x; z$diag$grid[3] <- 4; bad(cm_validate_cv(z, ass, ass, d, "wallet", 1L, sh, ih), "failed quadrature")
z <- x; z$script_md5[1] <- "changed"; bad(cm_validate_cv(z, ass, ass, d, "wallet", 1L, sh, ih), "stale worker")
rows <- do.call(rbind, lapply(fixtures, `[[`, "rows")); periods <- do.call(rbind, lapply(fixtures, function(v) cbind(scheme = v$scheme, fold = v$fold, v$periods)))
actual <- cm_score_cv(rows, periods)
# Execute the archived ORIGINAL scoring loop, independently of the new implementation.
oldfile <- file.path(ROOT, "code/reviewer_tasks_20261106/tc_corrected/t05/t05_merge.R")
expr <- parse(oldfile)
loop <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("for")) && identical(e[[2]], as.name("sch")) && grepl("draws <- replicate", paste(deparse(e), collapse = "\n"), fixed = TRUE), as.list(expr))
stopifnot(length(loop) == 1L)
env <- new.env(parent = .GlobalEnv); env$rowsAll <- rows; env$rowsAll$dec <- 1L; env$rowsAll$year <- 2020L; env$rowsAll$event <- NA_character_
env$perAll <- periods; env$SC <- list(); env$CC <- list(); env$BB <- 2000L; env$T5_Q <- .1; env$R <- NULL; env$q95 <- cm_q95
env$gate <- function(R, label, ok, ...) cm_assert(ok, label)
saved_n <- Sys.getenv("TC_N_ACTIVE", unset = NA_character_); Sys.setenv(TC_N_ACTIVE = nrow(d))
set.seed(20261106L); eval(loop[[1]], env)
if (is.na(saved_n)) Sys.unsetenv("TC_N_ACTIVE") else Sys.setenv(TC_N_ACTIVE = saved_n)
reference <- do.call(rbind, env$SC)
stopifnot(identical(actual$scores[names(reference)], reference), nrow(actual$folds) == 10L, nrow(actual$draws) == 2000L)
cat("CV scores and percentile limits exactly reproduce the original 2000-draw scoring loop.\n")
# OB fixtures exercise the full retained 500 IDs, reference subtraction and 10-contrast family.
for (f in c("tp_lib.R", "t05_lib.R")) source(file.path(HERE, "../baseline/vendor", f))
ids <- TP_IDS; stopifnot(length(ids) == 500L)
groups <- T5_GROUPS
point <- data.frame(category = groups)
for (q in CM_STD) point[[q]] <- .25 + .03 * seq_along(groups) + .005 * match(q, CM_STD)
pc <- c(mean_I = .3, balanced = .7, offsetting = .1, one_sided = .09); obs <- pc + .002
set.seed(667L)
rr <- lapply(seq_along(ids), function(j) {
  st <- point; for (q in CM_STD) st[[q]] <- st[[q]] + rnorm(length(groups), 0, .006)
  h <- healthy; h$psi <- c(-1, 1); h$phi <- 2
  list(rep_id = ids[j], seed = 20260915L + ids[j], ok = TRUE, script_md5 = sh, input_md5 = "raw", source_rows_md5 = "source", n_active = 120L,
       ob = h, eta_gap = 0, std_ob = st, conditional = pc + rnorm(4, 0, .002))
})
for (j in seq_along(rr)) cm_validate_ob(rr[[j]], ids[j], sh, "raw", "source", 120L, groups)
bad(cm_validate_ob(rr[[1]], ids[2], sh, "raw", "source", 120L, groups), "wrong draw ID")
z <- rr[[1]]; z$ok <- FALSE; bad(cm_validate_ob(z, ids[1], sh, "raw", "source", 120L, groups), "failed draw")
z <- rr[[1]]; z$source_rows_md5 <- "wrong"; bad(cm_validate_ob(z, ids[1], sh, "raw", "source", 120L, groups), "source changed")
od <- matrix(rep(obs, each = 500L), 500L, dimnames = list(NULL, CM_COND))
ans <- cm_ob_summary(point, rr, pc, obs, od, tp_sup_t)
bad(cm_ob_summary(point, rr[-1], pc, obs, od[-1, ], tp_sup_t), "missing OB draw")
cmp <- setdiff(groups, "Unidentified")
M <- do.call(rbind, lapply(c("E_marg", "lt_marg"), function(q) vapply(rr, function(x) x$std_ob[[q]][match(cmp, groups)] - x$std_ob[[q]][1], numeric(5))))
h <- unlist(lapply(c("E_marg", "lt_marg"), function(q) point[[q]][match(cmp, groups)] - point[[q]][1]))
sdv <- apply(M, 1, sd); critical <- unname(quantile(apply(abs(M - h) / sdv, 2, max), .95, type = 7))
z <- ans$contrasts[ans$contrasts$quantity %in% c("E_marg", "lt_marg"), ]
stopifnot(max(abs(z$supt_lo - (h - critical * sdv))) < 1e-14, max(abs(z$supt_hi - (h + critical * sdv))) < 1e-14,
          nrow(ans$absolute) == 48L, nrow(ans$contrasts) == 40L, nrow(ans$calibration) == 4L)
cat("OB 500-draw summary reproduces independently calculated 10-contrast sup-t limits; incomplete/stale draws fail.\n")
# Real archived sources: production reference CSV pins and refined OB snapshot shape.
for (n in c("t05_cv_scores.csv", "t05_category_contrasts_std.csv", "t05_calibration_cells.csv")) stopifnot(nrow(cm_read_reference(HERE, n)) > 0)
# Match the frozen family writer's actual schema; metadata is independently
# pinned by cm_load and compared fieldwise to the point RDS, not listed here.
hashes <- c(panel = CM_RAW_HASH, canonical = "236ea13b4c61f2e79a12fbdc7f5b6a11",
  rt_lib.R = "a1fce200c1ba68e9237fb43dae7c5e86", certified_point = "52a59e8a3630e8062b9bc748e5639872", certified_ob = "11bd7258add8a05722df26a6fdb54aed",
  worker = CM_CHECK_PINS[["family_points.R"]], common = CM_CHECK_PINS[["checks_common.R"]])
prov <- data.frame(name = names(hashes), path = paste0("/example/", names(hashes)), md5 = unname(hashes))
stopifnot(!"metadata" %in% prov$name); cm_family_provenance(prov)
bad(cm_family_provenance(prov[prov$name != "common", ]), "missing family common source")
z <- prov; z$md5[z$name == "certified_ob"] <- "stale"; bad(cm_family_provenance(z), "wrong refined OB source")
rp <- file.path(ROOT, "code/table3_model_checks_20261112/refine_ob_noepsilon_v1/results/noepsilon_ob-14060709/refinement.rds")
Q <- readRDS(rp); cm_health(Q$refinements[[Q$best]], "archived refined OB")
cat("Archived references and refined OB snapshot pass their expected schema.\n")
# Read the real frozen panel only: original and raw response retain exactly the same folds.
for (f in c("rt_lib.R", "hier_lib.R", "hier_fit_lib.R", "hier_boot_lib.R", "event_windows.R", "tp_lib.R", "t05_lib.R")) source(file.path(HERE, "../baseline/vendor", f))
H <- readRDS(file.path(HERE, "../inputs/original_hier_panel.rds")); P <- readRDS(file.path(HERE, "../inputs/original_point_LN.rds"))
H$source_row <- seq_len(nrow(H)); old_d <- tp_frames(H, P$keys, P$eps, P$centre, P$events, P$bases)$all
H$M_S <- H$M_S_raw; raw_d <- tp_frames(H, P$keys, P$eps, P$centre, P$events, P$bases)$all
old_d$base <- H$base[match(old_d$source_row, H$source_row)]; raw_d$base <- old_d$base
for (scheme in c("wallet", "block")) stopifnot(identical(cm_expected_folds(old_d, scheme), cm_expected_folds(raw_d, scheme)))
v <- raw_d$value[raw_d$value > 0 & raw_d$value < 1]
stopifnot(identical(v, pmin(pmax(v, 1e-300), 1 - 1e-16)))
cat("Real raw panel preserves all 49,617 fold identities; the CV logit bounds change no interior values.\n")
obpt <- ob_std(raw_d, Q$refinements[[Q$best]], ob_marg(Q$refinements[[Q$best]]))
fine <- Q$comparison[Q$comparison$method == Q$best, ]
gap <- max(abs(obpt$lt_marg - fine$refined_pct[match(obpt$category, fine$category)] / 100))
stopifnot(is.finite(gap), gap < 1e-5)
cat("Original OB standardization grid versus refined real point max difference:", gap, "\n")
# CSV import must preserve hexadecimal Ethereum addresses, not convert them to doubles.
tmp <- tempfile("checks-merge-fixture-"); dir.create(tmp)
hex <- data.frame(base = c("0x0000000000000000000000000000000000000123", "0x1234567890123456789012345678901234567890"), rid = 1:2)
write.csv(hex, file.path(tmp, "addresses.csv"), row.names = FALSE)
stopifnot(identical(cm_read_csv(file.path(tmp, "addresses.csv"))$base, hex$base))
# End-to-end portable OB remerge from compact CSVs (fixture only, no real result).
input <- file.path(tmp, "compact"); dir.create(input)
write.csv(point, file.path(input, "ob_standardized_point.csv"), row.names = FALSE)
write.csv(do.call(rbind, lapply(seq_along(rr), function(j) cbind(rep_id = ids[j], seed = 20260915L + ids[j], rr[[j]]$std_ob))), file.path(input, "ob_standardized_draws.csv"), row.names = FALSE)
write.csv(data.frame(rep_id = ids, seed = 20260915L + ids, do.call(rbind, lapply(rr, `[[`, "conditional"))), file.path(input, "ob_conditional_draws.csv"), row.names = FALSE)
write.csv(ans$calibration, file.path(input, "ob_conditional_calibration.csv"), row.names = FALSE)
write.csv(data.frame(rep_id = ids, seed = 20260915L + ids, od), file.path(input, "source_draw_manifest.csv"), row.names = FALSE)
write.csv(ans$contrasts, file.path(input, "ob_category_contrasts.csv"), row.names = FALSE)
writeLines("OB_MERGE_COMPLETE", file.path(input, "COMPLETE"))
cm_compact_manifest(input, c("ob_standardized_point.csv", "ob_standardized_draws.csv", "ob_conditional_draws.csv", "ob_conditional_calibration.csv", "source_draw_manifest.csv", "ob_category_contrasts.csv", "COMPLETE"), "ob")
Sys.setenv(NOEPS_COMPACT_MANIFEST_MD5 = unname(tools::md5sum(file.path(input, "compact_manifest.csv"))))
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
res <- system2(rscript, c(shQuote(file.path(HERE, "remerge_compact.R")), shQuote(input), shQuote(file.path(tmp, "remerged"))), stdout = TRUE, stderr = TRUE)
if (!is.null(attr(res, "status"))) stop(paste(res, collapse = "\n"))
stopifnot(file.exists(file.path(tmp, "remerged", "COMPLETE")))
cat("Compact OB remerge CLI and hexadecimal-address CSV import pass.\nMERGE_TESTS_OK; no fits performed\n")
