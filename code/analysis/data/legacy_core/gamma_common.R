#!/usr/bin/env Rscript
# ============================================================
# gamma_common.R  --  shared library for the condRE-Gamma pipeline
#
# SOURCED by every gamma phase script (gamma_01_data.R .. gamma_05_diagnostics.R);
# it is NOT a phase itself and writes nothing. It holds the configuration, the
# family choice, the paths, the figure "TINKER HERE" knobs, and every helper
# function, so the phase scripts stay short.
#
# The phases, all run in order by job_gamma.sh:
#   gamma_01_data.R         load or build joint_model_data.rds
#   gamma_02_fit.R          fit the model (+ conditional RE), write Sigma + point estimates
#   gamma_03_bootstrap.R    parametric bootstrap -> simultaneous-CI tables + raw rds
#   gamma_04_plots.R        draw every figure from the saved CSVs (the editable piece)
#   gamma_05_diagnostics.R  DHARMa GOF + positives-only family check + residual/zero panels
#
# The gamma_ and lognormal_ sets share this folder; only the family config
# block below differs between gamma_common.R and lognormal_common.R.
# ============================================================

suppressMessages({
  library(readr)
  library(tibble)
  library(dplyr)
  library(tidyr)
  library(splines)
  library(ggplot2)
  library(glmmTMB)
  library(parallel)
})

`%||%` <- function(a, b) if (is.null(a)) b else a
flag   <- function(name, default = FALSE) {
  v <- Sys.getenv(name)
  if (!nzchar(v)) return(default)
  v %in% c("1", "TRUE", "true", "yes", "Y")
}

# ============================================================
# >>>>>>>>>>>>>>>>  TINKER HERE: configuration + knobs  <<<<<<<<<<<<<<<<
# ============================================================

# ---- family for THIS pipeline (the only block that differs from the
#      lognormal twin). exp(disp_eta) = Gamma shape nu per response. ----
FAMILY        <- ziGamma(link = "log")
FAMILY_TAG    <- "gamma"
DISP_PREFIX   <- "nu"            # parameter name stem for the dispersion scalar
DISP_GROUP    <- "gamma_shape"   # group label in the CSVs
DISP_DESC     <- "Gamma shape nu (exp of the per-response dispersion predictor)"

# ---- model degrees of freedom (unchanged from the original refit) ----
cond_df   <- 10L                 # calendar spline df in the conditional mean
zi_df     <- 10L                 # calendar spline df in the zero-inflation gate
tenure_df <- 6L                  # tenure spline df in the conditional mean

# ---- bootstrap ----
B_boot    <- as.integer(Sys.getenv("BOOT_B", "500"))
alpha     <- 0.05
boot_seed <- 20260512L

# ---- run toggles (env-overridable) -- let a re-run of any phase skip the
#      heavy work when its artifact already exists ----
RUN_DIAGNOSTICS <- flag("RUN_DIAGNOSTICS", default = TRUE)
FORCE_REFIT     <- flag("REFIT")
FORCE_REBOOT    <- flag("REBOOT")
FORCE_REDIAG    <- flag("REDIAG")

# ---- figure appearance ----
col_f        <- "steelblue"      # conditional-mean calendar curve colour
col_g        <- "firebrick"      # zero-inflation calendar curve colour
col_tilde    <- "darkgreen"      # tenure curve colour
ribbon_per   <- 0.35             # opacity of the (inner) per-response band
ribbon_joint <- 0.18             # opacity of the (outer) joint band
line_width   <- 0.8
base_size    <- 11               # ggplot theme base font size
fig_w        <- 10; fig_h <- 7; dpi <- 200
free_y       <- TRUE             # TRUE: per-facet y-axes; FALSE: shared y
x_breaks     <- as.Date(c("2020-01-01", "2022-01-01", "2024-01-01"))

resp_levels  <- c("eth_bought", "eth_sold", "sc_bought", "sc_sold")
resp_labels  <- c(eth_bought = "Ether Purchase",      eth_sold = "Ether Sale",
                  sc_bought  = "Stablecoin Purchase", sc_sold  = "Stablecoin Sale")
# ============================================================

facet_scales <- if (free_y) "free_y" else "fixed"
RESP_LEVELS  <- resp_levels
responses    <- resp_levels      # canonical order; phases with data may re-derive

# ---- paths ----------------------------------------------------------------
out_dir <- Sys.getenv("OUT_DIR")
if (!nzchar(out_dir)) stop("OUT_DIR environment variable is not set")
boot_dir  <- file.path(out_dir, "bootstrap")
diag_dir  <- file.path(out_dir, "diagnostics")
asset_dir <- file.path(out_dir, "assets")
# lapply, not a for loop. A top-level `for (d in ...)` leaves `d` bound to the
# last directory path in the GLOBAL environment, so any script that defines its
# own `d` and THEN sources this file has it silently replaced by a character
# string. Found 2026-08-19 building the E1 probe harness; the phase scripts all
# source this first so nothing shipped was affected, but `d` is a very common
# name for a data frame here and the trap was live.
invisible(lapply(c(out_dir, boot_dir, diag_dir, asset_dir),
                 dir.create, recursive = TRUE, showWarnings = FALSE))

bundle_path <- file.path(out_dir, "simple_joint_bundle.rds")
data_path   <- file.path(out_dir, "joint_model_data.rds")
raw_path    <- file.path(boot_dir, "simple_joint_bootstrap_raw.rds")

# ---- PANEL PROVENANCE (added 2026-08-28) -----------------------------------
# Every arm reads its OWN out_dir/joint_model_data.rds, and until now no arm
# recorded WHICH panel that was. The one field the build reports do print --
# "482232 rows | 1142 episodes" -- is IDENTICAL between the pre-adoption build
# and the WETH-wrap adopted panel, because the wrap arm moves y values rather
# than removing rows. So the only number every arm carried was precisely the
# one that cannot tell the two apart, and "these arms remain the pre-adoption
# build" was an architectural claim rather than a checkable one. Settling it
# took a zero-rate column that one arm happened to emit.
#
# md5, never mtime, never a row count. Cheap: a hash of the file, no read.
# Set EXPECT_PANEL_MD5 to have the run assert rather than merely record. It
# WARNS rather than stops: an arm deliberately fit on another panel is a
# legitimate arm, and this is provenance, not a gate.
stamp_panel_provenance <- function(path = data_path,
                                   dest = file.path(out_dir, "panel_provenance.txt")) {
  if (!file.exists(path)) return(invisible(NA_character_))
  md5  <- unname(tools::md5sum(path))
  want <- Sys.getenv("EXPECT_PANEL_MD5", unset = NA_character_)
  line <- sprintf("%s | panel %s | md5 %s | %.1f MB",
                  format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                  normalizePath(path, winslash = "/", mustWork = FALSE),
                  md5, file.size(path) / 1048576)
  if (!is.na(want) && nzchar(want)) {
    ok <- identical(md5, want)
    line <- paste0(line, sprintf(" | EXPECT %s -> %s", want,
                                 if (ok) "MATCH" else "** MISMATCH **"))
    if (!ok) warning(sprintf(paste0("panel md5 %s does not match EXPECT_PANEL_MD5 %s -- ",
      "this arm is not fit on the panel you think it is."), md5, want), call. = FALSE)
  }
  cat(line, "\n", sep = "")
  # ALSO stamp the arm's OWN output directory, 2026-09-01. The v16 run showed
  # the gap: per_group / cohort / event arms take OUT_DIR = the SOURCE fit and
  # write results to GROUP_OUT, so nine separate arms all stamped into
  # exclusion_wrap/panel_provenance.txt and none into their own directories.
  # The evidence was there -- nine MATCH lines -- but audit_arm_panels.R could
  # not attribute it per arm and reported those arms as NO EVIDENCE. Provenance
  # that cannot be attributed to the thing it describes is only half a record.
  dests <- dest
  for (v in c("GROUP_OUT", "COHORT_OUT", "EVENT_OUT", "EXCL_OUT", "USD_OUT",
              "CLUST_OUT", "TAIL_OUT")) {
    d <- Sys.getenv(v, unset = NA_character_)
    if (!is.na(d) && nzchar(d) && dir.exists(d))
      dests <- c(dests, file.path(d, "panel_provenance.txt"))
  }
  for (p in unique(dests))
    try(cat(line, "\n", sep = "", file = p, append = TRUE), silent = TRUE)
  invisible(md5)
}
# Fires on source, so whichever phase script actually reads the panel records
# what it read. gamma_01_data.R BUILDS the panel and so stamps nothing on its
# own run -- correct, because the question is what the FIT consumed.
invisible(stamp_panel_provenance())
simres_path <- file.path(diag_dir, "simple_joint_dharma_residuals.rds")

slurm_cpus <- suppressWarnings(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK")))
n_cores <- if (.Platform$OS.type == "windows") {
  1L
} else if (!is.na(slurm_cpus) && slurm_cpus > 0L) {
  slurm_cpus
} else {
  max(1L, parallel::detectCores() - 1L)
}

ctrl <- glmmTMBControl(optCtrl = list(iter.max = 2e3, eval.max = 2e3))

# ============================================================
# Formulas  (the conditional RE is the new term). Defined here so 02_fit
# uses them to fit and 03_bootstrap has them in scope for clusterExport.
# ============================================================
cond_formula <- as.formula(sprintf(paste(
  "y ~ response",
  "+ response:ns(t_num, df = %d)",
  "+ response:ns(weeks_since_start, df = %d)",
  "+ response:ETHPRICE",
  "+ response:T6MFF",
  "+ (0 + response | wallet)"),          # <-- NEW conditional-mean random intercept
  cond_df, tenure_df))

zi_formula <- as.formula(sprintf(paste(
  "~ response",
  "+ response:ns(t_num, df = %d)",
  "+ response:ETHPRICE",
  "+ response:T6MFF",
  "+ (0 + response | wallet)"),          # joint zi RE (Sigma_gamma), as before
  zi_df))

disp_formula <- ~ response

# ============================================================
# Parameter extractor (pulls every reported scalar out of a fitted
# simple-joint glmmTMB object as one flat named numeric vector). Looks
# everything up by coefficient NAME (NA if absent) so it is robust to the
# model.matrix expansion. Returns BOTH the conditional-mean RE covariance
# (Sigma_b, VarCorr$cond$wallet) and the zero-inflation one (Sigma_gamma,
# VarCorr$zi$wallet).
# ============================================================
.coef_get <- function(coefs, nm)
  if (!is.null(coefs) && nm %in% names(coefs)) as.numeric(coefs[[nm]]) else NA_real_

.per_response_offset <- function(coefs, resp = RESP_LEVELS) {
  b0 <- .coef_get(coefs, "(Intercept)")
  vapply(resp, function(r)
    if (identical(r, resp[1])) b0 else b0 + .coef_get(coefs, paste0("response", r)),
    numeric(1))
}
.per_response_slope <- function(coefs, var, resp = RESP_LEVELS)
  vapply(resp, function(r) .coef_get(coefs, paste0("response", r, ":", var)), numeric(1))

.sigma_pieces <- function(vc, resp = RESP_LEVELS) {
  if (is.null(vc)) {
    return(list(sds = setNames(rep(NA_real_, length(resp)), resp),
                cor_vals = rep(NA_real_, 6L)))
  }
  cov_mat <- as.matrix(vc)
  cor_mat <- attr(vc, "correlation")
  if (is.null(cor_mat)) cor_mat <- stats::cov2cor(cov_mat)
  rn <- rownames(cov_mat)
  if (!is.null(rn) && all(resp %in% rn)) {
    cov_mat <- cov_mat[resp, resp, drop = FALSE]
    cor_mat <- cor_mat[resp, resp, drop = FALSE]
  }
  pairs <- list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4))
  list(sds      = sqrt(diag(cov_mat)),
       cor_vals = vapply(pairs, function(p) cor_mat[p[1], p[2]], numeric(1)))
}

extract_params <- function(m, resp = RESP_LEVELS, disp_prefix = DISP_PREFIX) {
  fe <- glmmTMB::fixef(m); cond <- fe$cond; zi <- fe$zi; disp <- fe$disp

  c_k <- .per_response_offset(cond, resp)   # cond log-mean intercepts
  d_k <- .per_response_offset(zi,   resp)   # zi logit intercepts

  zeta_eth  <- .per_response_slope(cond, "ETHPRICE", resp)
  zeta_t6   <- .per_response_slope(cond, "T6MFF",    resp)
  kappa_eth <- .per_response_slope(zi,   "ETHPRICE", resp)
  kappa_t6  <- .per_response_slope(zi,   "T6MFF",    resp)

  disp_eta <- .per_response_offset(disp, resp)
  disp_val <- exp(disp_eta)                 # Gamma: shape nu ; lognormal: log-scale SD

  vc <- glmmTMB::VarCorr(m)
  zi_s   <- .sigma_pieces(vc$zi$wallet,   resp)   # Sigma_gamma (headline)
  cond_s <- .sigma_pieces(vc$cond$wallet, resp)   # Sigma_b (new conditional RE)

  pair_name <- function(tag) vapply(list(c(1,2),c(1,3),c(1,4),c(2,3),c(2,4),c(3,4)),
    function(p) sprintf("cor_%s_%s__%s", tag, resp[p[1]], resp[p[2]]), character(1))

  c(
    setNames(zi_s$sds,        paste0("sd_zi_",   resp)),
    setNames(zi_s$cor_vals,   pair_name("zi")),
    setNames(cond_s$sds,      paste0("sd_cond_", resp)),
    setNames(cond_s$cor_vals, pair_name("cond")),
    setNames(zeta_eth,   paste0("zeta_ETHPRICE_", resp)),
    setNames(zeta_t6,    paste0("zeta_T6MFF_",    resp)),
    setNames(kappa_eth,  paste0("kappa_ETHPRICE_", resp)),
    setNames(kappa_t6,   paste0("kappa_T6MFF_",    resp)),
    setNames(disp_val,   paste0(disp_prefix, "_", resp)),
    setNames(c_k,        paste0("c_", resp)),
    setNames(d_k,        paste0("d_", resp)),
    setNames(disp_eta,   paste0("logdisp_", resp))
  )
}

param_group <- function(nm) dplyr::case_when(
  grepl("^sd_zi_", nm)          ~ "sigma_zi_sd",
  grepl("^cor_zi_", nm)         ~ "sigma_zi_cor",
  grepl("^sd_cond_", nm)        ~ "sigma_cond_sd",
  grepl("^cor_cond_", nm)       ~ "sigma_cond_cor",
  grepl("^zeta_ETHPRICE_", nm)  ~ "zeta_ETHPRICE",
  grepl("^zeta_T6MFF_", nm)     ~ "zeta_T6MFF",
  grepl("^kappa_ETHPRICE_", nm) ~ "kappa_ETHPRICE",
  grepl("^kappa_T6MFF_", nm)    ~ "kappa_T6MFF",
  grepl("^nu_", nm)             ~ "gamma_shape",
  grepl("^sigma_", nm)          ~ "lognormal_sigma",
  grepl("^c_", nm)              ~ "intercept_cond",
  grepl("^d_", nm)              ~ "intercept_zi",
  grepl("^logdisp_", nm)        ~ "raw_logdisp",
  TRUE                          ~ "other"
)

# ---- Sigma writer: write the 4x4 cov + cor of a VarCorr block to CSV and
#      return the correlation matrix (NULL if the block is absent). ----
sigma_block <- function(vcb, stem) {
  if (is.null(vcb)) { cat(sprintf("  (no %s RE block found)\n", stem)); return(invisible(NULL)) }
  cov_mat <- as.matrix(vcb)
  cor_mat <- attr(vcb, "correlation"); if (is.null(cor_mat)) cor_mat <- cov2cor(cov_mat)
  rn <- rownames(cov_mat)
  if (!is.null(rn) && all(responses %in% rn)) {
    cov_mat <- cov_mat[responses, responses, drop = FALSE]
    cor_mat <- cor_mat[responses, responses, drop = FALSE]
  } else {
    dimnames(cov_mat) <- list(responses, responses)
    dimnames(cor_mat) <- list(responses, responses)
  }
  sfx <- if (stem == "zi") "" else paste0(stem, "_")
  write.csv(round(cov_mat, 5), file.path(out_dir, sprintf("simple_joint_sigma_%scov.csv", sfx)))
  write.csv(round(cor_mat, 5), file.path(out_dir, sprintf("simple_joint_sigma_%scor.csv", sfx)))
  cat(sprintf("\n=== Sigma (%s) correlation ===\n", stem)); print(round(cor_mat, 4))
  cor_mat
}

# ============================================================
# Prediction grids + population-spline extractor (re.form = ~0) and the
# simultaneous critical-value helper. Used by 03_bootstrap.
# ============================================================
build_grids <- function(model_data) {
  week_seq    <- seq(min(model_data$week), max(model_data$week), by = "week")
  t0_week     <- min(model_data$week) -
                 model_data$t_num[model_data$week == min(model_data$week)][1] * 7
  mean_tenure <- mean(model_data$weeks_since_start)
  mean_t_num  <- mean(model_data$t_num)
  max_tenure  <- max(model_data$weeks_since_start)

  cal <- expand.grid(week = week_seq,
                     response = factor(responses, levels = responses),
                     KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE) %>%
    as_tibble() %>%
    mutate(t_num = as.numeric(difftime(week, t0_week, units = "weeks")),
           ETHPRICE = 0, T6MFF = 0, weeks_since_start = mean_tenure,
           wallet = model_data$wallet[1]) %>%
    arrange(response, week)

  tenure_seq <- seq(0, max_tenure, length.out = 200)
  ten <- expand.grid(weeks_since_start = tenure_seq,
                     response = factor(responses, levels = responses),
                     KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE) %>%
    as_tibble() %>%
    mutate(t_num = mean_t_num, ETHPRICE = 0, T6MFF = 0,
           wallet = model_data$wallet[1]) %>%
    arrange(response, weeks_since_start)

  list(cal = cal, ten = ten)
}

spline_curves <- function(m, grids) {
  eta_cond_cal <- predict(m, newdata = grids$cal, type = "link",  re.form = ~0)
  eta_zi_cal   <- predict(m, newdata = grids$cal, type = "zlink", re.form = ~0)
  cal_df <- grids$cal %>%
    mutate(eta_cond = eta_cond_cal, eta_zi = eta_zi_cal) %>%
    group_by(response) %>%
    mutate(f = eta_cond - first(eta_cond), g = eta_zi - first(eta_zi)) %>% ungroup()
  eta_cond_ten <- predict(m, newdata = grids$ten, type = "link", re.form = ~0)
  ten_df <- grids$ten %>%
    mutate(eta_cond = eta_cond_ten) %>%
    group_by(response) %>%
    mutate(tilde_f = eta_cond - first(eta_cond)) %>% ungroup()
  list(f = cal_df$f, g = cal_df$g, tilde_f = ten_df$tilde_f,
       cal_response = cal_df$response, cal_week = cal_df$week,
       ten_response = ten_df$response, ten_tenure = ten_df$weeks_since_start)
}

compute_critvals <- function(star_mat, hat_vec, group_factor, alpha) {
  diff_mat <- abs(star_mat - hat_vec); lvls <- levels(group_factor)
  per <- matrix(NA_real_, length(lvls), ncol(diff_mat), dimnames = list(lvls, NULL))
  for (i in seq_along(lvls))
    per[i, ] <- apply(diff_mat[group_factor == lvls[i], , drop = FALSE], 2L, max)
  joint <- apply(diff_mat, 2L, max)
  list(c_per = setNames(apply(per, 1L, quantile, probs = 1 - alpha, names = FALSE), lvls),
       c_joint = unname(quantile(joint, 1 - alpha, names = FALSE)),
       S_per = per, S_joint = joint)
}

# ============================================================
# Figure helpers (used by 04_plots). Pure plotting -- everything is read
# from the saved CSVs by 04_plots and handed in here.
# ============================================================
save_two <- function(p, stem, dir = asset_dir, w = fig_w, h = fig_h) {
  ggsave(file.path(dir, paste0(stem, ".png")), p, width = w, height = h, dpi = dpi)
  ggsave(file.path(dir, paste0(stem, ".pdf")), p, width = w, height = h)
}

relabel <- function(d) {
  d$response <- factor(resp_labels[as.character(d$response)],
                       levels = resp_labels[resp_levels]); d
}

heatmap_one <- function(cor_mat, title, stem) {
  if (is.null(cor_mat)) return(invisible(NULL))
  lab <- c(eth_bought = "ETH bought", eth_sold = "ETH sold",
           sc_bought = "SC bought",  sc_sold = "SC sold")
  df <- expand.grid(row = responses, col = responses, stringsAsFactors = FALSE)
  df$cor <- mapply(function(a, b) cor_mat[a, b], df$row, df$col)
  df$row <- factor(lab[df$row], levels = rev(lab[responses]))
  df$col <- factor(lab[df$col], levels = lab[responses])
  p <- ggplot(df, aes(col, row, fill = cor)) +
    geom_tile(colour = "white", linewidth = 0.6) +
    geom_text(aes(label = sprintf("%.2f", cor)), size = 4.2) +
    scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac",
                         midpoint = 0, limits = c(-1, 1), name = "corr") +
    coord_equal() + labs(x = NULL, y = NULL, title = title) +
    theme_minimal(base_size = 12) +
    theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 30, hjust = 1))
  save_two(p, stem, w = 6, h = 5.2)
}

cat(sprintf("[00_common] family = %s | OUT_DIR = %s | cores = %d\n",
            FAMILY_TAG, out_dir, n_cores))
