cm_observed <- function(v) c(mean_I = mean(v), balanced = mean(v < .1), offsetting = mean(v == 0), one_sided = mean(v == 1))
cm_source_manifest <- function(direct, H, ids) {
  ans <- vector("list", length(ids))
  for (j in seq_along(ids)) {
    r <- ids[j]; p <- file.path(direct, sprintf("rep_%05d.rds", r))
    cm_assert(file.exists(p), paste("Missing original source draw", r)); dr <- readRDS(p)
    cm_assert(isTRUE(dr$ok) && identical(dr$seed, 20260915L + r), paste("Bad source draw", r))
    ix <- dr$sample_rows
    cm_assert(is.numeric(ix) && length(ix) > 0L && all(is.finite(ix)) && all(ix == as.integer(ix)) && all(ix >= 1L & ix <= nrow(H)), "Invalid source-row indices")
    v <- H$M_S[ix[H$H_S[ix] == 1L]]; cm_finite(v, "raw resampled observations")
    z <- cm_observed(v)
    ans[[j]] <- data.frame(rep_id = r, seed = dr$seed, n_active = length(v), source_rows_md5 = unname(tools::md5sum(p)),
      raw_panel_md5 = CM_RAW_HASH, mean_I = z[["mean_I"]], balanced = z[["balanced"]], offsetting = z[["offsetting"]], one_sided = z[["one_sided"]], stringsAsFactors = FALSE)
  }
  do.call(rbind, ans)
}
cm_validate_source_manifest <- function(z, ids) {
  cm_fields(z, c("rep_id", "seed", "n_active", "source_rows_md5", "raw_panel_md5", CM_COND), "source manifest")
  cm_assert(nrow(z) == 500L && identical(as.integer(z$rep_id), as.integer(ids)), "Source manifest is not the full retained draw set in its original order")
  cm_assert(identical(as.integer(z$seed), 20260915L + as.integer(ids)) && all(z$raw_panel_md5 == CM_RAW_HASH), "Wrong manifest seed or response")
  cm_assert(all(grepl("^[a-f0-9]{32}$", z$source_rows_md5)) && all(is.finite(z$n_active) & z$n_active > 0 & z$n_active == as.integer(z$n_active)), "Invalid manifest hashes/counts")
  cm_assert(all(is.finite(as.matrix(z[CM_COND]))) && all(as.matrix(z[CM_COND]) >= 0 & as.matrix(z[CM_COND]) <= 1), "Invalid observed calibration manifest")
  invisible(TRUE)
}
