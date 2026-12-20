# ============================================================
# hier_targets.R -- which descriptive targets a hierarchy build is held to.
#
# Sourced by hier_build.R (the construction gates) and hier_emit.R (the fitted
# all-inactive check), so the two can never be held to different rosters' numbers.
#
# THE TARGETS BELONG TO A PANEL, NOT TO THE CODE (Ben, 2026-09-17). Until then the
# adopted roster's published values -- 8.6% inactive, 41,086 stablecoin-active
# weeks, median M_S 0.019, 70.6% below 0.1 -- were written into hier_build.R and
# applied to every panel it built. On the final-roster PRIMARY panel all four
# "failed" (7.95% / 49,445 / 0.0239 / 69.5%): the check compared a new roster with
# an old roster's numbers, so it could not tell a wrong construction from a
# different population. Now, in this order:
#
#   TARGETS_CSV set     P5's p5_build_targets.csv for THIS panel, computed by
#                       p5_descriptives.R from the raw streams with code that shares
#                       nothing with make_hierarchy(), so agreement is a real check.
#                       Its panel md5 must equal the panel's, or this STOPS. Held
#                       exactly: same panel, same definitions, so any gap is a
#                       construction difference, not rounding.
#   unset, the adopted  the published values, within what their rounding allows
#     panel's md5       (the tolerances the gates always had).
#   unset, any other    NO targets. The reproductions are still printed; the check
#     panel             is reported as not run and flagged. Never skipped silently,
#                       never run against another roster's numbers.
# ============================================================

ADOPTED_PANEL_MD5 <- "40b2179cbf059b9816a0017b1c8769b2"
TARGET_METRICS <- c("cells", "Z0_count", "Z0_share", "H_S_count", "median_M_S", "share_M_S_lt_0.1")

resolve_build_targets <- function(panel_md5, targets_csv = Sys.getenv("TARGETS_CSV")) {
  panel_md5 <- if (is.null(panel_md5) || is.na(panel_md5)) "" else as.character(panel_md5)
  if (nzchar(targets_csv)) {
    if (!file.exists(targets_csv)) stop("TARGETS_CSV not found: '", targets_csv, "'")
    t <- utils::read.csv(targets_csv, stringsAsFactors = FALSE, colClasses = "character")
    need <- c("metric", "value", "panel_md5")
    if (length(setdiff(need, names(t))))
      stop(basename(targets_csv), " lacks column(s) ", paste(setdiff(need, names(t)), collapse = ", "),
           " -- is it P5's p5_build_targets.csv?")
    if (anyDuplicated(t$metric)) stop(basename(targets_csv), " lists a metric twice")
    miss <- setdiff(TARGET_METRICS, t$metric)
    if (length(miss)) stop(basename(targets_csv), " lacks metric(s) ", paste(miss, collapse = ", "))
    pm <- unique(t$panel_md5)
    if (length(pm) != 1L) stop(basename(targets_csv), " names more than one panel md5")
    if (!nzchar(panel_md5))
      stop("TARGETS_CSV is set but this panel's md5 is not recorded, so the targets cannot be tied to it")
    if (!identical(pm, panel_md5))
      stop(sprintf(paste0("the targets in %s were computed on panel md5 %s, but this panel is %s. ",
                          "Targets from another panel are exactly what this check exists to refuse."),
                   targets_csv, pm, panel_md5))
    v <- suppressWarnings(stats::setNames(as.numeric(t$value), t$metric))[TARGET_METRICS]
    if (any(!is.finite(v))) stop("a target in ", targets_csv, " is not a number")
    return(list(kind = "p5", v = v,
                source = sprintf("P5, %s (md5 %s), computed on this panel -- held exactly",
                                 targets_csv, unname(tools::md5sum(targets_csv)))))
  }
  if (identical(panel_md5, ADOPTED_PANEL_MD5))
    return(list(kind = "adopted",
                v = c(cells = NA_real_, Z0_count = 10368, Z0_share = 0.086, H_S_count = 41086,
                      median_M_S = 0.019, share_M_S_lt_0.1 = 0.706),
                source = "the adopted roster's published values -- held within their rounding"))
  list(kind = "none", v = NULL,
       source = sprintf("NONE: TARGETS_CSV is unset and panel md5 %s is not the adopted panel",
                        if (nzchar(panel_md5)) panel_md5 else "(not recorded)"))
}

# One row per gated quantity. P5 targets come from the same panel under the same
# definitions, so counts must match exactly and a share or median to 1e-9: far below
# what one cell can move on this panel (1 / 123,446 = 8e-6), far above float noise.
# The adopted values are rounded publications (8.6%, 0.019, 70.6%), so they keep the
# tolerances they always had: 0.05 points, 0.002, 1 point; the count stays exact.
build_target_gates <- function(got, tg) {
  if (is.null(tg$v)) return(NULL)
  tol <- if (identical(tg$kind, "p5"))
    c(cells = 0, Z0_count = 0, Z0_share = 1e-9, H_S_count = 0, median_M_S = 1e-9, share_M_S_lt_0.1 = 1e-9) else
    c(Z0_share = 0.0005, H_S_count = 0, median_M_S = 0.002, share_M_S_lt_0.1 = 0.01)
  m <- names(tol)
  g <- as.numeric(got[m]); tv <- as.numeric(tg$v[m])
  data.frame(metric = m, got = g, target = tv, tol = unname(tol),
             pass = is.finite(g) & is.finite(tv) & abs(g - tv) <= unname(tol),
             stringsAsFactors = FALSE)
}
