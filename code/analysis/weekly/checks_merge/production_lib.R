# Release-only path bootstrap; statistical expressions below are unchanged.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)[1])
  d <- dirname(normalizePath(f, winslash="/", mustWork=TRUE))
  while (!file.exists(file.path(d, "portable_paths.R"))) {
    parent <- dirname(d)
    if (identical(parent,d)) stop("Cannot locate weekly/portable_paths.R")
    d <- parent
  }
  sys.source(file.path(d,"portable_paths.R"), .GlobalEnv)
})
# Loader for remote jobs or byte-identical local downloads. Frozen workers stay unchanged.
CM_RAW_HASH <- "45efb2c76525f20abf0effaa396102c9"
CM_META_HASH <- "d743c0e140d538fa585a79716b5efb39"
CM_M <- weekly_data("")
CM_REMOTE_RAW <- paste0(CM_M, "/no_epsilon_rerun_20261123/inputs/hier_panel.rds")
CM_REMOTE_META <- paste0(CM_M, "/reviewer_20261106/tc/three_part/point_LN.rds")
CM_REMOTE_CHECKS <- weekly_code("checks")
CM_REMOTE_LIB <- weekly_code("baseline/vendor")
CM_CHECK_PINS <- c(checks_common.R = "8e69210be63647e5f5ce434b2a60b6cb", cv_worker.R = "e04dfc744e988c84704636f2e7db3a8e",
  ob_bootstrap.R = "70ffbda2f7d86fac8f950e4474b8b9e6", family_points.R = "72909336fc0a17713d17245ec4e9bb29")
cm_load <- function(here) {
  checks <- normalizePath(file.path(here, "../checks"), winslash = "/", mustWork = TRUE)
  for (nm in names(CM_CHECK_PINS)) cm_assert(identical(unname(tools::md5sum(file.path(checks, nm))), CM_CHECK_PINS[[nm]]), paste("Frozen checks changed:", nm))
  sys.source(file.path(checks, "checks_common.R"), .GlobalEnv)
  suppressPackageStartupMessages({ library(glmmTMB); library(splines) })
  load_libs()
  mp <- Sys.getenv("NOEPS_METADATA", CM_REMOTE_META)
  pin(RAW_PANEL, CM_RAW_HASH); pin(OLD_PANEL, "236ea13b4c61f2e79a12fbdc7f5b6a11"); pin(mp, CM_META_HASH)
  H <- readRDS(RAW_PANEL); H0 <- readRDS(OLD_PANEL); P <- readRDS(mp)
  invariant <- c("base", "wallet_episode", "week", "t_num", "tenure", "role", "H_S", "H_E", "A_S", "A_E", "sc_in_usd", "sc_out_usd", "ETHPRICE_z", "T6MFF_z", "M_S_raw")
  cm_assert(nrow(H) == 122511L && sum(H$H_S == 1L) == 49617L && length(unique(H$base)) == 1000L && length(unique(H$wallet_episode)) == 1163L, "Canonical panel counts changed")
  for (nm in invariant) cm_assert(identical(H[[nm]], H0[[nm]]) && !is.null(H[[nm]]), paste("Changed/missing invariant", nm))
  cm_assert(identical(as.numeric(H$M_S), as.numeric(H0$M_S_raw)), "Raw response mismatch")
  H$source_row <- H0$source_row <- seq_len(nrow(H))
  d <- tp_frames(H, P$keys, P$eps, P$centre, P$events, P$bases)$all
  cm_assert(identical(as.numeric(d$value), as.numeric(H$M_S[H$H_S == 1L])), "Frame changed response")
  cm_assert(sum(d$value == 0) == 4427L && sum(d$value == 1) == 4514L && sum(d$value < .1) == 34811L, "Raw response counts differ")
  inside <- d$value[d$value > 0 & d$value < 1]
  cm_assert(identical(inside, pmin(pmax(inside, 1e-300), 1 - 1e-16)), "CV's original numerical logit guard would change a raw observation")
  list(H = H, H0 = H0, P = P, d = d, checks = checks, metadata_path = mp,
       paths = c(raw = RAW_PANEL, old = OLD_PANEL, metadata = mp, setNames(file.path(LIB, names(LIB_PINS)), names(LIB_PINS))))
}
cm_worker_hashes <- function(which) {
  if (which == "cv") {
    paths <- c(file.path(CM_REMOTE_CHECKS, c("cv_worker.R", "checks_common.R")), file.path(CM_REMOTE_LIB, c("t05_lib.R", "tp_lib.R")))
    vals <- c(CM_CHECK_PINS[c("cv_worker.R", "checks_common.R")], LIB_PINS[c("t05_lib.R", "tp_lib.R")])
  } else {
    paths <- c(file.path(CM_REMOTE_CHECKS, c("ob_bootstrap.R", "checks_common.R")), file.path(CM_REMOTE_LIB, names(LIB_PINS)))
    vals <- c(CM_CHECK_PINS[c("ob_bootstrap.R", "checks_common.R")], LIB_PINS)
  }
  setNames(unname(vals), paths)
}
cm_record <- function(out, here, paths) {
  scripts <- list.files(here, pattern = "\\.R$", full.names = TRUE)
  paths <- unique(c(paths, scripts))
  z <- data.frame(path = unname(paths), md5 = unname(tools::md5sum(paths)), stringsAsFactors = FALSE)
  cm_assert(all(!is.na(z$md5)), "Missing provenance file")
  write.csv(z, file.path(out, "provenance.csv"), row.names = FALSE)
  writeLines(capture.output(sessionInfo()), file.path(out, "sessionInfo.txt"))
}
cm_read_reference <- function(here, name) {
  manifest <- cm_read_csv(weekly_archive("code/no_epsilon_rerun_20261123/checks_merge/reference/manifest.csv"))
  p <- weekly_archive(paste0("code/no_epsilon_rerun_20261123/checks_merge/reference/", name)); k <- match(name, manifest$file)
  cm_assert(!is.na(k), "Unknown archived reference")
  cm_assert(identical(unname(tools::md5sum(p)), manifest$md5[k]), "Archived reference hash mismatch")
  cm_read_csv(p, comment.char = "#")
}
cm_compact_manifest <- function(out, files, kind) {
  hashes <- unname(tools::md5sum(file.path(out, files)))
  cm_assert(all(!is.na(hashes)), "Missing compact export")
  p <- file.path(out, "compact_manifest.csv")
  write.csv(data.frame(file = files, md5 = hashes, kind = kind, raw_panel_md5 = CM_RAW_HASH), p, row.names = FALSE)
  cat("COMPACT_MANIFEST_MD5", unname(tools::md5sum(p)), "\n")
}
cm_family_provenance <- function(pr) {
  # The frozen family worker records panel/canonical/libraries and certified
  # points, worker, common. It does NOT record a separate metadata row.
  want <- c(panel = CM_RAW_HASH, canonical = "236ea13b4c61f2e79a12fbdc7f5b6a11",
            certified_point = "52a59e8a3630e8062b9bc748e5639872", certified_ob = "11bd7258add8a05722df26a6fdb54aed",
            worker = CM_CHECK_PINS[["family_points.R"]], common = CM_CHECK_PINS[["checks_common.R"]])
  cm_fields(pr, c("name", "path", "md5"), "family provenance")
  for (nm in names(want)) {
    cm_assert(sum(pr$name == nm) == 1L, paste("Family provenance field", nm))
    cm_assert(identical(pr$md5[pr$name == nm], unname(want[[nm]])), paste("Family provenance hash", nm))
  }
  invisible(TRUE)
}
