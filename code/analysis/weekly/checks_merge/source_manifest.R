#!/usr/bin/env Rscript
# Rscript source_manifest.R ORIGINAL_DIRECT_REPS OUT_CSV
# Small transferable provenance/calibration record; does not contain fitted models.
a <- commandArgs(TRUE); if (length(a) != 2L) stop("Use ORIGINAL_DIRECT_REPS OUT_CSV")
HERE <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1]), winslash = "/"))
source(file.path(HERE, "merge_lib.R")); source(file.path(HERE, "production_lib.R")); source(file.path(HERE, "source_lib.R"))
raw <- cm_load(HERE)
cm_assert(!file.exists(a[2]), "Manifest output already exists")
ans <- cm_source_manifest(a[1], raw$H, TP_IDS)
dir.create(dirname(a[2]), recursive = TRUE, showWarnings = FALSE)
write.csv(ans, a[2], row.names = FALSE)
cat("SOURCE_MANIFEST_COMPLETE", unname(tools::md5sum(a[2])), a[2], "\n")
