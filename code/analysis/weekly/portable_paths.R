# Paths only: no model, sample, fitting, or prediction settings are changed.
.weekly_arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)[1])
.weekly_here <- dirname(normalizePath(.weekly_arg, winslash="/", mustWork=TRUE))
while (!file.exists(file.path(.weekly_here,"portable_paths.R"))) {
  .weekly_parent <- dirname(.weekly_here)
  if (identical(.weekly_parent,.weekly_here)) stop("Weekly code root not found")
  .weekly_here <- .weekly_parent
}
weekly_required <- function(name) {
  x <- Sys.getenv(name)
  if (!nzchar(x)) stop("Set ",name," to the external input directory; see analysis/weekly/README.md",call.=FALSE)
  x
}
weekly_join <- function(root, suffix="") if (nzchar(suffix)) file.path(root,suffix) else root
weekly_code <- function(suffix="") weekly_join(.weekly_here,suffix)
weekly_data <- function(suffix="") weekly_join(weekly_required("STABLECOIN_DATA_ROOT"),suffix)
weekly_reference <- function(suffix="") weekly_join(weekly_required("STABLECOIN_REFERENCE_ROOT"),suffix)
weekly_archive <- function(suffix="") {
  root <- Sys.getenv("STABLECOIN_RESEARCH_ROOT")
  if (!nzchar(root)) root <- file.path(weekly_required("STABLECOIN_ARCHIVE_ROOT"),"research")
  weekly_join(root,suffix)
}
weekly_jobs <- function(suffix="") weekly_join(file.path(weekly_required("STABLECOIN_ARCHIVE_ROOT"),"jobs"),suffix)
weekly_output <- function(suffix="") weekly_join(weekly_required("STABLECOIN_OUTPUT_ROOT"),suffix)
