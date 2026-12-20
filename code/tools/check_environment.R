args <- commandArgs(trailingOnly = TRUE)
pkgs <- c("glmmTMB", "survival", "data.table", "duckdb", "DBI", "jsonlite", "arrow",
          "lpSolve", "curl", "dplyr", "ggplot2", "lubridate", "readr", "tibble", "tidyr", "zoo")
cat(R.version.string, "\n")
for (p in pkgs) {
  available <- requireNamespace(p, quietly = TRUE)
  cat(p, if (available) as.character(packageVersion(p)) else "MISSING", "\n")
}
# This reports the environment; missing optional stage dependencies are explicit.
# It does not install packages or claim a restored historical environment.
