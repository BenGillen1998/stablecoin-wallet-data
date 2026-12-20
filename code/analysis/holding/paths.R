# Required roots intentionally have no machine-specific defaults.
sc_path <- function(kind, relative="") {
  env <- switch(kind, data="STABLECOIN_DATA_ROOT", reference="STABLECOIN_REFERENCE_ROOT",
    archive="STABLECOIN_ARCHIVE_ROOT", scratch="STABLECOIN_SCRATCH_ROOT", code="STABLECOIN_HOLDING_CODE_ROOT",
    stop("Unknown holding path kind: ",kind))
  root <- Sys.getenv(env)
  if(!nzchar(root) && kind=="code") {
    root <- Sys.getenv("STABLECOIN_CODE_ROOT")
    if(nzchar(root)) root <- file.path(root,"analysis","holding")
  }
  if(!nzchar(root)) stop("Set ",env," before running this replay stage")
  if(!nzchar(relative)) return(normalizePath(root,winslash="/",mustWork=FALSE))
  file.path(root,relative)
}
