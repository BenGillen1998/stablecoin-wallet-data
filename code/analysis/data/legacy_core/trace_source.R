# ============================================================
# trace_source.R -- WHICH TRACE EXTRACT A SCAN READS (2026-10-06, Ben: deduplicate the traces and re-rank).
# Copy it beside every script that sources it (job dirs are flat) and md5 the copies.
#
#   TRACE_SOURCE unset or 'raw'  read_parquet('<ETH_DIR>/trace/*.parquet') -- every adopted build. The text is
#                                exactly what the scripts carried before, so an unset environment produces
#                                byte-identical SQL.
#   TRACE_SOURCE=dedup           trace_dd_extract.R's copy, <TRACE_DD_DIR>/ym=*/part.parquet (raw schema plus
#                                `multiplicity`), pinned by TRACE_DD_SET_MD5 against the first line of
#                                <TRACE_DD_DIR>/_MANIFEST.txt; the listing must hash to that md5 and name exactly the
#                                month files on disk. TRACE_DD_VERIFY_FILES=1 also md5s every month file.
#
# THE COPY IS SCOPED: it holds the rows with value > 0 in [2020-01-01, 2025-01-01) whose sender or receiver is in
# its _SCOPE_WALLETS.csv (md5 in the manifest). A scan whose wallets are not all inside the scope would silently
# lose legs, so every consumer calls trace_scope_check(src, wallets) before it scans; and a scan must apply the
# value > 0 rule and a window inside [2020-01-01, 2025-01-01) itself (every consumer here does).
# ============================================================
trace_source <- function(eth_dir) {
  src <- Sys.getenv("TRACE_SOURCE")
  if (!nzchar(src)) src <- "raw"
  if (identical(src, "raw"))
    return(list(kind = "raw", rel = sprintf("read_parquet('%s/trace/*.parquet')", eth_dir),
                label = sprintf("raw extract %s/trace/*.parquet", eth_dir), set_md5 = NA_character_,
                weighted_ok = FALSE, scope = NULL))
  if (!identical(src, "dedup")) stop("TRACE_SOURCE must be 'raw' or 'dedup', not '", src, "'")
  d <- sub("/+$", "", Sys.getenv("TRACE_DD_DIR")); want <- tolower(Sys.getenv("TRACE_DD_SET_MD5"))
  if (!nzchar(d) || !nzchar(want)) stop("TRACE_SOURCE=dedup needs TRACE_DD_DIR and TRACE_DD_SET_MD5")
  man <- file.path(d, "_MANIFEST.txt")
  if (!file.exists(man)) stop("no ", man, " -- the deduplicated traces are not finished (or failed their gate)")
  L <- readLines(man, warn = FALSE)
  got <- tolower(sub("^.*= *([0-9a-fA-F]{32}) *$", "\\1", L[1]))
  if (!grepl("^[0-9a-f]{32}$", got)) stop("cannot read the set md5 from the first line of ", man)
  if (!identical(got, want)) stop("trace_dedup's set md5 is ", got, ", expected ", want, " -- this is a different copy")
  lst <- L[-1]
  tf <- tempfile(); writeLines(lst, tf); chk <- unname(tools::md5sum(tf)); unlink(tf)
  if (!identical(chk, got)) stop("the manifest's listing does not hash to its own set md5: ", man)
  on_disk <- Sys.glob(file.path(d, "ym=*", "part.parquet"))
  rel_on_disk <- sort(substring(on_disk, nchar(d) + 2L))
  rel_listed <- sort(sub("^[0-9a-f]{32}  ", "", lst))
  if (!identical(rel_on_disk, rel_listed))
    stop(sprintf("the month files on disk (%d) are not the manifest's listing (%d)", length(rel_on_disk), length(rel_listed)))
  if (identical(Sys.getenv("TRACE_DD_VERIFY_FILES"), "1")) {
    h <- unname(tools::md5sum(file.path(d, sub("^[0-9a-f]{32}  ", "", lst))))
    bad <- which(h != substr(lst, 1, 32))
    if (length(bad)) stop(length(bad), " month file(s) differ from the manifest, e.g. ", lst[bad[1]])
  }
  sf <- file.path(d, "_SCOPE_WALLETS.csv")
  smd5 <- sub("^.*_SCOPE_WALLETS\\.csv md5 ([0-9a-f]{32}).*$", "\\1", L[1])
  if (!file.exists(sf) || !grepl("^[0-9a-f]{32}$", smd5) || !identical(unname(tools::md5sum(sf)), smd5))
    stop("the scope file ", sf, " is missing or is not the one the manifest names")
  scope <- utils::read.csv(sf, stringsAsFactors = FALSE, colClasses = "character")$wallet
  list(kind = "dedup",
       rel = sprintf("read_parquet('%s/ym=*/part.parquet', hive_partitioning = false)", d),
       label = sprintf("trace_dedup %s (set md5 %s, %d month files, scope %d addresses%s)", d, got, length(lst), length(scope),
                       if (identical(Sys.getenv("TRACE_DD_VERIFY_FILES"), "1")) ", every file md5-checked" else ""),
       set_md5 = got, weighted_ok = TRUE, scope = scope)
}

# Every wallet a scan reads legs FOR must sit inside the copy's scope (a raw source has no scope).
trace_scope_check <- function(src, wallets) {
  if (is.null(src$scope)) return(invisible(TRUE))
  w <- unique(tolower(wallets)); out <- setdiff(w, src$scope)
  if (length(out)) stop(sprintf("%d of %d wallets are outside the deduplicated traces' scope (e.g. %s): their legs are not in the copy",
                                length(out), length(w), out[1]))
  invisible(TRUE)
}
