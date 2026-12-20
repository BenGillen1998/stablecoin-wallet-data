# ============================================================
# erc20_source.R -- WHICH ERC-20 EXTRACT A SCAN READS (note B, 2026-10-06). Copy it beside every
# script that sources it (job dirs are flat) and md5 the copies.
#
#   ERC20_SOURCE unset or 'raw'  read_parquet('<ETH_DIR>/erc20/*.parquet') -- every adopted build.
#                                The text is exactly what the scripts carried before, so an unset
#                                environment produces byte-identical SQL.
#   ERC20_SOURCE=dedup           note A's deduplicated copy, <DEDUP_DIR>/ym=*/part.parquet (raw schema
#                                plus `multiplicity`), pinned by DEDUP_SET_MD5 against the first line of
#                                <DEDUP_DIR>/_MANIFEST.txt. The manifest's listing must hash to its own
#                                set md5 and name exactly the month files on disk.
#                                DEDUP_VERIFY_FILES=1 also md5s every month file against the listing
#                                (~100 GB read; once per chain is enough).
#
# hive_partitioning = false: the ym=YYYYMM directories would otherwise add a `ym` column, and a scan
# written for the raw schema should see the raw schema.
# ============================================================
erc20_source <- function(eth_dir) {
  src <- Sys.getenv("ERC20_SOURCE")
  if (!nzchar(src)) src <- "raw"
  if (identical(src, "raw"))
    return(list(kind = "raw", rel = sprintf("read_parquet('%s/erc20/*.parquet')", eth_dir),
                label = sprintf("raw extract %s/erc20/*.parquet", eth_dir), set_md5 = NA_character_,
                weighted_ok = FALSE))
  if (!identical(src, "dedup")) stop("ERC20_SOURCE must be 'raw' or 'dedup', not '", src, "'")
  d <- sub("/+$", "", Sys.getenv("DEDUP_DIR")); want <- tolower(Sys.getenv("DEDUP_SET_MD5"))
  if (!nzchar(d) || !nzchar(want)) stop("ERC20_SOURCE=dedup needs DEDUP_DIR and DEDUP_SET_MD5")
  man <- file.path(d, "_MANIFEST.txt")
  if (!file.exists(man)) stop("no ", man, " -- the deduplicated extract is not finished")
  L <- readLines(man, warn = FALSE)
  got <- tolower(sub("^.*= *([0-9a-fA-F]{32}) *$", "\\1", L[1]))
  if (!grepl("^[0-9a-f]{32}$", got)) stop("cannot read the set md5 from the first line of ", man)
  if (!identical(got, want))
    stop("erc20_dedup's set md5 is ", got, ", expected ", want, " -- this is a different copy")
  lst <- L[-1]
  # the same construction as dedup_build.R: the listing lines written to a file, that file's md5
  tf <- tempfile(); writeLines(lst, tf); chk <- unname(tools::md5sum(tf)); unlink(tf)
  if (!identical(chk, got)) stop("the manifest's listing does not hash to its own set md5: ", man)
  on_disk <- Sys.glob(file.path(d, "ym=*", "part.parquet"))
  rel_on_disk <- sort(substring(on_disk, nchar(d) + 2L))   # a fixed prefix "<d>/", not a regex
  rel_listed <- sort(sub("^[0-9a-f]{32}  ", "", lst))
  if (!identical(rel_on_disk, rel_listed))
    stop(sprintf("the month files on disk (%d) are not the manifest's listing (%d)",
                 length(rel_on_disk), length(rel_listed)))
  if (identical(Sys.getenv("DEDUP_VERIFY_FILES"), "1")) {
    h <- unname(tools::md5sum(file.path(d, sub("^[0-9a-f]{32}  ", "", lst))))
    bad <- which(h != substr(lst, 1, 32))
    if (length(bad)) stop(length(bad), " month file(s) differ from the manifest, e.g. ", lst[bad[1]])
  }
  list(kind = "dedup",
       rel = sprintf("read_parquet('%s/ym=*/part.parquet', hive_partitioning = false)", d),
       label = sprintf("erc20_dedup %s (set md5 %s, %d month files%s)", d, got, length(lst),
                       if (identical(Sys.getenv("DEDUP_VERIFY_FILES"), "1")) ", every file md5-checked" else ""),
       set_md5 = got, weighted_ok = TRUE)
}
