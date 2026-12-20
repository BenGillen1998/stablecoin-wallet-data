# rt_lib.R -- helpers shared by the reviewer-task generators: CSVs headed by # lines, gate reports, md5s, input manifests.
write_csv_doc <- function(df, path, lines) {
  con <- file(path, "w", encoding = "UTF-8"); on.exit(close(con))
  writeLines(paste("#", lines), con); utils::write.csv(df, con, row.names = FALSE, na = "NA")
}
read_doc <- function(path, ...) utils::read.csv(path, comment.char = "#", stringsAsFactors = FALSE, encoding = "UTF-8", ...)
md5 <- function(p) unname(tools::md5sum(p))
new_report <- function(path, title) { e <- new.env(); e$path <- path; e$lines <- c(title, format(Sys.time(), "run %Y-%m-%d %H:%M:%S"), sprintf("slurm job %s", Sys.getenv("SLURM_JOB_ID", "n/a")), ""); e$n <- 0L; e$bad <- 0L; e }
say <- function(R, ...) { l <- sprintf(...); R$lines <- c(R$lines, l); cat(l, "\n"); flush.console(); invisible(l) }
flush_report <- function(R) writeLines(c(R$lines, "", sprintf("%d gate(s), %d failed", R$n, R$bad)), R$path)
gate <- function(R, label, ok, detail = "", hard = TRUE) {
  ok <- isTRUE(ok); R$n <- R$n + 1L; if (!ok) R$bad <- R$bad + 1L
  say(R, "GATE %-4s %s%s", if (ok) "ok" else "FAIL", label, if (nzchar(detail)) paste0(" | ", detail) else "")
  flush_report(R)
  if (!ok && hard) { cat("HARD GATE FAILED:", label, detail, "\n"); quit(save = "no", status = 2) }
  invisible(ok)
}
stamp <- function(m) { cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), m)); flush.console() }
manifest <- function(R, files) { for (n in names(files)) say(R, "input %-22s %s md5 %s", n, files[[n]], md5(files[[n]])) }
env_req <- function(k) { v <- Sys.getenv(k); if (!nzchar(v)) stop("set ", k); v }
SC_COINS <- data.frame(
  symbol = c("USDC","USDT","DAI","BUSD","TUSD","GUSD","FRAX","USDP","sUSD","crvUSD","USDe","LUSD","PYUSD","MIM","DOLA","GHO","alUSD","USDD","FDUSD"),
  token_address = c("0xa0b86991c6218b36c1d19d4a2e9eb0ce3606eb48", "0xdac17f958d2ee523a2206206994597c13d831ec7",
    "0x6b175474e89094c44da98b954eedeac495271d0f", "0x4fabb145d64652a948d72533023f6e7a623c7c53", "0x0000000000085d4780b73119b644ae5ecd22b376",
    "0x056fd409e1d7a124bd7017459dfea2f387b6d5cd", "0x853d955acef822db058eb8505911ed77f175b99e", "0x8e870d67f660d95d5be530380d0ec0bd388289e1",
    "0x57ab1ec28d129707052df4df418d58a2d46d5f51", "0xf939e0a03fb07f59a73314e73794be0e57ac1b4e", "0x4c9edd5852cd905f086c759e8383e09bff1e68b3",
    "0x5f98805a4e8be255a32880fdec7f6728c6568ba0", "0x6c3ea9036406852006290770bedfcaba0e23a0e8", "0x99d8a9c45b2eca8864373a26d1459e3dff1e17f3",
    "0x865377367054516e17014ccded1e7d814edc9ce4", "0x40d16fc0246ad3160ccc09b8d0d3a2cd28ae6c2f", "0xbc6da0fe9ad5f3b0d58160288917aa56653660e9",
    "0x0c10bf8fcb7bf5412187a595ab97a3609160b5c6", "0xc5f0f7b66764f6ec8c8dff7ba683102295e16409"),
  decimals = c(6, 6, 18, 18, 18, 2, 18, 18, 18, 18, 18, 18, 6, 18, 18, 18, 18, 18, 18), stringsAsFactors = FALSE)
