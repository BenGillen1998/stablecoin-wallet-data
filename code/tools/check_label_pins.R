# Exercise the actual packaged fetch functions without running role estimation.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
package_root <- normalizePath(args[1], winslash = "/", mustWork = TRUE)
cache <- normalizePath(args[2], winslash = "/", mustWork = TRUE)
expressions <- parse(file.path(package_root, "analysis/data/legacy_core/wallet_roles.R"))
e <- new.env(parent = globalenv())
for (ex in expressions) {
  if (is.call(ex) && identical(ex[[1]], as.name("<-")) && is.symbol(ex[[2]]) &&
      as.character(ex[[2]]) %in% c("fetch", "gh_raw")) eval(ex, envir = e)
}
stopifnot(is.function(e$fetch), is.function(e$gh_raw))
names <- c("combinedAccountLabels.json", "combinedTokenLabels.json", "dawsbot_accounts.csv")
for (name in names) stopifnot(e$fetch("unused-on-cache-hit", file.path(cache, name)))
u <- e$gh_raw("brianleect/etherscan-labels", "data/etherscan/combined/combinedAccountLabels.json")
stopifnot(length(u) == 1L, grepl("35bf798c2d9e39e82931994cb559a102c32903e4", u, fixed = TRUE))
u <- e$gh_raw("dawsbot/eth-labels", "data/csv/accounts.csv", branches = c("v1", "main", "master"))
stopifnot(length(u) == 1L, grepl("3446e22d803b399aae93945ddbdd474c8d60297b", u, fixed = TRUE))
test_dir <- tempfile("label_pin_"); dir.create(test_dir)
bad <- file.path(test_dir, names[1])
writeBin(charToRaw("corrupt cache fixture"), bad)
rejected <- tryCatch({ e$fetch("unused-on-cache-hit", bad); FALSE },
                     error = function(err) grepl("checksum mismatch", conditionMessage(err), fixed = TRUE))
stopifnot(rejected)
cat("PASS: 3 certified cache hits, 2 fixed-commit URLs, corrupted cache rejected for checksum mismatch\n")
