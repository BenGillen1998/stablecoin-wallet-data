#!/usr/bin/env Rscript
# p6_apply_manual.R -- item 11 (2026-09-21): apply the hand pass to ONE roster's roles file.
#   ROLES_IN=<p6/wallet_roles.csv> MANUAL_CSV=<wallet_roles_manual_final.csv> \
#   ROLES_OUT=<p6_relabel/wallet_roles.csv> Rscript p6_apply_manual.R
# Does exactly what wallet_roles.R's manual block does to a matching row -- role from the
# manual file, memo_group from wallet_roles.R's own map, name_tag from the manual file,
# matched_rule = "manual" -- and nothing else. Rows the manual file does not name are copied
# BYTE FOR BYTE, and the script stops unless the output differs from the input in exactly
# the manual rows present on this roster. A manual row whose address is not on the roster
# is reported and skipped (the hand pass is about addresses; not every roster has them all).
`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a
f_in <- Sys.getenv("ROLES_IN"); f_man <- Sys.getenv("MANUAL_CSV"); f_out <- Sys.getenv("ROLES_OUT")
for (f in c(f_in, f_man)) if (!nzchar(f) || !file.exists(f)) stop("missing input: '", f, "'")
if (!nzchar(f_out)) stop("ROLES_OUT is not set")
if (file.exists(f_out)) stop("REFUSING: ", f_out, " exists")
memo_map <- c(cex = "Centralized exchange", bridge = "Bridge", market_maker = "Market maker",
              defi = "DeFi protocol", token_contract = "DeFi protocol", mining_pool = "Other (labeled)",
              other_labeled = "Other (labeled)", unidentified = "Unidentified")
L <- character(0); say <- function(...) { l <- sprintf(...); cat(l, "\n"); L <<- c(L, l) }
say("p6_apply_manual.R run on %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
say("roles in : %s (md5 %s)", f_in, unname(tools::md5sum(f_in)))
say("manual   : %s (md5 %s)", f_man, unname(tools::md5sum(f_man)))
raw <- readLines(f_in, warn = FALSE)
W <- utils::read.csv(f_in, stringsAsFactors = FALSE, colClasses = c(wallet = "character"))
M <- utils::read.csv(f_man, stringsAsFactors = FALSE, colClasses = "character")
stopifnot(length(raw) == nrow(W) + 1L, all(c("wallet", "role", "name_tag") %in% names(M)),
          all(M$role %in% names(memo_map)), !anyDuplicated(tolower(M$wallet)),
          identical(names(W)[1:7], c("wallet", "role", "memo_group", "name_tag", "labels", "matched_rule", "sources")))
M$wallet <- tolower(M$wallet)
hit <- match(M$wallet, tolower(W$wallet))
for (i in which(is.na(hit))) say("  not on this roster, skipped: %s (%s)", M$wallet[i], M$role[i])
M <- M[!is.na(hit), , drop = FALSE]; hit <- hit[!is.na(hit)]
V <- W
V$role[hit] <- M$role; V$memo_group[hit] <- unname(memo_map[M$role])
V$name_tag[hit] <- M$name_tag; V$matched_rule[hit] <- "manual"
for (k in seq_along(hit))
  say("  row %4d  %s  %s / %s -> %s / %s", hit[k], W$wallet[hit[k]], W$role[hit[k]], W$memo_group[hit[k]], V$role[hit[k]], V$memo_group[hit[k]])
# write the whole table the way wallet_roles.R does (write.csv, character columns quoted) ...
tmp <- tempfile(fileext = ".csv")
utils::write.csv(V, tmp, row.names = FALSE)
new <- readLines(tmp, warn = FALSE)
# ... then PROVE that only the manual rows moved: every other line is the input's line, byte for byte
same <- new == raw
stopifnot(length(new) == length(raw), same[1])
changed <- which(!same) - 1L
if (!setequal(changed, hit))
  stop("GATE FAILED: lines changed ", paste(setdiff(changed, hit), collapse = ","), " that the manual file does not name, or ",
       paste(setdiff(hit, changed), collapse = ","), " did not change")
say("GATE PASSED: %d row(s) changed, exactly the manual rows on this roster; the other %d rows are byte-identical",
    length(changed), nrow(W) - length(changed))
dir.create(dirname(f_out), showWarnings = FALSE, recursive = TRUE)
con <- file(f_out, "wb"); writeLines(new, con, sep = "\n"); close(con)   # LF, like the input, on any OS
stopifnot(identical(readLines(f_out, warn = FALSE), new))
say("roles out: %s (md5 %s)", f_out, unname(tools::md5sum(f_out)))
say("by memo_group, before -> after:")
tb <- merge(as.data.frame(table(before = W$memo_group)), as.data.frame(table(after = V$memo_group)),
            by.x = "before", by.y = "after", all = TRUE)
for (i in seq_len(nrow(tb))) say("  %-22s %5s -> %5s", tb$before[i], tb$Freq.x[i], tb$Freq.y[i])
writeLines(L, sub("[.]csv$", "_apply_report.txt", f_out))
