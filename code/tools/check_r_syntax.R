args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
files <- list.files(file.path(args[1], "analysis"), pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
stopifnot(length(files) > 0L)
fail <- character()
for (f in files) {
  tryCatch(parse(f), error = function(e) { fail <<- c(fail, paste(f, conditionMessage(e))) })
}
cat("R scripts parsed:", length(files), "; failures:", length(fail), "\n")
if (length(fail)) { cat(fail, sep = "\n"); quit(status = 1L) }
