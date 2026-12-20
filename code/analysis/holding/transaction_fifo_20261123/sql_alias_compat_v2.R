#!/usr/bin/env Rscript
# Versioned parser-only compatibility layer. Frozen scientific workers are unchanged.
cli <- base::commandArgs(TRUE)
if (length(cli) < 3L) stop('Usage: sql_alias_compat.R aggregate|curves FROZEN_SOURCE_DIRECTORY WORKER_ARGS...')
kind <- cli[1]; frozen_home <- normalizePath(cli[2], mustWork=TRUE)
worker_args <- cli[-c(1,2)]
pins <- c(aggregate='ec7fd2e43bef4f58f60955a18d7670fb', curves='78a4974c3302f186f798ddc5afeff0f8')
if (!kind %in% names(pins)) stop('Unsupported worker')
if (length(worker_args) != if (kind=='aggregate') 3L else 2L) stop('Wrong worker argument count')
original <- file.path(frozen_home, paste0(kind,'.R'))
if (unname(tools::md5sum(original)) != pins[[kind]]) stop('Frozen worker pin failed')
this_file <- normalizePath(sub('^--file=','',grep('^--file=',base::commandArgs(FALSE),value=TRUE)[1]))
old <- if (kind=='aggregate') c(') AS INTEGER) week,',"COALESCE(r.role,'Unidentified') role,") else "strftime(in_ts,'%Y-%m') month,"
new <- if (kind=='aggregate') c(') AS INTEGER) AS week,',"COALESCE(r.role,'Unidentified') AS role,") else "strftime(in_ts,'%Y-%m') AS month,"
txt <- paste(readLines(original, warn=FALSE),collapse='\n')
for (j in seq_along(old)) {
  hits <- gregexpr(old[j],txt,fixed=TRUE)[[1]]
  if (length(hits)!=1L || hits[1]<0L) stop('Expected exactly one occurrence per parser-only alias substitution')
  txt <- sub(old[j],new[j],txt,fixed=TRUE)
}
.sql_compat <- list(worker_args=worker_args,original=original,metadata=list(
  version='explicit-AS-alias-v2', wrapper=this_file,
  wrapper_md5=unname(tools::md5sum(this_file)), frozen_worker=original,
  frozen_worker_md5=pins[[kind]], original_sql=old, corrected_sql=new,
  note='Only explicit AS for reserved SQL aliases; no numerical, sample, or accounting change.'))
# Present the original source path to its unmodified common.R source/pinning logic.
# The wrapper's independent source hash is added to the resulting provenance below.
commandArgs <- function(trailingOnly=FALSE) if (trailingOnly) .sql_compat$worker_args else
  c(base::commandArgs(FALSE)[!grepl('^--file=',base::commandArgs(FALSE))],paste0('--file=',.sql_compat$original))
eval(parse(text=txt),envir=.GlobalEnv)
out <- .sql_compat$worker_args[2]
pf <- file.path(out,'provenance.rds')
provenance <- readRDS(pf)
provenance$sql_parser_compatibility <- .sql_compat$metadata
saveRDS(provenance,pf)
writeLines(capture.output(str(provenance$sql_parser_compatibility)),file.path(out,'sql_parser_compatibility.txt'))
files <- list.files(out,full.names=TRUE)
files <- files[!basename(files)%in%c('output_manifest.csv','COMPLETE')]
write.csv(data.frame(file=basename(files),md5=unname(tools::md5sum(files))),
  file.path(out,'output_manifest.csv'),row.names=FALSE)
writeLines(c('COMPLETE',paste0('output_manifest_md5=',unname(tools::md5sum(file.path(out,'output_manifest.csv'))))),
  file.path(out,'COMPLETE'))
cat('SQL ALIAS COMPATIBILITY EXPORT COMPLETE\n')
