#!/usr/bin/env Rscript
# Compact only accepted prediction records; no fitting.
a<-commandArgs(TRUE);stopifnot(length(a)==2L)
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"../checks/checks_common.R"));load_libs()
run<-a[1];out<-a[2];new_out(out)
gate<-readRDS(file.path(run,"preflight.rds"));pilot<-readRDS(file.path(run,"pilot_pass.rds"))
stopifnot(isTRUE(gate$ok),isTRUE(pilot$ok),identical(gate$pins,pilot$pins),identical(gate$ids,c(0L,TP_IDS)))
for(k in c("worker","core"))stopifnot(gate$pins[[k]]==file_md5(file.path(HERE,paste0(k,".R"))))
manifest<-read.csv(file.path(run,"matched_sources.csv"),colClasses="character")
rows<-diags<-bindings<-list()
for(id in c(0L,TP_IDS)){
  path<-file.path(run,"reps",sprintf("rep_%05d.rds",id));x<-readRDS(path)
  stopifnot(isTRUE(x$ok),identical(x$pins,gate$pins),x$rep_id==id,x$grid_gap<1e-5,x$ln_reproduction<1e-6)
  ref<-manifest[as.integer(manifest$rep_id)==id,];stopifnot(nrow(ref)==1L,
      ref$baseline_md5==x$source$baseline_md5,ref$family_md5==x$source$family_md5)
  p<-x$probabilities;stopifnot(nrow(p)==21L,!anyDuplicated(paste(p$model,p$category)),
       setequal(p$model,c("LN","B1","G1")),setequal(p$category,c(T5_GROUPS,"All")))
  p$rep_id<-id;rows[[length(rows)+1L]]<-p
  diags[[length(diags)+1L]]<-data.frame(rep_id=id,grid_gap=x$grid_gap,ln_reproduction=x$ln_reproduction,
       point_reproduction=x$point_reproduction,max_direct_error=if(is.null(x$audit))NA_real_ else max(x$audit$max_direct_error),seconds=x$seconds)
  x$source$prediction_path<-path;x$source$prediction_md5<-file_md5(path);bindings[[length(bindings)+1L]]<-x$source
}
write.csv(do.call(rbind,rows),file.path(out,"standardized_probabilities.csv"),row.names=FALSE)
write.csv(do.call(rbind,diags),file.path(out,"prediction_diagnostics.csv"),row.names=FALSE)
write.csv(do.call(rbind,bindings),file.path(out,"source_manifest.csv"),row.names=FALSE)
write.csv(data.frame(name=names(gate$pins),md5=unname(gate$pins)),file.path(out,"code_pins.csv"),row.names=FALSE)
writeLines(c("501 accepted records; point plus original500 wallet resamples. No refits, discarded or replaced samples.",
 "All exact sample multiplicities, order, seeds and frozen predictor frames matched between endpoint and family fits.",
 "Fine-grid endpoints shared with the accepted primary LN model; B1/G1 interiors reuse accepted full-sample/bootstrap fits.",
 "Category probabilities use a common resampled active-week covariate distribution and independent random-intercept integration.",
 "Additional family sensitivity is exploratory; primary model remains unchanged. All-pair intervals will use separate15-comparison families per model."),file.path(out,"README.txt"))
writeLines("COMPLETE",file.path(out,"COMPLETE"));cat("FAMILY_STANDARDIZED_MERGE_COMPLETE\n")
