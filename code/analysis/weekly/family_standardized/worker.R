#!/usr/bin/env Rscript
# preflight|pilot|array OUT [TASK N_TASKS]. NEVER fits models.
a <- commandArgs(TRUE);stopifnot(length(a)%in%c(2L,4L))
HERE <- dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"../checks/checks_common.R"));load_libs()
source(file.path(HERE,"../baseline/baseline_lib.R"));source(file.path(HERE,"core.R"))
RNGkind("Mersenne-Twister","Inversion","Rejection")
mode <- a[1];out <- a[2];stopifnot(mode%in%c("preflight","pilot","array"))
dir.create(out,recursive=TRUE,showWarnings=FALSE)
dat <- load_raw();H <- dat$H;P <- dat$P
O <- file.path(M,"no_epsilon_rerun_20261123")
BR <- file.path(O,"baseline");FR <- file.path(O,"family_agreement")
bp <- readRDS(file.path(BR,"point.rds"));fp <- readRDS(file.path(FR,"point.rds"))
stopifnot(isTRUE(bp$ok),isTRUE(fp$ok),identical(fp$raw_md5,file_md5(RAW_PANEL)))
current_family <- setNames(vapply(file.path(HERE,"../supplemental_more",names(fp$code_md5)),file_md5,""),names(fp$code_md5))
current_baseline <- setNames(vapply(file.path(HERE,"../baseline",names(bp$provenance$scripts)),file_md5,""),names(bp$provenance$scripts))
stopifnot(identical(fp$code_md5,current_family),identical(bp$provenance$scripts,current_baseline))
sources <- c(worker=file.path(HERE,"worker.R"),core=file.path(HERE,"core.R"),
             baseline_lib=file.path(HERE,"../baseline/baseline_lib.R"),common=file.path(HERE,"../checks/checks_common.R"))
pins <- vapply(sources,file_md5,"")
get_pair <- function(id) {
  bpath <- if(id==0L) file.path(BR,"point.rds") else file.path(BR,"reps",sprintf("rep_%05d.rds",id))
  fpath <- if(id==0L) file.path(FR,"point.rds") else file.path(FR,"reps",sprintf("rep_%05d.rds",id))
  b <- readRDS(bpath);f <- readRDS(fpath);seed <- if(id==0L) NA_integer_ else 20260915L+id
  stopifnot(isTRUE(b$ok),isTRUE(f$ok),b$rep_id==id,f$rep_id==id,
            identical(b$seed,seed),identical(f$seed,seed),identical(b$provenance,bp$provenance),
            identical(f$code_md5,fp$code_md5),identical(f$raw_md5,fp$raw_md5))
  S <- if(id==0L) H else { set.seed(seed);resample_wallets(H) }
  stopifnot(identical(as.integer(b$sample_rows),as.integer(f$sample_rows)),
            identical(as.integer(S$source_row),as.integer(f$sample_rows)))
  bf <- baseline_frames(S,P);ff <- tp_frames(S,P$keys,0,P$centre,P$events,P$bases)
  for(k in c("all","d1","di"))stopifnot(identical(bf[[k]],ff[[k]]))
  X <- tp_design(bf$all,FALSE)
  for(k in c("Z0","Z1"))stopifnot(b$diagnostics[[k]]$max_abs_grad<.001,b$diagnostics[[k]]$restart_gain<1e-6)
  for(k in c("B1","G1"))stopifnot(fit_verdict(f$snapshots[[k]]$health)$ok,identical(colnames(X),names(f$snapshots[[k]]$cond)))
  list(b=b,f=f,fr=bf,provenance=data.frame(rep_id=id,seed=seed,n_rows=nrow(S),n_active=nrow(bf$all),
       baseline_path=bpath,baseline_md5=file_md5(bpath),family_path=fpath,family_md5=file_md5(fpath)))
}
if(mode=="preflight") {
  records <- lapply(c(0L,TP_IDS),function(id) {x<-get_pair(id);cat("MATCH",id,"\n");flush.console();x$provenance})
  write.csv(do.call(rbind,records),file.path(out,"matched_sources.csv"),row.names=FALSE)
  saveRDS(list(ok=TRUE,pins=pins,ids=c(0L,TP_IDS),panel_md5=file_md5(RAW_PANEL),metadata_md5=file_md5(dat$metadata_path)),file.path(out,"preflight.rds"))
  cat("PREFLIGHT_PASS all501 sample multiplicities, row ordering, seeds and frozen design frames identical\n")
  quit(save="no",status=0)
}
gate <- readRDS(file.path(out,"preflight.rds"));stopifnot(isTRUE(gate$ok),identical(gate$pins,pins),identical(gate$ids,c(0L,TP_IDS)))
manifest <- read.csv(file.path(out,"matched_sources.csv"),colClasses="character")
if(mode=="array") {
  pilot <- readRDS(file.path(out,"pilot_pass.rds"));stopifnot(isTRUE(pilot$ok),identical(pilot$pins,pins))
  task<-as.integer(a[3]);nt<-as.integer(a[4]);stopifnot(task>=1,task<=nt,nt<=500)
  ids<-TP_IDS[seq.int(task,length(TP_IDS),by=nt)]
} else ids <- c(0L,1L,113L,333L,374L)
for(id in ids) {
  path <- file.path(out,"reps",sprintf("rep_%05d.rds",id));dir.create(dirname(path),showWarnings=FALSE)
  if(file.exists(path)){v<-readRDS(path);stopifnot(isTRUE(v$ok),identical(v$pins,pins),v$rep_id==id);next}
  t0<-proc.time()[["elapsed"]];x<-get_pair(id);row<-manifest[as.integer(manifest$rep_id)==id,]
  stopifnot(nrow(row)==1L,row$baseline_md5==x$provenance$baseline_md5,row$family_md5==x$provenance$family_md5)
  inter<-c(list(LN=x$b$base$INT),x$f$snapshots[c("B1","G1")])
  fine<-fs_predict(x$fr$all,x$b$base,inter,direct=mode=="pilot")
  coarse<-fs_predict(x$fr$all,x$b$base,inter,step=.05,nodes=361L)
  gap<-max(abs(fine$probabilities$probability-coarse$probabilities$probability));stopifnot(gap<1e-5)
  ln<-fine$probabilities[fine$probabilities$model=="LN"&fine$probabilities$category!="All",]
  lngap<-max(abs(ln$probability-x$b$std_exact$lt_marg[match(ln$category,x$b$std_exact$category)]));stopifnot(lngap<1e-6)
  pointgap<-NA_real_
  if(id==0L){old<-read.csv(file.path(O,"family/standardized_shares.csv"));v<-fine$probabilities
    old<-old[old$model%in%c("LN","B1","G1"),];j<-match(paste(v$model,v$category),paste(old$model,old$category))
    stopifnot(!anyNA(j));pointgap<-max(abs(v$probability-old$probability[j]));stopifnot(pointgap<1e-5)}
  v<-list(ok=TRUE,rep_id=id,pins=pins,probabilities=fine$probabilities,audit=fine$audit,
          grid_gap=gap,ln_reproduction=lngap,point_reproduction=pointgap,source=x$provenance,seconds=proc.time()[["elapsed"]]-t0)
  saveRDS(v,path);cat("PREDICT",id,"seconds",v$seconds,"grid_gap",gap,"LN_error",lngap,"\n");flush.console()
}
if(mode=="pilot")saveRDS(list(ok=TRUE,pins=pins,ids=ids),file.path(out,"pilot_pass.rds"))
cat("PREDICTION_WORKER_COMPLETE\n")
