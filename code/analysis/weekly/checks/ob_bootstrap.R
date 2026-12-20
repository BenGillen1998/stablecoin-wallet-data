#!/usr/bin/env Rscript
# Rscript ob_bootstrap.R DIRECT_REPS OUT TASK N_TASKS
# Fits only raw-response OB; shares the certified TP_IDS and wallet draws.
a<-commandArgs(TRUE);if(length(a)!=4L)stop("Use DIRECT_REPS OUT TASK N_TASKS")
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"checks_common.R"));load_libs();raw<-load_raw();H<-raw$H;P<-raw$P
DIRECT<-a[1];OUT<-a[2];task<-as.integer(a[3]);nt<-as.integer(a[4]);must(task>=1L&&task<=nt&&nt<=length(TP_IDS),"Invalid task")
dir.create(file.path(OUT,"reps"),recursive=TRUE,showWarnings=FALSE)
scripts<-vapply(c(file.path(HERE,c("ob_bootstrap.R","checks_common.R")),file.path(LIB,names(LIB_PINS))),file_md5,"")
input_hash<-file_md5(RAW_PANEL)
for(r in TP_IDS[seq.int(task,length(TP_IDS),by=nt)]){
  dest<-file.path(OUT,"reps",sprintf("rep_%05d.rds",r));seed<-20260915L+r
  if(file.exists(dest)){v<-readRDS(dest);must(isTRUE(v$ok)&&identical(v$seed,seed)&&identical(v$script_md5,scripts)&&identical(v$input_md5,input_hash),"Stale or failed existing draw");next}
  t0<-proc.time()[["elapsed"]];set.seed(seed);S<-resample_wallets(H)
  src<-file.path(DIRECT,sprintf("rep_%05d.rds",r));dr<-readRDS(src)
  must(identical(dr$seed,seed)&&isTRUE(dr$ok)&&identical(as.integer(S$source_row),as.integer(dr$sample_rows)),paste("Source-row draw mismatch",r))
  fr<-tp_frames(S,P$keys,P$eps,P$centre,P$events,P$bases);d<-fr$all
  must(identical(as.numeric(d$value),as.numeric(S$M_S_raw[S$H_S==1L])),"Resampled response was recoded")
  f<-ob_fit(d,P$bases);v<-list(rep_id=r,seed=seed,ok=!is.null(f$fit),attempts=f$attempts,script_md5=scripts,input_md5=input_hash,source_rows_md5=file_md5(src),n_active=nrow(d))
  if(v$ok){s<-ob_snapshot(f$fit);v$eta_gap<-tp_check_eta(f$fit,s,d,FALSE);v$ob<-s;v$std_ob<-ob_std(d,s,ob_marg(s))
    e<-tp_eta(s,tp_design(d,FALSE),d$wallet_episode);v$conditional<-c(mean_I=mean(ob_mean(e,s$psi,s$phi)),balanced=mean(ob_lt(e,s$psi,s$phi)),offsetting=mean(plogis(e-s$psi[1],lower.tail=FALSE)),one_sided=mean(plogis(e-s$psi[2])))
    must(all(is.finite(as.matrix(v$std_ob[setdiff(names(v$std_ob),"category")]))),"Nonfinite standardized OB predictions")}
  v$seconds<-proc.time()[["elapsed"]]-t0;tmp<-paste0(dest,".tmp");saveRDS(v,tmp);must(file.rename(tmp,dest),"Output rename failed")
  cat("DRAW",r,"ok",v$ok,"seconds",v$seconds,"\n");flush.console();must(v$ok,paste("OB draw failed; retain and retry same draw",r));rm(v,dr,S,fr,d,f);gc()
}
cat("WORKER_COMPLETE\n")
