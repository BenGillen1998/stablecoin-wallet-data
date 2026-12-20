#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Paired fixed-target deletion samples. Never discard, replace, or unpair a draw.
a<-commandArgs(TRUE);stopifnot(length(a)==5);PREP<-a[1];mode<-a[2];first<-as.integer(a[3]);last<-as.integer(a[4]);OUT<-a[5]
hash<-function(p)unname(tools::md5sum(p));gate<-function(x,s){if(!isTRUE(x))stop(s);cat('PASS',s,'\n')}
z<-grep('^--file=',commandArgs(FALSE),value=TRUE);HERE<-dirname(normalizePath(sub('^--file=','',z[1])))
core<-sc_path('code','immediate_departure_20261123/model_v2/core.R');source(core)
man<-read.csv(file.path(PREP,'output_manifest.csv'),colClasses='character');pf<-file.path(PREP,'prepared.rds')
gate(hash(pf)==man$md5[man$file=='prepared.rds'],'prepared state pin');A<-readRDS(pf);Z<-A$Z
gate(hash(core)==A$core_md5,'unchanged zero estimator');code<-hash(file.path(HERE,'exclusions.R'))
save_new<-function(x,p){dir.create(dirname(p),recursive=TRUE,showWarnings=FALSE);if(file.exists(p))stop('Refusing overwrite ',p)
 t<-paste0(p,'.tmp-',Sys.getpid());saveRDS(x,t,compress=FALSE);gate(file.rename(t,p),'atomic save')}
wr<-function(d,n)write.csv(d,file.path(OUT,n),row.names=FALSE)
target_names<-c('defi_top3','bridge_top2');rules<-c('FIFO_BASE','OLDER_TX')
one<-function(r){dest<-file.path(OUT,'reps',sprintf('rep_%04d.rds',r));m<-Z$multiplicities[,r]
  if(file.exists(dest)){x<-readRDS(dest);gate(isTRUE(x$ok)&&x$r==r&&x$prepared_md5==hash(pf)&&x$code_md5==code&&identical(x$m,m),'existing exact draw valid');return(x$seconds)}
  t0<-proc.time()[['elapsed']];fits<-list()
  for(rule in rules)for(target in target_names)for(arm in c('before','after')){
    mt<-m;mt[Z$wallets%in%A$targets[[target]]]<-if(arm=='before')1L else 0L
    f<-tryCatch(zi_fit(A$cells[[rule]],mt,Z$wallets,Z$roles,Z$tokens,Z$sp4),error=function(e)e)
    if(inherits(f,'error')){save_new(list(ok=FALSE,r=r,rule=rule,target=target,arm=arm,why=conditionMessage(f),m=m,m_fit=mt,
      prepared_md5=hash(pf),code_md5=code),paste0(dest,'.failure.rds'));stop(conditionMessage(f))}
    f$reference<-NULL;fits[[paste(rule,target,arm,sep=':')]]<-f
  }
  x<-list(ok=TRUE,r=r,seed=Z$seed+r,m=m,fits=fits,prepared_md5=hash(pf),code_md5=code,core_md5=A$core_md5,
    target_wallets=A$targets[target_names],seconds=proc.time()[['elapsed']]-t0)
  save_new(x,dest);cat('ACCEPTED draw',r,'seconds',x$seconds,'\n');x$seconds
}
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
pilot_ids<-c(1L,110L,113L,333L,374L)
if(mode%in%c('pilot','bootstrap')){
  ids<-if(mode=='pilot')pilot_ids else seq.int(first,last);gate(all(ids%in%1:500),'valid prescribed draw IDs')
  if(mode=='bootstrap'){
    p<-readRDS(file.path(OUT,'pilot_acceptance.rds'))
    gate(isTRUE(p$ok)&&p$prepared_md5==hash(pf)&&p$code_md5==code&&identical(p$ids,pilot_ids),'accepted same-code pilot')
  }
  n<-as.integer(Sys.getenv('WORKERS','1'));gate(n>=1&&n<=as.integer(Sys.getenv('SLURM_CPUS_PER_TASK','1')),'allocated parallel workers')
  seconds<-parallel::mclapply(ids,one,mc.cores=n,mc.preschedule=FALSE)
  gate(all(vapply(seconds,function(x)is.numeric(x)&&length(x)==1,TRUE)),'all requested samples accepted')
  if(mode=='pilot'){
    save_new(list(ok=TRUE,ids=pilot_ids,prepared_md5=hash(pf),code_md5=code,seconds=unlist(seconds)),file.path(OUT,'pilot_acceptance.rds'))
    wr(data.frame(draw=pilot_ids,seconds=unlist(seconds),fits_per_draw=8L),'pilot_timing.csv')
  }
}else if(mode=='merge'){
  files<-file.path('reps',sprintf('rep_%04d.rds',1:500));gate(all(file.exists(file.path(OUT,files))),'all 500 original samples present')
  ans<-lapply(1:500,function(r){x<-readRDS(file.path(OUT,files[r]));gate(isTRUE(x$ok)&&x$r==r&&x$prepared_md5==hash(pf)&&x$code_md5==code&&identical(x$m,Z$multiplicities[,r]),paste('draw provenance',r));x})
  rows<-list();j<-0L
  for(r in 1:500)for(rule in rules)for(target in target_names)for(arm in c('before','after')){
    f<-ans[[r]]$fits[[paste(rule,target,arm,sep=':')]];j<-j+1L
    rows[[j]]<-data.frame(draw=r,rule=rule,target=target,arm=arm,category=Z$roles,probability=unname(f$shares[Z$roles]),
      calibration_error=max(abs(f$calibration$observed-f$calibration$fitted)),gradient=f$fit$gradient,
      newton_correction=f$fit$newton_correction,pure_categories=paste(c(f$pure_zero_categories,f$pure_one_categories),collapse=';'))
  }
  D<-do.call(rbind,rows);wr(D,'zero_deletion_draws.csv');s<-list();j<-0L
  for(rule in rules)for(target in target_names)for(g in Z$roles){
    b<-D$probability[D$rule==rule&D$target==target&D$category==g&D$arm=='before']
    f<-D$probability[D$rule==rule&D$target==target&D$category==g&D$arm=='after'];gate(length(b)==500&&length(f)==500,'paired 500 category levels')
    bp<-A$points[[paste(rule,'baseline',sep=':')]]$shares[g];fp<-A$points[[paste(rule,target,sep=':')]]$shares[g]
    ci<-quantile(f,c(.025,.975),type=7);bc<-quantile(b,c(.025,.975),type=7);dc<-quantile(f-b,c(.025,.975),type=7);j<-j+1L
    s[[j]]<-data.frame(rule=rule,target=target,category=g,before=bp,after=fp,before_lower=bc[1],before_upper=bc[2],after_lower=ci[1],after_upper=ci[2],
      change=fp-bp,change_lower=dc[1],change_upper=dc[2],draws=500L,coverage='pointwise 95% percentile; paired fixed-target deletion')
  }
  wr(do.call(rbind,s),'zero_deletion_intervals.csv');wr(data.frame(file=files,md5=hash(file.path(OUT,files))),'source_draw_manifest.csv')
  writeLines(c('Target addresses fixed at the accepted transaction-first positive-duration targets.',
    'Other wallets have the original category-stratified multiplicities. Target wallets have multiplicity 1 before and 0 after.',
    'Each fit standardizes over its own resampled pooled token/arrival-week eligible-dollar reference.',
    'Intervals are pointwise percentile, conditional on the fixed named deletions. No sample replaced or discarded.'),file.path(OUT,'interpretation.txt'))
  files<-c('zero_deletion_draws.csv','zero_deletion_intervals.csv','source_draw_manifest.csv','interpretation.txt','pilot_timing.csv','pilot_acceptance.rds')
  wr(data.frame(file=files,md5=hash(file.path(OUT,files))),'output_manifest.csv');writeLines('COMPLETE',file.path(OUT,'COMPLETE'))
}else stop('Unknown mode')
