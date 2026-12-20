#!/usr/bin/env Rscript
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE)
if(length(a)!=5)stop('Usage: Rscript worker.R PREPARED_DIR family|deletion|pilot START END OUTPUT_ROOT')
Q<-su_load(a[1]);Q$prepared_md5<-su_hash(file.path(a[1],'supplemental.rds'));S<-Q$P$S
mode<-a[2];start<-as.integer(a[3]);end<-as.integer(a[4]);OUT<-a[5]
su_gate('ascending finite integer draw range',!is.na(start)&&!is.na(end)&&start<=end&&as.numeric(a[3])==start&&as.numeric(a[4])==end)
ids<-seq.int(start,end)
su_gate('valid mode',mode%in%c('family','deletion','pilot'))
su_gate('valid draw range',length(ids)>0&&all(ids%in%if(mode=='family')1:2000 else 1:500))
if(mode!='pilot'){
  pg<-readRDS(file.path(OUT,'pilot','acceptance.rds'))
  su_gate('accepted same-source paired pilot',identical(pg$code_md5,Q$code_md5)&&pg$prepared_md5==Q$prepared_md5&&isTRUE(pg$ok))
}
run<-function(r,kind){m<-if(kind=='family')su_m(S,r,20261104) else Q$P$multiplicities[,as.character(r)]
  if(kind=='deletion')su_gate('deletion seed reproduces original multiplicities',identical(as.integer(m),as.integer(su_m(S,r,20260908))))
  if(kind=='family')ans<-paired_draw_cu(S,Q$B,m,Q$point) else {
    fits<-lapply(names(Q$targets),function(n){target<-S$wallets%in%Q$targets[[n]];before<-after<-m;before[target]<-1L;after[target]<-0L
      b<-fit_exact_retry(S,before,Q$P$point);f<-fit_exact_retry(S,after,Q$deletion_points[[n]])
      list(before=b,after=f,ok=su_accept(b)&&su_accept(f))});names(fits)<-names(Q$targets)
    ans<-list(fits=fits,ok=all(vapply(fits,function(x)isTRUE(x$ok),TRUE)))
  }
  if(kind=='family')ans$ok<-isTRUE(ans$ok)&&all(vapply(ans$fits,su_accept,TRUE))
  su_pin(ans,Q,r,kind,m)
}
if(mode=='pilot'){
  su_gate('pilot IDs fixed at 1:3',identical(ids,1:3));d<-su_out(file.path(OUT,'pilot'))
  out<-list();for(kind in c('family','deletion'))for(r in ids){x<-run(r,kind);out[[paste(kind,r)]]<-x
    su_save(x,file.path(d,sprintf('%s_%04d.rds',kind,r)));su_gate(paste('pilot',kind,r),isTRUE(x$ok))}
  su_save(list(ok=TRUE,ids=ids,code_md5=Q$code_md5,prepared_md5=Q$prepared_md5),file.path(d,'acceptance.rds'))
} else for(r in ids){f<-file.path(OUT,mode,sprintf('rep_%04d.rds',r));if(file.exists(f))stop('Draw already exists: ',f)
  x<-run(r,mode);su_save(x,f);su_gate(paste(mode,'draw',r),isTRUE(x$ok))}
cat('WORKER COMPLETE; no sample replacement\n')
