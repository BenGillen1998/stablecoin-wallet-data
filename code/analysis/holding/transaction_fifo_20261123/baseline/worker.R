#!/usr/bin/env Rscript
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE)
if(length(a)<2L)stop('Usage: Rscript worker.R OUTPUT_DIRECTORY pilot | START END')
OUT<-normalizePath(a[1],mustWork=TRUE);P<-tf_load(OUT)
pilot<-identical(a[2],'pilot')
ids<-if(pilot)c(1L,113L,333L,374L) else {
  if(length(a)!=3L)stop('START END required')
  start<-as.integer(a[2]);end<-as.integer(a[3])
  tf_gate('valid closed ID range',!is.na(start)&&!is.na(end)&&start>=1&&end<=500&&start<=end)
  seq.int(start,end)
}
if(!pilot){p<-readRDS(file.path(OUT,'pilot.rds'))
  tf_gate('same-source accepted pilot required before production',isTRUE(p$ok)&&identical(p$code_md5,P$code_md5)&&
    identical(p$input_md5,setNames(P$inputs$md5,P$inputs$name))&&identical(p$ids,c(1L,113L,333L,374L)))}
ok<-logical(length(ids))
for(j in seq_along(ids)){
  r<-ids[j];f<-file.path(OUT,'reps',sprintf('rep_%05d.rds',r))
  if(file.exists(f)){
    x<-readRDS(f)
    tf_gate(paste('existing draw provenance',r),identical(x$r,r)&&identical(x$seed,as.integer(P$ref$seed+r))&&
      identical(x$code_md5,P$code_md5)&&identical(x$input_md5,setNames(P$inputs$md5,P$inputs$name))&&
      identical(x$multiplicities,P$multiplicities[,as.character(r)]))
  }else{x<-tf_new_rep(P,r);tf_save(x,f)}
  ok[j]<-isTRUE(x$ok);cat('DRAW',r,if(ok[j])'accepted'else'FAILED',x$seconds,'seconds\n')
}
if(pilot){tf_gate('all four pilot fits accepted',all(ok))
  p<-list(ok=TRUE,ids=ids,code_md5=P$code_md5,input_md5=setNames(P$inputs$md5,P$inputs$name))
  if(!file.exists(file.path(OUT,'pilot.rds')))tf_save(p,file.path(OUT,'pilot.rds'))}
tf_gate('all requested draws accepted; failed samples are retained, never replaced',all(ok))
