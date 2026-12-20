# Release-only path bootstrap; statistical expressions below are unchanged.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)[1])
  d <- dirname(normalizePath(f, winslash="/", mustWork=TRUE))
  while (!file.exists(file.path(d, "portable_paths.R"))) {
    parent <- dirname(d)
    if (identical(parent,d)) stop("Cannot locate weekly/portable_paths.R")
    d <- parent
  }
  sys.source(file.path(d,"portable_paths.R"), .GlobalEnv)
})
#!/usr/bin/env Rscript
# MANIFEST EXTENDED_ROOT NEW_OUT
a<-commandArgs(TRUE);stopifnot(length(a)==3)
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"checks_common.R"));load_libs()
man<-read.csv(a[1],colClasses="character");stopifnot(nrow(man)==20);new_out(a[3])
RNGkind("Mersenne-Twister","Inversion","Rejection")
families<-c("LN","OB","B1","G1");scores<-c("period_lpd","point_lpd","brier_near")
points<-pairs<-folds<-list();drawsout<-list();binding<-list()
for(enc in c("raw","recoded")){
 set.seed(20261106L)
 for(sch in c("wallet","block")){
  allr<-allp<-list()
  for(f in 1:5){
   mr<-man[man$encoding==enc&man$scheme==sch&man$fold==as.character(f),];stopifnot(nrow(mr)==1);pin(mr$path,mr$md5);old<-readRDS(mr$path)
   folder<-file.path(a[2],paste(enc,sch,f,sep="_"));stopifnot(file.exists(file.path(folder,"COMPLETE")))
   xp<-file.path(folder,"result.rds");z<-readRDS(xp)
   stopifnot(z$encoding==enc,z$scheme==sch,z$fold==f,z$reference_md5==mr$md5,max(z$reproduction)<1e-7)
   prov<-read.csv(file.path(folder,"provenance.csv"),colClasses="character")
   for(nm in c("core.R","worker.R")){j<-which(basename(prov$path)==nm);stopifnot(length(j)==1,prov$md5[j]==file_md5(file.path(HERE,nm)))}
   for(tag in c("B1","G1"))stopifnot(fit_verdict(z$fits[[tag]]$health)$ok,all(z$quadrature[[tag]]<1e-4))
   for(tag in families){
    if(tag%in%c("LN","OB")){suf<-if(tag=="LN")"tp"else"ob";rr<-old$rows;pp<-old$periods
     rr<-data.frame(rid=rr$rid,base=rr$base,role=rr$role,value=rr$I,period=rr$period,lt=rr[[paste0("lt_",suf)]],lpd=rr[[paste0("lpd_",suf)]])
     pp<-data.frame(base=pp$base,role=pp$role,period=pp$period,n_te=pp$n_te,lpd=pp[[paste0("lpd_",suf)]])
    }else{rr<-z$rows[z$rows$family==tag,c("rid","base","role","value","period","lt","lpd")];pp<-z$periods[z$periods$family==tag,c("base","role","period","n_te","lpd")]}
    stopifnot(identical(as.numeric(rr$rid),as.numeric(old$rows$rid)),identical(as.numeric(rr$value),as.numeric(old$rows$I)),nrow(rr)==old$n_test,all(is.finite(rr$lpd)),all(is.finite(pp$lpd)),sum(pp$n_te)==nrow(rr))
    rr$family<-pp$family<-tag;rr$fold<-pp$fold<-f;allr[[length(allr)+1L]]<-rr;allp[[length(allp)+1L]]<-pp
    folds[[length(folds)+1L]]<-data.frame(encoding=enc,scheme=sch,fold=f,family=tag,weeks=nrow(rr),period_lpd=sum(pp$lpd)/nrow(rr),point_lpd=mean(rr$lpd),brier_near=mean((rr$lt-(rr$value<.1))^2))
   }
   binding[[length(binding)+1L]]<-data.frame(encoding=enc,scheme=sch,fold=f,source=mr$path,source_md5=mr$md5,new_result=xp,new_md5=file_md5(xp))
  }
  rows<-do.call(rbind,allr);periods<-do.call(rbind,allp);ref<-rows[rows$family=="LN",];stopifnot(nrow(ref)==49617,!anyDuplicated(ref$rid))
  wl<-sort(unique(ref$base));rl<-ref$role[match(wl,ref$base)];ix<-match(ref$base,wl);nw<-tabulate(ix,length(wl))
  bs<-replicate(2000L,unlist(lapply(split(seq_along(wl),rl),function(g)g[sample.int(length(g),length(g),replace=TRUE)]),use.names=FALSE))
  vals<-array(NA_real_,c(length(wl),4,3),dimnames=list(wl,families,scores))
  for(tag in families){rr<-rows[rows$family==tag,];rr<-rr[match(ref$rid,rr$rid),];pp<-periods[periods$family==tag,]
   stopifnot(identical(rr$base,ref$base),identical(rr$value,ref$value))
   vals[,tag,"period_lpd"]<-as.numeric(rowsum(pp$lpd,factor(match(pp$base,wl),levels=seq_along(wl))))
   vals[,tag,"point_lpd"]<-as.numeric(rowsum(rr$lpd,factor(ix,levels=seq_along(wl))))
   vals[,tag,"brier_near"]<-as.numeric(rowsum((rr$lt-(rr$value<.1))^2,factor(ix,levels=seq_along(wl))))
  }
  stopifnot(all(is.finite(vals)))
  for(score in scores){
   mat<-sapply(families,function(tag)apply(bs,2,function(k)sum(vals[k,tag,score])/sum(nw[k])))
   for(tag in families)points[[length(points)+1L]]<-data.frame(encoding=enc,scheme=sch,score=score,family=tag,estimate=sum(vals[,tag,score])/sum(nw),better=if(score=="brier_near")"lower"else"higher",weeks=sum(nw))
   for(cmp in combn(families,2,simplify=FALSE)){
    b<-mat[,cmp[1]]-mat[,cmp[2]];ci<-quantile(b,c(.025,.975),type=7,names=FALSE);h<-sum(vals[,cmp[1],score]-vals[,cmp[2],score])/sum(nw)
    pairs[[length(pairs)+1L]]<-data.frame(encoding=enc,scheme=sch,score=score,first=cmp[1],second=cmp[2],difference=h,lower=ci[1],upper=ci[2],n_draws=2000L,coverage="pointwise; fixed folds and fits")
   }
   drawsout[[paste(enc,sch,score,sep="::")]]<-mat
  }
 }
}
point<-do.call(rbind,points);pair<-do.call(rbind,pairs)
# Original LN/OB score and 2000-draw inference must remain exactly reproduced.
pin(weekly_data("no_epsilon_rerun_20261123/checks_merged/cv/cv_scores.csv"), "3708e6ca636faf6dd2b4fa41cfbeab1b")
pin(weekly_archive("code/no_epsilon_rerun_20261123/checks_merge/reference/t05_cv_scores.csv"), "3854fc22794be5edb0e2b726b865853a")
rawold<-read.csv(weekly_data("no_epsilon_rerun_20261123/checks_merged/cv/cv_scores.csv"))
recold<-read.csv(weekly_archive("code/no_epsilon_rerun_20261123/checks_merge/reference/t05_cv_scores.csv"),comment.char="#")
for(enc in c("raw","recoded")){old<-if(enc=="raw")rawold else recold
 for(sch in c("wallet","block"))for(sc in scores){z<-old[old$scheme==sch&old$score==sc,];n<-pair[pair$encoding==enc&pair$scheme==sch&pair$score==sc&pair$first=="LN"&pair$second=="OB",];stopifnot(nrow(z)==1,nrow(n)==1,max(abs(c(n$difference-z$tp_minus_ob_per_week,n$lower-z$pct_lo,n$upper-z$pct_hi)))<1e-9)}
}
write.csv(point,file.path(a[3],"scores.csv"),row.names=FALSE);write.csv(pair,file.path(a[3],"pairwise_score_differences.csv"),row.names=FALSE);write.csv(do.call(rbind,folds),file.path(a[3],"fold_scores.csv"),row.names=FALSE);write.csv(do.call(rbind,binding),file.path(a[3],"source_manifest.csv"),row.names=FALSE)
saveRDS(drawsout,file.path(a[3],"score_draws.rds"));writeLines(c("All20folds and40newinteriorfits accepted; original LN/OB point and bootstrap outputs reproduced.","Four-family comparisons added after inspecting raw-response calibration; exploratory, with pointwise intervals.","Primary period-joint predictive log score, secondary pointwise log score, and balanced-probability Brier score use common frozen folds.","Two encodings use different response definitions; compare families within encoding, not raw log-score levels across encodings."),file.path(a[3],"README.txt"));writeLines("COMPLETE",file.path(a[3],"COMPLETE"))
