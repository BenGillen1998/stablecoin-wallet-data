#!/usr/bin/env Rscript
# ENCODING(raw|recoded) SCHEME FOLD INPUT_MANIFEST OUTPUT
a<-commandArgs(TRUE);stopifnot(length(a)==5)
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"checks_common.R"));load_libs();source(file.path(HERE,"core.R"))
encoding<-a[1];scheme<-a[2];fold<-as.numeric(a[3]);stopifnot(encoding%in%c("raw","recoded"),scheme%in%c("wallet","block"),fold%in%1:5)
man<-read.csv(a[4],colClasses="character");rr<-man[man$encoding==encoding&man$scheme==scheme&man$fold==as.character(fold),];stopifnot(nrow(rr)==1)
pin(rr$path,rr$md5);old<-readRDS(rr$path);stopifnot(old$scheme==scheme,old$fold==fold)
new_out(a[5]);raw<-load_raw();P<-raw$P;H<-if(encoding=="raw")raw$H else raw$H0
fr<-tp_frames(H,P$keys,P$eps,P$centre,P$events,P$bases);d<-fr$all;d$rid<-d$source_row;d$base<-H$base[match(d$source_row,H$source_row)]
# Reproduce exact original fold assignments; source outcome and held-out row checks below certify this choice.
set.seed(T5_SEED)
if(scheme=="wallet"){w<-unique(d[,c("base","role")]);w<-w[order(w$base),];w$fold<-NA_integer_;for(g in levels(w$role)){k<-which(w$role==g);w$fold[k]<-sample(rep_len(1:5,length(k)))};d$fold<-w$fold[match(d$base,w$base)]
}else{first<-tapply(d$t_num,as.character(d$wallet_episode),min);b<-paste(as.character(d$wallet_episode),(d$t_num-first[as.character(d$wallet_episode)])%/%8L);u<-sort(unique(b));fu<-sample(rep_len(1:5,length(u)));d$fold<-fu[match(b,u)]}
te<-d$fold==fold;stopifnot(identical(as.numeric(d$rid[te]),as.numeric(old$rows$rid)),identical(as.numeric(d$value[te]),as.numeric(old$rows$I)),nrow(d[!te,])==old$n_train)
for(k in c("Z0","Z1","LN"))stopifnot(fit_verdict(old$fits[[k]]$health)$ok)
# Before any new fit, reproduce the certified LN prediction and primary joint score using the generalized scorer.
ref<-cx_score(d,te,old$fits,"LN")
err<-c(lt=max(abs(ref$rows$lt-old$rows$lt_tp)),P0=max(abs(ref$rows$P0-old$rows$P0_tp)),P1=max(abs(ref$rows$P1-old$rows$P1_tp)),lpd=max(abs(ref$rows$lpd-old$rows$lpd_tp)),joint=max(abs(ref$periods$lpd-old$periods$lpd_tp[match(ref$periods$period,old$periods$period)])))
stopifnot(all(is.finite(err)),max(err)<1e-7);write.csv(data.frame(quantity=names(err),error=err),file.path(a[5],"ln_reproduction.csv"),row.names=FALSE)
dt<-d[!te,,drop=FALSE];dt$wallet_episode<-droplevels(dt$wallet_episode);d1<-dt[dt$value>0,,drop=FALSE];d1$wallet_episode<-droplevels(d1$wallet_episode);d1$z1<-as.integer(d1$value==1)
di<-dt[dt$value>0&dt$value<1,,drop=FALSE];di$wallet_episode<-droplevels(di$wallet_episode);di$ly<-qlogis(di$value);di$odds<-di$value/(1-di$value)
frt<-list(all=dt,d1=d1,di=di);fits<-old$fits;results<-list()
for(tag in c("B1","G1")){
 t0<-proc.time()[["elapsed"]];f<-tp_fit(tag,frt,P$bases,FALSE);saveRDS(f$attempts,file.path(a[5],paste0(tag,"_attempts.rds")));stopifnot(!is.null(f$fit))
 fits[[tag]]<-tp_snapshot(f$fit);fits[[tag]]$seconds<-proc.time()[["elapsed"]]-t0;tp_check_eta(f$fit,fits[[tag]],frt$di,FALSE);rm(f);gc()
 saveRDS(fits[[tag]],file.path(a[5],paste0(tag,"_snapshot.rds")))
 z<-cx_score(d,te,fits,tag);z$rows$family<-tag;z$periods$family<-tag;results[[tag]]<-z
 # Grid refinement is a numerical accuracy check, never a model-selection rule.
 fine<-cx_score(d,te,fits,tag,step=.01)
 delta<-c(balanced=max(abs(z$rows$lt-fine$rows$lt)),joint_score=abs(sum(z$periods$lpd-fine$periods$lpd)/nrow(z$rows)))
 stopifnot(all(is.finite(delta)),delta[1]<1e-4,delta[2]<1e-4)
 results[[tag]]$quadrature_delta<-delta
 cat(tag,"FIT_SECONDS",fits[[tag]]$seconds,"GRID_ERROR",delta,"\n");flush.console()
}
rrr<-do.call(rbind,lapply(results,`[[`,"rows"));ppp<-do.call(rbind,lapply(results,`[[`,"periods"))
rrr$encoding<-encoding;rrr$scheme<-scheme;rrr$fold<-fold;ppp$encoding<-encoding;ppp$scheme<-scheme;ppp$fold<-fold
write.csv(rrr,file.path(a[5],"rows.csv"),row.names=FALSE);write.csv(ppp,file.path(a[5],"periods.csv"),row.names=FALSE)
saveRDS(list(encoding=encoding,scheme=scheme,fold=fold,rows=rrr,periods=ppp,fits=fits[c("B1","G1")],reference_md5=rr$md5,reproduction=err,quadrature=lapply(results,`[[`,"quadrature_delta")),file.path(a[5],"result.rds"))
write_provenance(a[5],c(reference=rr$path,manifest=a[4],core=file.path(HERE,"core.R"),worker=file.path(HERE,"worker.R")))
writeLines("COMPLETE: two interior fits; certified fold and endpoint reuse",file.path(a[5],"COMPLETE"))
