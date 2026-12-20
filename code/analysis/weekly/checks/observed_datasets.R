#!/usr/bin/env Rscript
# Recompute the observed Table3 rows under raw imbalance; preserve every roster.
# Rscript observed_datasets.R PANEL_MANIFEST.csv OUT
a<-commandArgs(TRUE);if(length(a)!=2L)stop("Use PANEL_MANIFEST.csv OUT")
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"checks_common.R"));load_libs();OUT<-a[2];new_out(OUT)
base<-load_raw();cfg<-read.csv(a[1],stringsAsFactors=FALSE);arms<-c("baseline","band_1001_10000","sc_count","mixed_ranksum","sc_usd","no_threshold")
must(all(arms%in%cfg$arm)&&!anyDuplicated(cfg$arm),"Manifest arms missing or duplicated")
rows<-list();counts<-list();audit<-list()
for(arm in arms){z<-cfg[cfg$arm==arm,];pin(z$path,z$md5);H<-readRDS(z$path)
  must(nrow(H)==z$n&&sum(H$H_S==1)==z$active,"Manifest counts changed")
  act<-H$H_S==1L;must(all(is.finite(H$M_S_raw[act]))&&all(H$M_S_raw[act]>=0&H$M_S_raw[act]<=1),paste("Raw response unavailable",arm))
  for(q in if(arm=="baseline")c(.05,.1,.2)else .1)for(g in c(T5_GROUPS,"All")){
    ix<-act&(if(g=="All")rep(TRUE,nrow(H))else as.character(H$role)==g)
    rows[[length(rows)+1L]]<-data.frame(arm=arm,threshold=q,category=g,n=sum(ix),balanced_n=sum(H$M_S_raw[ix]<q),share_pct=100*mean(H$M_S_raw[ix]<q),zero_n=sum(H$M_S_raw[ix]==0),one_n=sum(H$M_S_raw[ix]==1),recoded_share_pct=100*mean(H$M_S[ix]<q))}
  # Wallet totals permit the existing within-category bootstrap without panel reloads.
  dd<-data.frame(wallet=as.character(H$base[act]),category=as.character(H$role[act]),active=1L,balanced=as.integer(H$M_S_raw[act]<.1))
  v<-aggregate(dd[c("active","balanced")],dd[c("wallet","category")],sum);v$arm<-arm;counts[[arm]]<-v
  audit[[arm]]<-data.frame(arm=arm,path=z$path,md5=z$md5,rows=nrow(H),wallets=length(unique(H$base)),active=sum(act),raw_zero=sum(H$M_S_raw[act]==0),raw_one=sum(H$M_S_raw[act]==1))
}
write.csv(do.call(rbind,rows),file.path(OUT,"observed_table3_raw.csv"),row.names=FALSE)
write.csv(do.call(rbind,counts),file.path(OUT,"wallet_counts_raw.csv"),row.names=FALSE)
write.csv(do.call(rbind,audit),file.path(OUT,"dataset_provenance.csv"),row.names=FALSE)
write_provenance(OUT,c(manifest=a[1],worker=file.path(HERE,"observed_datasets.R"),common=file.path(HERE,"checks_common.R")))
writeLines("COMPLETE: observed raw-imbalance shares; no model fits or intervals",file.path(OUT,"COMPLETE"))
