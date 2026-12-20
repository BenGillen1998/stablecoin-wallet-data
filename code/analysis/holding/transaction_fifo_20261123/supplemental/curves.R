#!/usr/bin/env Rscript
# Same 2%-binned dollar-weighted KM and histogram definitions as the paper.
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE);if(length(a)!=2)stop('Usage: Rscript curves.R SUPPLEMENTAL_PREPARED NEW_OUTPUT')
Q<-su_load(a[1]);P<-Q$P;S<-P$S;OUT<-su_out(a[2]);B<-Q$B
su_gate('bin files retain accepted hashes',all(su_hash(file.path(Q$bin_dir,Q$bin_manifest$file))==Q$bin_manifest$md5))
suppressMessages({library(DBI);library(duckdb)})
con<-dbConnect(duckdb::duckdb());dbExecute(con,'SET threads=1')
dbExecute(con,"SET memory_limit='6GB'");dbExecute(con,'SET preserve_insertion_order=false')
tmp<-Sys.getenv('DUCK_TMP');if(!nzchar(tmp))stop('Set DUCK_TMP to this job\'s scratch directory')
dir.create(tmp,recursive=TRUE,showWarnings=FALSE);dbExecute(con,sprintf("SET temp_directory='%s'",gsub("'","''",tmp,fixed=TRUE)))
BN<-dbGetQuery(con,sprintf("SELECT * FROM read_parquet('%s')",file.path(Q$bin_dir,'agg_binned.parquet')))
BN$status<-as.integer(BN$status)==1L;BN$t_h<-exp(BN$ybin*.02)
groups<-c(sort(unique(S$cells$role)),'ALL');T<-rep_tables(S,rep(1,length(S$wallets)))
D<-descriptives(S,rep(1,length(S$wallets)));grid<-exp(seq(log(1/60),log(max(BN$t_h)),length.out=321))
km_of<-function(d){x<-aggregate(list(ex=ifelse(d$status,d$dollars,0),ce=ifelse(d$status,0,d$dollars)),list(ybin=d$ybin),sum)
  x<-x[order(x$ybin),];x$t<-exp(x$ybin*.02);x$at_risk<-rev(cumsum(rev(x$ex+x$ce)));x$S<-cumprod(1-x$ex/x$at_risk);x}
fits<-Q$point$fits
lp<-lapply(fits,function(f){b<-f$coef;b[is.na(b)]<-0;drop(S$X4%*%b)})
K<-list();H<-list();DS<-list();FH<-list()
BN$l10<-BN$ybin*.02/log(10);br<-seq(floor(min(BN$l10)*10)/10,ceiling(max(BN$l10)*10)/10+.1,by=.1)
wq<-function(x,w){o<-order(x);x[o][which(cumsum(w[o])>=.5*sum(w))[1]]}
for(g in groups){d<-if(g=='ALL')BN else BN[BN$role==g,];k<-km_of(d);j<-findInterval(grid,k$t)
  keep<-if(g=='ALL')rep(TRUE,nrow(S$cells)) else S$cells$role==g;u<-T$U[keep]
  avg<-function(n,h){f<-fits[[n]];dist<-if(n=='baseline')'lognormal' else n
    sum(u*(1-cdf_family(h,lp[[n]][keep],f$sigma,dist)))/sum(u)}
  K[[g]]<-data.frame(group=g,t_hours=grid,at_risk_usd=vapply(grid,function(h)sum(k$ex[k$t>=h]+k$ce[k$t>=h]),0),
    departing_usd_in_interval=diff(c(0,vapply(grid,function(h)sum(k$ex[k$t<=h]),0))),
    S_KM=ifelse(j==0,1,k$S[pmax(j,1)]),S_lognormal=vapply(grid,function(h)avg('baseline',h),0),
    fit_usd=sum(u),S_loglogistic=vapply(grid,function(h)avg('loglogistic',h),0))
  b<-findInterval(d$l10,br);hh<-aggregate(list(completed_usd=ifelse(d$status,d$dollars,0),censored_usd=ifelse(d$status,0,d$dollars),
    completed_pieces=ifelse(d$status,d$n,0),censored_pieces=ifelse(d$status,0,d$n)),list(bin=b),sum)
  H[[g]]<-data.frame(group=g,log10_hours_lo=br[hh$bin],log10_hours_hi=br[hh$bin+1],hh[,-1])
  dc<-d[d$status,];DS[[g]]<-data.frame(group=g,completed_usd=sum(dc$dollars),censored_usd=sum(d$dollars[!d$status]),
    median_completed_hours=wq(dc$t_h,dc$dollars))
}
wr<-function(x,n)write.csv(x,file.path(OUT,paste0(n,'.csv')),row.names=FALSE)
wr(do.call(rbind,K),'km_vs_fitted_survivor');wr(do.call(rbind,H),'duration_histogram_log10');wr(do.call(rbind,DS),'positive_duration_summaries')
timing<-do.call(rbind,lapply(S$roles,function(g){i<-S$WA$role==g
  label<-switch(g,'Centralized exchange'='Centralised exchange','DeFi protocol'='DeFi/token contracts','Other (labeled)'='Other identified',g)
  data.frame(wallet_role=label,inflow_usd_billion=sum(S$WA$eligible[i]+S$WA$anomalous[i])/1e9,
    within_24h_pct_all_inflow=100*D$d_adopted[g,'num_86400'],within_7days_pct_all_inflow=100*D$d_adopted[g,'num_604800'],
    source='Transaction-first FIFO (OLDER_TX); accepted current primary aggregates')}))
wr(timing,'role-timing')
for(n in c('baseline','lognormal_binned',CU_FAMILIES)){f<-if(n=='lognormal_binned')Q$binned_lognormal else fits[[n]]
  dist<-if(n%in%c('baseline','lognormal_binned'))'lognormal' else n
  sh<-implied_shares(S,f$coef,f$sigma,T$U,D$pi,hours=c(1,24,168),dist=dist)
  b<-f$coef;b[is.na(b)]<-0;med<-median_family(drop(ref_rows(S,P$ref$ref_week)%*%b),f$sigma,dist)
  FH[[n]]<-data.frame(family=n,group=rownames(sh),sigma=f$sigma,loglik=f$loglik,reference_median_hours=med,
    share_1h=sh[,1],share_1d=sh[,2],share_1w=sh[,3])}
wr(do.call(rbind,FH),'aft_families')
pm<-su_csv(file.path(Q$bin_dir,'pieces_manifest.csv'));su_gate('piece source hashes current',identical(su_hash(pm$path),pm$md5))
paths<-paste(sprintf("'%s'",pm$path),collapse=',');dbExecute(con,sprintf("CREATE VIEW pc AS SELECT * FROM read_parquet([%s])",paths))
MO<-dbGetQuery(con,"SELECT strftime(in_ts,'%Y-%m') month,CAST(EXTRACT(year FROM in_ts) AS INTEGER) yr,
 fsum(amount) FILTER(WHERE class='matched' AND same_block IS TRUE) same_block_usd,
 fsum(amount) FILTER(WHERE class='matched' AND same_tx IS TRUE) same_tx_usd,
 fsum(amount) FILTER(WHERE class IN('matched','still_held')) checked_inflow_usd,
 fsum(amount) FILTER(WHERE class='anomalous_negative') anomalous_usd,
 fsum(amount) FILTER(WHERE class IN('matched','still_held','anomalous_negative')) all_inflow_usd
 FROM pc WHERE NOT is_initial AND in_ts IS NOT NULL GROUP BY 1,2 ORDER BY 1")
for(n in c('same_block_usd','same_tx_usd','anomalous_usd'))MO[[n]][is.na(MO[[n]])]<-0
MO$share_of_checked<-MO$same_block_usd/MO$checked_inflow_usd;MO$share_of_all<-MO$same_block_usd/MO$all_inflow_usd
su_gate('monthly accounting reconciles',abs(sum(MO$same_block_usd)/sum(MO$checked_inflow_usd)-D$pi['ALL'])<1e-10)
wr(MO,'same_block_share_by_arrival_month')
# Exact matched-duration medians: receipt dollars, including same-block amounts.
for(key in c('symbol','wallet')){
  sql<-sprintf("WITH durations AS(SELECT %s,dwell_sec,fsum(amount) dollars FROM pc WHERE NOT is_initial AND class='matched' AND dwell_sec>=0 GROUP BY 1,2),
 ranks AS(SELECT *,sum(dollars) OVER(PARTITION BY %s ORDER BY dwell_sec) cum,sum(dollars) OVER(PARTITION BY %s) total FROM durations)
 SELECT %s,min(dwell_sec)/3600.0 median_matched_hours FROM ranks WHERE cum>=total/2 GROUP BY 1",key,key,key,key)
  med<-dbGetQuery(con,sql)
  sums<-dbGetQuery(con,sprintf("SELECT %s,count(DISTINCT wallet) wallets,fsum(amount) inflow,
 fsum(amount) FILTER(WHERE class='matched' AND dwell_sec<=3600) departed_1h,
 fsum(amount) FILTER(WHERE class='matched' AND dwell_sec<=86400) departed_24h,
 fsum(amount) FILTER(WHERE class='matched' AND dwell_sec<=604800) departed_7d,
 fsum(amount) FILTER(WHERE class='still_held') unmatched
 FROM pc WHERE NOT is_initial AND class IN('matched','still_held','anomalous_negative') GROUP BY 1",key))
  for(n in c('departed_1h','departed_24h','departed_7d','unmatched')){sums[[n]][is.na(sums[[n]])]<-0;sums[[paste0(n,'_share')]]<-sums[[n]]/sums$inflow}
  sums<-merge(sums,med,by=key,all.x=TRUE);wr(sums,paste0(key,'_holding_summary'))
  if(key=='wallet'){x<-sums[sums$inflow>=1e6,];v<-c('departed_1h_share','departed_24h_share','departed_7d_share','unmatched_share','median_matched_hours')
    su_gate('eligible-wallet medians available',all(is.finite(as.matrix(x[,v]))));wr(data.frame(quantity=v,value=vapply(x[,v],median,0),wallets=nrow(x)),'typical_wallet_summary')}
}
dbDisconnect(con,shutdown=TRUE)
saveRDS(list(code_md5=Q$code_md5,primary_md5=Q$primary_md5,prepared_md5=su_hash(file.path(a[1],'supplemental.rds'))),file.path(OUT,'provenance.rds'))
cat('CURVES AND DESCRIPTIVE EXPORTS COMPLETE\n')
