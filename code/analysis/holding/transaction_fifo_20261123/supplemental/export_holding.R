#!/usr/bin/env Rscript
# Export compact holding arrays; paired old/new intervals reuse certified identical draws.
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE);if(length(a)!=2)stop('Usage: Rscript export_holding.R PRIMARY_DIR NEW_OUTPUT')
L<-su_primary(a[1]);P<-L$P;OUT<-su_out(a[2]);f<-file.path(a[1],'results','aft_boot.rds')
man<-su_csv(file.path(a[1],'results','output_manifest.csv'))
su_gate('completed baseline result hashes',all(su_hash(file.path(a[1],'results',man$file))==man$md5))
N<-readRDS(f);oldf<-P$inputs$path[P$inputs$name=='reference_fit'];O<-readRDS(oldf)
su_gate('complete new and old historical draws',N$n_ok==500&&O$n_ok==500&&N$seed==20260908&&O$seed==20260908&&
  length(N$results)==500&&length(O$results)==500&&identical(unname(vapply(N$results,function(x)x$r,1L)),1:500)&&
  identical(unname(vapply(O$results,function(x)x$r,1L)),1:500))
su_gate('new bootstrap source and membership',identical(N$code_md5,P$code_md5)&&identical(N$multiplicities,P$multiplicities))
su_gate('new bootstrap response and point',identical(N$input_md5,setNames(P$inputs$md5,P$inputs$name))&&
  identical(N$full$main$coef,P$point$coef)&&identical(N$full$main$sigma,P$point$sigma))
for(r in 1:500){x<-N$results[[r]]
  su_gate(paste('exported draw binds source, response and sample',r),isTRUE(x$ok)&&x$r==r&&x$seed==20260908+r&&
    identical(x$input_md5,N$input_md5)&&identical(x$code_md5,P$code_md5)&&identical(x$multiplicities,P$multiplicities[,r]))}
cats<-c('Centralized exchange','Market maker','DeFi/token contracts','Bridge','Other identified','Unidentified')
raw<-c('Centralized exchange','Market maker','DeFi protocol','Bridge','Other (labeled)','Unidentified')
beta<-function(x)unname(vapply(raw,function(g)if(g=='Unidentified')0 else x[paste0('role:',g)],0))
arr<-function(metric,obj,point_pi){if(metric=='holding_time')list(point=beta(obj$full$main$coef),
  draws=t(vapply(obj$results,function(x)beta(x$coef),numeric(6)))) else list(point=unname(point_pi[raw]),
    draws=t(vapply(obj$results,function(x)unname(x$pi[raw]),numeric(6))))}
# Rebuild the old point's same-block share from its certified bootstrap library's full-data aggregates.
oldpi<-NULL
if(!is.null(O$full$desc$pi))oldpi<-O$full$desc$pi
if(is.null(oldpi)){
  suppressMessages({library(DBI);library(duckdb)})
  con<-dbConnect(duckdb::duckdb());rp<-function(n)dbGetQuery(con,sprintf("SELECT * FROM read_parquet('%s')",P$inputs$path[P$inputs$name==n]))
  rl<-su_csv(P$inputs$path[P$inputs$name=='roles'])
  S0<-build_ss(rp('old_exit'),rp('old_cens'),rp('old_wallet_year'),setNames(rl$memo_group,rl$wallet),.001,
    role_levels=O$roles,token_levels=O$tokens,sp4=O$sp4,sp3=O$sp3)
  dbDisconnect(con,shutdown=TRUE);oldpi<-descriptives(S0,rep(1,length(S0$wallets)))$pi
  for(r in 1:500)su_gate(paste('old/new pairing certified',r),identical(as.integer(su_m(S0,r,20260908)),as.integer(P$multiplicities[,r])))
}
rows<-list()
for(metric in c('same_block','holding_time')){
  n<-arr(metric,N,P$point_predictions$pi);o<-arr(metric,O,oldpi)
  su_gate(paste('finite complete arrays',metric),identical(dim(n$draws),c(500L,6L))&&all(is.finite(n$draws))&&all(is.finite(o$draws)))
  obj<-c(list(metric=metric,scale=if(metric=='same_block')'probability' else 'log coefficient',categories=cats,ids=1:500),n,
    list(note='Same-transaction matching then FIFO (OLDER_TX); original 500 whole-wallet samples.',
      sources=list(list(path=normalizePath(f),md5=su_hash(f),primary_md5=L$md5)),accounting_rule='OLDER_TX'))
  jsonlite::write_json(obj,file.path(OUT,paste0(metric,'.json')),pretty=TRUE,auto_unbox=TRUE,digits=NA)
  for(j in seq_along(cats)){scale<-if(metric=='same_block')100 else 1;d<-(n$draws[,j]-o$draws[,j])*scale
    ci<-quantile(d,c(.025,.975),type=7);oc<-quantile(o$draws[,j]*scale,c(.025,.975),type=7);nc<-quantile(n$draws[,j]*scale,c(.025,.975),type=7)
    rows[[paste(metric,j)]]<-data.frame(metric=metric,category=cats[j],scale=if(metric=='same_block')'percentage points' else 'log duration coefficient',
      old_point=o$point[j]*scale,new_point=n$point[j]*scale,old_lower=oc[1],old_upper=oc[2],new_lower=nc[1],new_upper=nc[2],
      paired_change=(n$point[j]-o$point[j])*scale,paired_lower=ci[1],paired_upper=ci[2],draws=500)}
}
write.csv(do.call(rbind,rows),file.path(OUT,'holding_old_new_paired.csv'),row.names=FALSE)
exported<-c('same_block.json','holding_time.json','holding_old_new_paired.csv')
jsonlite::write_json(list(primary_md5=L$md5,new_boot_md5=su_hash(f),old_boot_md5=su_hash(oldf),
  exports=data.frame(file=exported,md5=su_hash(file.path(OUT,exported))),
  output_md5=as.list(setNames(su_hash(file.path(OUT,exported)),exported)),accounting_rule='OLDER_TX',
  code_md5=as.list(su_code()),paired_seed=20260908,n_draws=500,
  note='Pointwise paired-change intervals only; no new equivalence assertion or cross-outcome pairing.'),
  file.path(OUT,'provenance.json'),pretty=TRUE,auto_unbox=TRUE)
writeLines(c('COMPLETE',paste0('provenance_md5=',su_hash(file.path(OUT,'provenance.json')))),file.path(OUT,'COMPLETE'))
