#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Reuse the certified zero fits only after reconciling each rule's cell denominator.
a<-commandArgs(TRUE);stopifnot(length(a)==1);OUT<-a[1]
if(dir.exists(OUT)&&length(list.files(OUT)))stop('Refusing nonempty output')
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
z<-grep('^--file=',commandArgs(FALSE),value=TRUE);HERE<-dirname(normalizePath(sub('^--file=','',z[1])))
hash<-function(p)unname(tools::md5sum(p));gate<-function(x,s){if(!isTRUE(x))stop(s);cat('PASS',s,'\n')}
wr<-function(d,n)write.csv(d,file.path(OUT,n),row.names=FALSE)
M<-read.csv(sc_path('archive','holding_zero_overnight_20261123/accounting_input_manifest.csv'),colClasses='character')
gate(!anyDuplicated(M$name)&&all(file.exists(M$path))&&identical(hash(M$path),M$md5),'all accounting inputs pinned')
path<-function(n){i<-match(n,M$name);gate(!anyNA(i),'requested input exists');M$path[i]}
core<-sc_path('code','immediate_departure_20261123/model_v2/core.R')
gate(hash(core)=='4d84ba806339966b291d36bb7cfaa731','zero model implementation pinned');source(core)
Z<-readRDS(path('zero_prepared'));P<-readRDS(path('holding_prepared'));Q<-readRDS(path('supplemental'))
gate(identical(Z$multiplicities,P$multiplicities),'zero and holding draws paired')
suppressMessages({library(DBI);library(duckdb);library(data.table)})
con<-dbConnect(duckdb());dbExecute(con,'SET threads=1');dbExecute(con,"SET memory_limit='8GB'")
tmp<-Sys.getenv('DUCK_TMP');gate(nzchar(tmp),'scratch temporary storage set');dir.create(tmp,recursive=TRUE,showWarnings=FALSE)
dbExecute(con,sprintf("SET temp_directory='%s'",tmp))
readp<-function(p)paste0("read_parquet(['",paste(p,collapse="','"),"'])")
W<-read.csv(path('stock'),colClasses=c(wallet='character',symbol='character'))
gate('init_used'%in%names(W)&&!anyDuplicated(W[c('wallet','symbol')]),'opening stock schema')
W$stock<-if('init_used_adopted'%in%names(W))W$init_used_adopted else W$init_used
gate(all(is.finite(W$stock)&W$stock>=0),'finite nonnegative opening stock')
dbWriteTable(con,'stock',W[c('wallet','symbol','stock')]);dbWriteTable(con,'roster',data.frame(wallet=Z$wallets))
bs<-path(sprintf('blocks_%03d',1:24))
dbExecute(con,paste('CREATE VIEW blocks AS SELECT b.* FROM',readp(bs),'b JOIN roster USING(wallet)'))
# Before-block balance is independent of the vintage ordering. Stock is undated.
sql<-"WITH b AS (SELECT b.*,coalesce(stock,0)+coalesce(sum(r-s) OVER(PARTITION BY wallet,symbol ORDER BY t ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING),0) AS before_balance FROM blocks b LEFT JOIN stock USING(wallet,symbol)) SELECT wallet,symbol,CAST(floor((t-1577664000)/604800) AS INTEGER) AS week,fsum(r) AS recorded_inflow_dollars,fsum(least(r,s)) AS FIFO_BASE,fsum(least(r,greatest(s-greatest(before_balance,0),0))) AS OLDER,fsum(mtx+least(rrem,greatest(srem-greatest(before_balance,0),0))) AS OLDER_TX FROM b GROUP BY wallet,symbol,week HAVING fsum(r)>0"
# Original chunks partition whole wallets; the running balance never crosses a chunk.
# A global window query exhausted the deliberately capped 8 GB DuckDB pool.
# Process the same pinned inputs one chunk at a time, preserving all definitions.
dbExecute(con,'SET preserve_insertion_order=false');dbExecute(con,'SET enable_progress_bar=false')
rl<-list();seen<-character()
for(i in seq_along(bs)){
 dbExecute(con,paste('CREATE OR REPLACE VIEW blocks AS SELECT b.* FROM',readp(bs[i]),'b JOIN roster USING(wallet)'))
 ww<-dbGetQuery(con,'SELECT DISTINCT wallet FROM blocks')$wallet
 gate(!any(ww%in%seen),paste('whole-wallet chunk partition',i));seen<-c(seen,ww)
 rl[[i]]<-dbGetQuery(con,sql);cat('BLOCK CHUNK',i,'cells',nrow(rl[[i]]),'\n')
}
R<-do.call(rbind,rl);gate(setequal(seen,Z$wallets),'every frozen wallet present in exactly one block chunk')
gate(all(R$week%in%0:261)&&all(R$OLDER>=0)&&all(R$OLDER_TX>=0),'block zero-mass closed forms valid')
key<-function(d)paste(d$wallet,d$symbol,d$week,sep='\r')
compare<-list();cells<-list();wallets<-list();cell_errors<-list()
for(rule in c('FIFO_BASE','LIFO_S1','PROP_S1','OLDER','OLDER_TX')){
  if(rule=='OLDER_TX')D<-Z$cells[Z$cells$rule==rule,] else {
    ep<-if(rule=='PROP_S1')path(sprintf('PROP_S1_%03d_exit',1:24))else path(paste0(rule,'_exit'))
    cp<-if(rule=='PROP_S1')path(sprintf('PROP_S1_%03d_cens',1:24))else path(paste0(rule,'_cens'))
    np<-dbGetQuery(con,paste0('WITH p AS (SELECT wallet,symbol,week,W AS amount FROM ',readp(ep),' UNION ALL SELECT wallet,symbol,week,V AS amount FROM ',readp(cp),') SELECT wallet,symbol,week,fsum(amount) AS nonzero_dollars FROM p GROUP BY wallet,symbol,week'))
    gate(all(np$wallet%in%Z$wallets)&&all(key(np)%in%key(R)),paste(rule,'positive cells have actual receipts'))
    zero<-if(rule=='OLDER')'OLDER'else 'FIFO_BASE'
    D<-R[c('wallet','symbol','week','recorded_inflow_dollars',zero)];names(D)[5]<-'zero_dollars'
    D<-merge(D,np,by=c('wallet','symbol','week'),all.x=TRUE,sort=FALSE);D$nonzero_dollars[is.na(D$nonzero_dollars)]<-0
    D$eligible_dollars<-D$zero_dollars+D$nonzero_dollars;D$rule<-rule
    D$role<-Z$wallet_roles[match(D$wallet,Z$wallets)]
  }
  ref<-rbind(Z$cells,Z$zero_eligible_audit);ref<-ref[ref$rule==if(rule=='OLDER_TX')rule else 'FIFO_BASE',]
  ix<-match(key(D),key(ref));gate(!anyNA(ix),paste(rule,'reference cell support'))
  zero_formula<-R[[if(rule=='OLDER')'OLDER'else if(rule=='OLDER_TX')'OLDER_TX'else 'FIFO_BASE']][match(key(D),key(R))]
  gate(sum(abs(D$zero_dollars-zero_formula))/sum(D$eligible_dollars)<1e-12,paste(rule,'independent block zero mass'))
  eq<-data.frame(rule=rule,quantity=c('zero_dollars','nonzero_dollars','eligible_dollars','recorded_inflow_dollars'),
    L1=vapply(c('zero_dollars','nonzero_dollars','eligible_dollars','recorded_inflow_dollars'),function(n)sum(abs(D[[n]]-ref[[n]][ix])),0),
    denominator=sum(D$eligible_dollars));eq$relative_L1<-eq$L1/eq$denominator;compare[[rule]]<-eq
  err<-do.call(rbind,lapply(eq$quantity,function(n){delta<-abs(D[[n]]-ref[[n]][ix]);scale<-pmax(abs(D[[n]]),abs(ref[[n]][ix]));tol<-1e-4+1e-10*scale
    data.frame(rule=rule,quantity=n,cells=length(delta),max_absolute_error=max(delta),max_error_over_tolerance=max(delta/tol),
      cells_above_tolerance=sum(delta>tol),worst_cell=key(D)[which.max(delta/tol)],absolute_tolerance=1e-4,relative_tolerance=1e-10)}))
  cell_errors[[rule]]<-err;wr(err,paste0('cell_error_',rule,'.csv'))
  if(rule%in%c('FIFO_BASE','LIFO_S1','PROP_S1'))gate(max(eq$relative_L1)<1e-10,paste(rule,'zero response and eligible cell denominator equal baseline'))
  if(rule%in%c('FIFO_BASE','LIFO_S1','PROP_S1'))gate(sum(err$cells_above_tolerance)==0,paste(rule,'every cell within fixed dollar tolerance'))
  if(rule!='OLDER_TX'){
    wp<-if(rule=='PROP_S1')path(sprintf('PROP_S1_%03d_wy',1:24))else path(paste0(rule,'_wallet_year'))
    wa<-dbGetQuery(con,paste0('SELECT wallet,fsum(eligible) AS eligible,fsum(atomic) AS atomic,fsum(anomalous) AS anomalous,fsum(nonpos) AS nonpos FROM ',readp(wp),' GROUP BY wallet'))
    # The original aggregate stores NULL for empty conditional sums (e.g. no atomic piece).
    # Preserve diagnostics before explicit empty-sum normalization; this is not response recoding.
    nulls<-data.frame(rule=rule,quantity=c('eligible','atomic','anomalous','nonpos'),empty_sums=vapply(wa[c('eligible','atomic','anomalous','nonpos')],function(x)sum(is.na(x)),1L))
    wr(nulls,paste0('wallet_empty_sums_',rule,'.csv'))
    for(n in c('eligible','atomic','anomalous','nonpos'))wa[[n]][is.na(wa[[n]])]<-0
    dw<-aggregate(D[c('eligible_dollars','zero_dollars')],list(wallet=D$wallet),sum);j<-match(dw$wallet,wa$wallet)
    audit<-data.frame(wallet=dw$wallet,cell_eligible=dw$eligible_dollars,aggregate_eligible=wa$eligible[j],cell_zero=dw$zero_dollars,aggregate_zero=wa$atomic[j])
    wr(audit,paste0('wallet_comparison_',rule,'.csv'))
    gate(!anyNA(j)&&sum(abs(dw$eligible_dollars-wa$eligible[j]))/sum(dw$eligible_dollars)<1e-10&&
      sum(abs(dw$zero_dollars-wa$atomic[j]))/sum(dw$eligible_dollars)<1e-10,paste(rule,'wallet numerator and denominator certified'))
    gate(sum(wa$nonpos,na.rm=TRUE)==0,paste(rule,'no unrepresented zero-followup mass'))
    wallets[[rule]]<-cbind(rule=rule,wa)
  }
  cells[[rule]]<-D[c('rule','wallet','symbol','week','role','zero_dollars','nonzero_dollars','eligible_dollars','recorded_inflow_dollars')]
}
dbDisconnect(con,shutdown=TRUE)
wr(do.call(rbind,compare),'cell_comparison.csv');wr(do.call(rbind,cell_errors),'cell_error_diagnostics.csv');wr(do.call(rbind,wallets),'wallet_accounting.csv')
# Fix named target addresses from the accepted transaction-first positive model.
# These same named deletions are compared under both zero-model accounting rules.
targets<-Q$targets;targets$top5<-Q$top5
gate(length(targets$defi_top3)==3&&length(targets$bridge_top2)==2&&length(targets$top5)==5,'fixed deletion target counts')
gate(all(unlist(targets)%in%Z$wallets),'fixed targets belong to frozen roster')
oldtarget<-read.csv(sc_path('archive','holding_zero_overnight_20261123/original_deletion_boot.csv'),colClasses='character',comment.char='#')
targetcheck<-do.call(rbind,lapply(c('defi_top3','bridge_top2'),function(n){label<-if(n=='defi_top3')'DeFi three (Curve tricrypto, Vault, Aave V1 Core)'else 'Bridge two (Wormhole, Optimism Gateway)'
  addr<-unique(oldtarget$addresses[oldtarget$target==label]);gate(length(addr)==1,paste(n,'original deletion target recorded'))
  same<-setequal(strsplit(addr,';',fixed=TRUE)[[1]],targets[[n]]);gate(same,paste(n,'target identities identical under both accounting rules'))
  data.frame(target=n,original_label=label,original_addresses=addr,transaction_fifo_addresses=paste(targets[[n]],collapse=';'),identical_set=same)}))
wr(targetcheck,'deletion_target_identity.csv')
wr(do.call(rbind,lapply(names(targets),function(n)data.frame(target=n,wallet=targets[[n]],role=Z$wallet_roles[match(targets[[n]],Z$wallets)]))),'fixed_targets.csv')
point_rows<-list();fits<-list();i<-0L
for(rule in names(cells)){
  if(rule%in%c('FIFO_BASE','OLDER_TX')){
    base<-paste0(sc_path('data','immediate_departure_20261123/model_v2/'),rule)
    sm<-read.csv(file.path(base,'results/source_draw_manifest.csv'),colClasses='character');pt<-file.path(base,'point.rds')
    gate(hash(pt)==sm$md5[sm$file=='point.rds'],'accepted baseline point hash')
    f<-readRDS(pt)
    gate(isTRUE(f$ok)&&f$r==0&&identical(f$code_md5,Z$code_md5)&&f$prepared_md5==hash(path('zero_prepared')),'baseline point provenance')
  }
  else if(rule%in%c('LIFO_S1','PROP_S1'))f<-fits[['FIFO_BASE:baseline']]
  else f<-zi_fit(cells[[rule]],rep(1L,642),Z$wallets,Z$roles,Z$tokens,Z$sp4)
  fits[[paste(rule,'baseline',sep=':')]]<-f;i<-i+1L
  point_rows[[i]]<-data.frame(rule=rule,variant='baseline',category=Z$roles,probability=unname(f$shares[Z$roles]),
    reused=rule%in%c('FIFO_BASE','OLDER_TX','LIFO_S1','PROP_S1'))
  if(rule%in%c('FIFO_BASE','OLDER_TX'))for(target in names(targets)){
    m<-as.integer(!Z$wallets%in%targets[[target]])
    f<-zi_fit(cells[[rule]],m,Z$wallets,Z$roles,Z$tokens,Z$sp4);fits[[paste(rule,target,sep=':')]]<-f;i<-i+1L
    point_rows[[i]]<-data.frame(rule=rule,variant=target,category=Z$roles,probability=unname(f$shares[Z$roles]),reused=FALSE)
  }
}
wr(do.call(rbind,point_rows),'zero_robustness_points.csv')
obs<-lapply(c('baseline',names(targets)),function(n){m<-if(n=='baseline')rep(1,642)else as.integer(!P$S$wallets%in%targets[[n]])
  den<-sum(m*(P$S$WA$eligible+P$S$WA$anomalous));data.frame(variant=n,recorded_inflow=den,
  observed_24h=sum(m*P$S$WA$num_86400)/den,observed_7d=sum(m*P$S$WA$num_604800)/den)})
wr(do.call(rbind,obs),'transaction_fifo_observed_deletions.csv')
saveRDS(list(Z=Z,cells=cells,targets=targets,points=fits,inputs=M,core_md5=hash(core)),file.path(OUT,'prepared.rds'),compress=FALSE)
wr(M,'input_manifest.csv');writeLines(capture.output(sessionInfo()),file.path(OUT,'sessionInfo.txt'))
files<-list.files(OUT);wr(data.frame(file=files,md5=hash(file.path(OUT,files))),'output_manifest.csv');writeLines('COMPLETE',file.path(OUT,'COMPLETE'))
