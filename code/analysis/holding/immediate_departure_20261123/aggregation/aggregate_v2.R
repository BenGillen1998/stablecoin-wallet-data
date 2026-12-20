#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Full receipt denominator for a dollar-weighted same-block-departure model.
# No positive-duration fitting, sample selection, recoding, or accounting change.
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
HERE<-dirname(normalizePath(sub('^--file=','',z[1])))
a<-commandArgs(TRUE);if(length(a)!=1)stop('Usage: Rscript aggregate.R NEW_OUTPUT')
OUT<-a[1]
if(dir.exists(OUT)&&length(list.files(OUT,all.files=TRUE,no..=TRUE)))stop('Output must be new/empty')
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
gate<-function(n,x){if(!isTRUE(x))stop('GATE FAILED: ',n);cat('GATE ok: ',n,'\n',sep='')}
hash<-function(f)unname(tools::md5sum(f))
wr<-function(x,n)write.csv(x,file.path(OUT,n),row.names=FALSE,na='NA')
readtext<-function(f)read.csv(f,colClasses='character',check.names=FALSE)
pins<-readtext(sc_path('archive','immediate_departure_20261123/aggregation/input_pins.csv'))
gate('all immutable inputs exist',all(file.exists(pins$path)))
gate('all immutable input hashes',identical(hash(pins$path),pins$md5))
path<-function(n)pins$path[match(n,pins$name)]
P<-readRDS(path('holding_prepared'));B0<-readRDS(path('fifo_boot'));B1<-readRDS(path('older_boot'))
gate('642-wallet order and original 500 paired draws',length(P$S$wallets)==642&&
 identical(as.character(P$S$WA$wallet),P$S$wallets)&&
 identical(rownames(P$multiplicities),P$S$wallets)&&identical(dim(P$multiplicities),c(642L,500L))&&
 identical(colnames(P$multiplicities),as.character(1:500))&&P$ref$seed==20260908)
gate('original category/token/spline coding preserved',identical(P$S$roles,B0$roles)&&
 identical(P$S$tokens,B0$tokens)&&identical(P$S$sp4,B0$sp4))
pm<-readtext(path('piece_manifest'))
gate('all 24 accepted pieces remain unchanged',nrow(pm)==24&&identical(hash(pm$path),pm$md5))
suppressMessages({library(DBI);library(duckdb)})
con<-dbConnect(duckdb());on.exit(dbDisconnect(con,shutdown=TRUE))
dbExecute(con,'SET threads=1');dbExecute(con,"SET memory_limit='8GB'")
tmp<-Sys.getenv('DUCK_TMP');if(!nzchar(tmp))stop('Set DUCK_TMP')
dir.create(tmp,recursive=TRUE,showWarnings=FALSE)
quote<-function(x)paste0("'",gsub("'","''",x,fixed=TRUE),"'")
dbExecute(con,paste('SET temp_directory=',quote(tmp)))
dbWriteTable(con,'roster',data.frame(wallet=P$S$wallets))
dbExecute(con,paste0('CREATE VIEW source_events AS SELECT * FROM read_parquet(',quote(path('events')),')'))
dbExecute(con,"CREATE VIEW events AS SELECT e.* FROM source_events e INNER JOIN roster r USING(wallet) WHERE e.ts>=TIMESTAMP '2020-01-01'")
source_scope<-dbGetQuery(con,"SELECT min(ts) AS first_ts,max(ts) AS last_ts,count(*) AS records,count(*) FILTER(WHERE ts<TIMESTAMP '2020-01-01') AS prewindow_records FROM source_events e INNER JOIN roster r USING(wallet)")
wr(source_scope,'source_event_scope.csv')
audit<-dbGetQuery(con,"SELECT min(ts) AS first_ts,max(ts) AS last_ts,count(*) AS records,
 count(*) FILTER(WHERE NOT isfinite(amount) OR amount<0 OR dir NOT IN(-1,1)) AS invalid_records,
 count(*) FILTER(WHERE ts<TIMESTAMP '2020-01-01' OR ts>TIMESTAMP '2025-01-01') AS outside_records,
 count(*) FILTER(WHERE ts=TIMESTAMP '2025-01-01') AS boundary_records,
 fsum(CASE WHEN dir=1 AND ts=TIMESTAMP '2025-01-01' THEN amount ELSE 0 END) AS boundary_receipt_dollars
 FROM events")
wr(audit,'event_scope.csv');gate('original window and nonnegative finite event amounts',audit$invalid_records==0&&audit$outside_records==0)
sql<-function(n)paste(readLines(file.path(HERE,'sql',n),warn=FALSE),collapse='\n')
R<-dbGetQuery(con,sql('receipt_blocks.sql'))
gate('raw receipt cells finite/nonnegative',all(is.finite(R$recorded_inflow_dollars))&&all(R$recorded_inflow_dollars>0)&&
 all(R$zero_dollars>=0)&&all(R$week%in%0:261))
dbExecute(con,paste0('CREATE VIEW pieces AS SELECT * FROM read_parquet([',paste(quote(pm$path),collapse=','),'])'))
pa<-dbGetQuery(con,"SELECT class,count(*) AS pieces,fsum(amount) AS dollars,
 count(*) FILTER(WHERE NOT isfinite(amount) OR amount<0) AS invalid_amount,
 count(*) FILTER(WHERE class='matched' AND (same_block IS NULL OR dwell_sec IS NULL OR dwell_sec<0
    OR (same_block AND dwell_sec<>0) OR (NOT same_block AND dwell_sec<=0))) AS invalid_matched,
 count(*) FILTER(WHERE class='still_held' AND (censored_sec IS NULL OR censored_sec<0)) AS invalid_censored,
 count(*) FILTER(WHERE class IN('matched','still_held','anomalous_negative') AND in_ts IS NULL) AS missing_arrival
 FROM pieces WHERE NOT is_initial GROUP BY class ORDER BY class")
wr(pa,'piece_classes.csv');gate('known piece classes and dated receipts',
 all(pa$class%in%c('matched','still_held','anomalous_negative','unfunded_outflow'))&&sum(pa$missing_arrival)==0)
gate('no negative duration is relabeled as nonzero',sum(pa$invalid_amount+pa$invalid_matched+pa$invalid_censored)==0)
N<-dbGetQuery(con,sql('older_cells.sql'))
oldN<-dbGetQuery(con,paste0("WITH parts AS (SELECT wallet,symbol,week,W AS positive_departure_dollars,0.0 AS censored_dollars FROM read_parquet(",quote(path('fifo_exit')),
 ") UNION ALL SELECT wallet,symbol,week,0.0,V FROM read_parquet(",quote(path('fifo_cens')),
 ")) SELECT wallet,symbol,week,fsum(positive_departure_dollars) AS positive_departure_dollars,fsum(censored_dollars) AS censored_dollars,
 fsum(positive_departure_dollars+censored_dollars) AS nonzero_dollars FROM parts GROUP BY wallet,symbol,week"))
W0<-dbGetQuery(con,paste0('SELECT * FROM read_parquet(',quote(path('fifo_wallet_year')),')'))
dbDisconnect(con,shutdown=TRUE);on.exit(NULL)
gate('old exact aggregates omit no zero-followup amount',sum(W0$nonpos,na.rm=TRUE)==0)
keys<-c('wallet','symbol','week');key<-function(x)do.call(paste,c(x[keys],sep='\r'))
gate('all reconstructed cells have an observed receipt',all(key(N)%in%key(R))&&all(key(oldN)%in%key(R)))
F<-merge(R,oldN,by=keys,all.x=TRUE,sort=FALSE)
for(n in c('positive_departure_dollars','censored_dollars','nonzero_dollars'))F[[n]][is.na(F[[n]])]<-0
F$zero_followup_dollars<-0
# Old anomalies are only durably allocated by wallet/year, not arrival-week cell.
F$anomalous_dollars<-NA_real_;F$rule<-'FIFO_BASE'
N<-merge(R[c(keys,'recorded_inflow_dollars','receipt_records')],N,by=keys,all=TRUE,sort=FALSE)
for(n in setdiff(names(N),c(keys,'recorded_inflow_dollars','receipt_records')))N[[n]][is.na(N[[n]])]<-0
N$rule<-'OLDER_TX'
gate('eligible pieces agree with explicit zero+nonzero sums',
 sum(abs(N$eligible_piece_dollars-N$zero_dollars-N$nonzero_dollars))/sum(N$eligible_piece_dollars)<1e-12)
cols<-c('rule',keys,'zero_dollars','nonzero_dollars','recorded_inflow_dollars','anomalous_dollars',
 'positive_departure_dollars','censored_dollars','zero_followup_dollars','receipt_records')
C<-rbind(F[cols],N[cols]);C$eligible_dollars<-C$zero_dollars+C$nonzero_dollars
C$fit_eligible<-C$eligible_dollars>0
C$receipt_minus_eligible_dollars<-C$recorded_inflow_dollars-C$eligible_dollars
C$role<-P$S$WA$role[match(C$wallet,P$S$wallets)]
C<-C[order(C$rule,match(C$wallet,P$S$wallets),C$symbol,C$week),];rownames(C)<-NULL
gate('model denominator includes all eligible inflow',all(is.finite(as.matrix(C[c('zero_dollars','nonzero_dollars','eligible_dollars')])) )&&
 all(C$zero_dollars>=0)&all(C$nonzero_dollars>=0)&&all(C$eligible_dollars>=0))
gate('all tokens and categories use frozen levels',all(C$symbol%in%P$S$tokens)&&!anyNA(C$role))
gate('recorded denominator is common across accounting rules',identical(sort(key(F)),sort(key(N)))&&
 identical(F$recorded_inflow_dollars[order(key(F))],N$recorded_inflow_dollars[order(key(N))]))
fields<-c('zero_dollars','nonzero_dollars','eligible_dollars','recorded_inflow_dollars','positive_departure_dollars','censored_dollars','zero_followup_dollars')
sumby<-function(d,by)aggregate(d[fields],d[by],sum)
WC<-sumby(C,c('rule','wallet','role'));RC<-sumby(C,c('rule','role'));TC<-sumby(C,c('rule','symbol'))
for(n in c('RC','TC')){d<-get(n);d$pure_zero<-d$zero_dollars>0&d$nonzero_dollars==0;d$pure_nonzero<-d$zero_dollars==0&d$nonzero_dollars>0;assign(n,d)}
oldwa<-aggregate(W0[c('eligible','atomic','anomalous','nonpos')],list(wallet=as.character(W0$wallet)),function(x)sum(x,na.rm=TRUE))
check<-list();drawcheck<-list()
for(rule in c('FIFO_BASE','OLDER_TX')){
 d<-WC[WC$rule==rule,];d<-d[match(P$S$wallets,d$wallet),]
 w<-if(rule=='FIFO_BASE')oldwa else P$S$WA;w<-w[match(P$S$wallets,w$wallet),]
 bt<-if(rule=='FIFO_BASE')B0 else B1
 check[[rule]]<-data.frame(rule=rule,quantity=c('eligible','atomic','recorded'),
  absolute_L1=c(sum(abs(d$eligible_dollars-w$eligible)),sum(abs(d$zero_dollars-w$atomic)),sum(abs(d$recorded_inflow_dollars-w$eligible-w$anomalous))),
  denominator=c(sum(w$eligible),sum(w$atomic),sum(w$eligible+w$anomalous)))
 gate(paste(rule,'wallet dollars reconcile'),all(check[[rule]]$absolute_L1/check[[rule]]$denominator<1e-12))
 groups<-c(P$S$roles,'ALL');dd<-matrix(NA_real_,500,length(groups),dimnames=list(as.character(1:500),groups))
 for(r in 1:500){m<-P$multiplicities[,r]
  for(g in groups){ix<-if(g=='ALL')rep(TRUE,642)else d$role==g;dd[r,g]<-sum(m[ix]*d$zero_dollars[ix])/sum(m[ix]*d$eligible_dollars[ix])}
  oldpi<-bt$results[[r]]$pi;gate(paste(rule,'original pi draw',r),max(abs(dd[r,names(oldpi)]-oldpi))<1e-10)
 }
 drawcheck[[rule]]<-data.frame(rule=rule,draw=rep(1:500,each=length(groups)),group=rep(groups,500),pi=as.vector(t(dd)))
}
wr(C,'cells.csv');wr(WC,'wallet_totals.csv');wr(RC,'category_totals.csv');wr(TC,'token_totals.csv')
wr(do.call(rbind,check),'wallet_reconciliation.csv');wr(do.call(rbind,drawcheck),'historical_pi_validation.csv')
wr(oldwa,'fifo_original_wallet_exclusions.csv')
wr(N[c(keys,'anomalous_dollars','zero_followup_dollars')],'older_cell_exclusions.csv')
wr(pins,'input_manifest.csv');wr(pm,'pieces_manifest.csv')
codefiles<-sort(list.files(HERE,pattern='[.](R|sql|csv)$',recursive=TRUE));codefiles<-codefiles[!grepl('^tests/',codefiles)]
code_md5<-setNames(hash(file.path(HERE,codefiles)),codefiles)
result<-list(cells=C,roles=P$S$roles,tokens=P$S$tokens,sp4=P$S$sp4,wallets=P$S$wallets,
 wallet_roles=setNames(P$S$WA$role,P$S$wallets),multiplicities=P$multiplicities,seed=P$ref$seed,ref=P$ref,
 inputs=pins,pieces=pm,code_md5=code_md5,holding_prepared_md5=hash(path('holding_prepared')),
 eligibility_policy='Noninitial receipts assigned to valid same-block/positive-duration matches or still held; anomalies excluded; observed all-receipt totals retained.',
 fifo_anomaly_note='Cell anomalies unavailable; original wallet/year amounts retained. Signed receipt-minus-eligible residual also includes floating summation error.',
 created_utc=format(Sys.time(),tz='UTC',usetz=TRUE))
saveRDS(result,file.path(OUT,'prepared.rds'),compress=FALSE)
capture.output(sessionInfo(),file=file.path(OUT,'sessionInfo.txt'))
files<-sort(list.files(OUT));wr(data.frame(file=files,md5=hash(file.path(OUT,files))),'output_manifest.csv')
writeLines('COMPLETE: inputs, accounting, original 500 pi draws and frozen design checked.',file.path(OUT,'COMPLETE'))
cat('IMMEDIATE-DEPARTURE AGGREGATION COMPLETE\n')
