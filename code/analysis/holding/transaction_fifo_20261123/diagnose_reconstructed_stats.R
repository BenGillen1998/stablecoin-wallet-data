#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Independent numerical-equivalence audit only; never modifies accepted inputs.
suppressMessages({library(DBI);library(duckdb)})
a<-commandArgs(TRUE);stopifnot(length(a)==1)
OUT<-a[1];if(dir.exists(OUT)&&length(list.files(OUT)))stop('Nonempty audit output')
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
J<-sc_path('code','transaction_fifo_20261123')
lib<-file.path(J,'baseline/vendor/aft_lib.R')
stopifnot(unname(tools::md5sum(lib))=='38538a878629f0f190805b950da0d2c0')
source(lib)
BASE<-sc_path('data','transaction_fifo_20261123/baseline')
pf<-file.path(BASE,'prepared.rds');pm<-read.csv(file.path(BASE,'prepare_manifest.csv'))
stopifnot(unname(tools::md5sum(pf))==pm$md5);P<-readRDS(pf)
pcs<-file.path(sc_path('scratch','transaction_fifo_20261123/pieces'),sprintf('chunk_%03d',1:24),'pieces.parquet')
completion<-lapply(file.path(dirname(pcs),'completion.rds'),readRDS)
stopifnot(identical(unname(tools::md5sum(pcs)),vapply(completion,`[[`,'','pieces_md5')))
con<-dbConnect(duckdb());dbExecute(con,'SET threads=1');dbExecute(con,"SET memory_limit='6GB'")
dbExecute(con,sprintf('CREATE VIEW pc AS SELECT * FROM read_parquet([%s])',paste(sprintf("'%s'",pcs),collapse=',')))
dbExecute(con,"CREATE VIEW f AS SELECT wallet,symbol,amount,class,same_block,same_tx,dwell_sec,CAST(floor(epoch(in_ts-TIMESTAMP '2019-12-30')/604800) AS INTEGER) AS week,(class='matched' AND same_block IS TRUE) AS atomic,(CASE WHEN class='matched' THEN dwell_sec ELSE censored_sec END)/3600.0 AS t_h FROM pc WHERE NOT is_initial AND class IN('matched','still_held')")
E<-dbGetQuery(con,"SELECT wallet,symbol,week,fsum(amount) AS W,fsum(amount*ln(t_h)) AS S1,fsum(amount*ln(t_h)*ln(t_h)) AS S2,count(*)::DOUBLE AS n FROM f WHERE class='matched' AND NOT atomic AND t_h>0 GROUP BY ALL")
C<-dbGetQuery(con,"SELECT wallet,symbol,week,CAST(round(ln(t_h)/0.001) AS INTEGER) AS cbin,fsum(amount) AS V,count(*)::DOUBLE AS n FROM f WHERE class='still_held' AND t_h>0 GROUP BY ALL")
compare<-function(old,new,key,cols){
  z<-merge(old[,c(key,cols)],new[,c(key,cols)],by=key,all=TRUE,suffixes=c('_old','_new'))
  do.call(rbind,lapply(cols,function(v){x<-z[[paste0(v,'_old')]];y<-z[[paste0(v,'_new')]];x[is.na(x)]<-0;y[is.na(y)]<-0
    data.frame(statistic=v,old_sum=sum(x),new_sum=sum(y),absolute_sum_difference=sum(abs(y-x)),
      max_absolute_difference=max(abs(y-x)),relative_l1=sum(abs(y-x))/max(1,sum(abs(x))),
      max_relative_cell_difference=max(abs(y-x)/pmax(1,abs(x))))}))}
comparison<-rbind(cbind(table='exits',compare(P$S$E,E,c('wallet','symbol','week'),c('W','S1','S2','n'))),
 cbind(table='censoring',compare(P$S$C,C,c('wallet','symbol','week','cbin'),c('V','n'))))
write.csv(comparison,file.path(OUT,'exact_stat_comparison.csv'),row.names=FALSE);print(comparison)
newWA<-dbGetQuery(con,"SELECT wallet,fsum(amount) AS eligible,fsum(amount) FILTER(WHERE atomic) AS atomic,fsum(amount) FILTER(WHERE class='matched' AND same_tx IS TRUE) AS same_tx,fsum(amount) FILTER(WHERE class='matched' AND dwell_sec<=86400) AS num_86400,fsum(amount) FILTER(WHERE class='matched' AND dwell_sec<=604800) AS num_604800 FROM f GROUP BY wallet")
account<-compare(P$S$WA,newWA,'wallet',c('eligible','atomic','same_tx','num_86400','num_604800'))
write.csv(account,file.path(OUT,'wallet_accounting_comparison.csv'),row.names=FALSE);print(account)
S<-build_ss(E,C,P$S$wy,setNames(P$S$WA$role,P$S$wallets),.001,role_levels=P$ref$roles,token_levels=P$ref$tokens,sp4=P$ref$sp4,sp3=P$ref$sp3)
stopifnot(identical(S$wallets,P$S$wallets))
T<-rep_tables(S,rep(1,642));warm<-fit_rep(S,T,S$X4,start=c(P$point$coef,log(P$point$sigma)));cold<-fit_rep(S,T,S$X4)
stopifnot(isTRUE(warm$ok),isTRUE(cold$ok))
write.csv(data.frame(term=c(names(P$point$coef),'sigma'),archived=c(P$point$coef,P$point$sigma),
 regenerated_warm=c(warm$coef,warm$sigma),regenerated_cold=c(cold$coef,cold$sigma)),file.path(OUT,'point_coefficient_comparison.csv'),row.names=FALSE)
boot<-readRDS(file.path(BASE,'results/aft_boot.rds'));draws<-list()
for(r in c(1L,113L,333L,374L)){old<-boot$results[[r]];m<-P$multiplicities[,r];t<-rep_tables(S,m)
  start<-c(old$coef,log(old$sigma));start[is.na(start)]<-0
  z<-fit_rep(S,t,S$X4,start=start);if(!isTRUE(z$ok))z<-fit_rep(S,t,S$X4)
  stopifnot(isTRUE(z$ok));terms<-paste0('role:',setdiff(S$roles,REF_ROLE))
  draws[[as.character(r)]]<-data.frame(id=r,max_category_coefficient_change=max(abs(z$coef[terms]-old$coef[terms])),sigma_change=z$sigma-old$sigma,max_gradient=z$max_grad)}
write.csv(do.call(rbind,draws),file.path(OUT,'pilot_draw_comparison.csv'),row.names=FALSE)
saveRDS(list(primary_md5=unname(tools::md5sum(pf)),piece_md5=unname(tools::md5sum(pcs)),warm=warm,cold=cold,
 source_md5=unname(tools::md5sum(sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)[1])))),file.path(OUT,'provenance.rds'))
dbDisconnect(con,shutdown=TRUE);cat('RECONSTRUCTED STATISTICS AUDIT COMPLETE\n')
