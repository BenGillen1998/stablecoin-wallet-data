#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE)
if(length(a)!=3)stop('Usage: Rscript aggregate.R RECON_ROOT NEW_BIN_DIR TEMP_DIR')
OUT<-su_out(a[2]);parts<-file.path(a[1],sprintf('chunk_%03d',1:24));pcs<-file.path(parts,'pieces.parquet')
cc<-lapply(file.path(parts,'completion.rds'),readRDS)
su_gate('all 24 accepted chunks',identical(vapply(cc,`[[`,1L,'chunk'),1:24)&&
  all(vapply(cc,function(x)identical(x$code_md5,su_code()),TRUE)))
su_gate('piece hashes',identical(su_hash(pcs),vapply(cc,`[[`,'','pieces_md5')))
su_gate('same corrected sources',all(vapply(cc,function(x)identical(x$inputs,cc[[1]]$inputs),TRUE)))
ww<-unlist(lapply(cc,`[[`,'wallets'));su_gate('wallets do not cross chunks',!anyDuplicated(ww))
ip<-cc[[1]]$inputs;su_gate('source hashes current',identical(su_hash(ip$path),ip$md5))
suppressMessages({library(DBI);library(duckdb)})
q<-function(s)gsub("'","''",s,fixed=TRUE)
con<-dbConnect(duckdb::duckdb());dbExecute(con,'SET threads=1');dbExecute(con,"SET memory_limit='6GB'")
dir.create(a[3],recursive=TRUE,showWarnings=FALSE);dbExecute(con,sprintf("SET temp_directory='%s'",q(a[3])))
files<-paste(sprintf("'%s'",q(pcs)),collapse=',')
dbExecute(con,sprintf("CREATE VIEW pc AS SELECT * FROM read_parquet([%s])",files))
rl<-su_csv(ip$path[ip$name=='roles']);dbWriteTable(con,'roles',data.frame(wallet=tolower(rl$wallet),role=rl$memo_group))
dbExecute(con,"CREATE VIEW eligible AS SELECT lower(wallet) wallet,symbol,amount,CAST(floor(epoch(in_ts-TIMESTAMP '2019-12-30')/604800) AS INTEGER) week,
 CAST(class='matched' AS INTEGER) status,(CASE WHEN class='matched' THEN dwell_sec ELSE censored_sec END)/3600.0 t_h,
 (class='matched' AND same_block IS TRUE) atomic FROM pc WHERE NOT is_initial AND class IN('matched','still_held')")
f<-file.path(OUT,'wallet_binned.parquet')
dbExecute(con,sprintf("COPY(SELECT f.wallet,COALESCE(r.role,'Unidentified') role,f.symbol,f.week,f.status,
 CAST(round(ln(t_h)/0.02) AS INTEGER) ybin,fsum(amount) dollars,count(*)::DOUBLE n
 FROM eligible f LEFT JOIN roles r USING(wallet) WHERE NOT atomic AND t_h>0 GROUP BY ALL) TO '%s' (FORMAT PARQUET)",q(f)))
old<-sc_path('data','reviewer_20261106/t03/corrected/agg/OLDER_TX/agg_binned.parquet')
su_gate('archived primary bins exist',file.exists(old));old_md5<-su_hash(old)
dbExecute(con,sprintf("CREATE VIEW fresh AS SELECT role,symbol,week,status,ybin,fsum(dollars) dollars,sum(n) n FROM read_parquet('%s') GROUP BY ALL",q(f)))
dbExecute(con,sprintf("CREATE VIEW prior AS SELECT * FROM read_parquet('%s')",q(old)))
cmp<-dbGetQuery(con,"SELECT sum(CASE WHEN f.n IS NULL OR o.n IS NULL THEN 1 ELSE 0 END) unmatched,
 max(abs(f.n-o.n)) count_gap,max(abs(f.dollars-o.dollars)/greatest(1,abs(o.dollars))) relative_dollar_gap
 FROM fresh f FULL OUTER JOIN prior o USING(role,symbol,week,status,ybin)")
su_gate('exact archived primary bin keys and counts',cmp$unmatched==0&&cmp$count_gap==0)
su_gate('archived primary bin dollars',cmp$relative_dollar_gap<1e-8)
dbExecute(con,sprintf("COPY(SELECT * FROM fresh) TO '%s' (FORMAT PARQUET)",q(file.path(OUT,'agg_binned.parquet'))))
write.csv(cmp,file.path(OUT,'archived_bin_comparison.csv'),row.names=FALSE)
write.csv(data.frame(chunk=1:24,path=pcs,md5=su_hash(pcs)),file.path(OUT,'pieces_manifest.csv'),row.names=FALSE)
saveRDS(list(code_md5=su_code(),inputs=ip,archived_bins=old,archived_bins_md5=old_md5,
  chunks=cc),file.path(OUT,'provenance.rds'))
ff<-c('wallet_binned.parquet','agg_binned.parquet','pieces_manifest.csv','provenance.rds')
write.csv(data.frame(file=ff,md5=su_hash(file.path(OUT,ff))),file.path(OUT,'output_manifest.csv'),row.names=FALSE)
dbDisconnect(con,shutdown=TRUE);cat('AGGREGATION COMPLETE\n')
