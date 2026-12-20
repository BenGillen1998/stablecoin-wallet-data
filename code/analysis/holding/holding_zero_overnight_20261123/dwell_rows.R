#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
a<-commandArgs(TRUE);stopifnot(length(a)==1);OUT<-a[1]
if(dir.exists(OUT)&&length(list.files(OUT)))stop('Refusing nonempty output')
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
hash<-function(x)unname(tools::md5sum(x));gate<-function(x,s){if(!isTRUE(x))stop(s);cat('PASS',s,'\n')}
M<-sc_path('data','transaction_fifo_20261123')
pp<-paste0(M,'/baseline/prepared.rds');qp<-paste0(M,'/supplemental/prepared/supplemental.rds')
gate(hash(pp)=='4738f24d933c70bbd09e18bd625739b1'&&hash(qp)=='6d76fc1be2d8925902ac38063482567f','accepted prepared states')
P<-readRDS(pp);Q<-readRDS(qp);S<-P$S
pm<-read.csv(file.path(Q$bin_dir,'pieces_manifest.csv'),colClasses='character')
gate(nrow(pm)==24&&identical(hash(pm$path),pm$md5),'all accepted piece hashes')
gate(length(Q$top5)==5&&all(Q$top5%in%S$wallets),'fixed top-five target')
suppressMessages({library(DBI);library(duckdb)})
con<-dbConnect(duckdb());dbExecute(con,'SET threads=1');dbExecute(con,"SET memory_limit='6GB'")
dbExecute(con,'SET preserve_insertion_order=false');dbExecute(con,'SET enable_progress_bar=false')
dbExecute(con,sprintf("SET temp_directory='%s'",Sys.getenv('DUCK_TMP')))
dbExecute(con,paste0("CREATE VIEW pc AS SELECT * FROM read_parquet(['",paste(pm$path,collapse="','"),"'])"))
sql<-paste0("SELECT dwell_sec,fsum(amount) AS baseline,fsum(amount) FILTER(WHERE wallet NOT IN('",paste(Q$top5,collapse="','"),"')) AS exclude_top5 FROM pc WHERE NOT is_initial AND class='matched' AND dwell_sec>=0 GROUP BY dwell_sec ORDER BY dwell_sec")
D<-dbGetQuery(con,sql);D$exclude_top5[is.na(D$exclude_top5)]<-0
dbDisconnect(con,shutdown=TRUE)
rows<-lapply(c('baseline','exclude_top5'),function(v){m<-if(v=='baseline')rep(1L,length(S$wallets))else as.integer(!S$wallets%in%Q$top5)
  total<-sum(m*(S$WA$eligible+S$WA$anomalous));matched<-sum(m*S$WA$matched)
  gate(abs(sum(D[[v]])/matched-1)<1e-10,paste(v,'exact matched-duration mass'))
  med<-D$dwell_sec[which(cumsum(D[[v]])>=.5*sum(D[[v]]))[1]]/3600
  data.frame(variant=v,wallets=sum(m),inflow=total,departed_1h_share=sum(m*S$WA$num_3600)/total,
    departed_24h_share=sum(m*S$WA$num_86400)/total,departed_7d_share=sum(m*S$WA$num_604800)/total,
    unmatched_share=sum(m*S$WA$still_held)/total,median_matched_hours=med,matched_dollars=matched,
    median_definition='first exact matched-duration value with cumulative dollar mass >= 50%; includes same-block matches')})
write.csv(do.call(rbind,rows),file.path(OUT,'dwell_pooled_concentration.csv'),row.names=FALSE)
write.csv(pm,file.path(OUT,'pieces_manifest.csv'),row.names=FALSE)
write.csv(data.frame(name=c('primary','supplemental'),path=c(pp,qp),md5=hash(c(pp,qp))),file.path(OUT,'input_manifest.csv'),row.names=FALSE)
files<-list.files(OUT);write.csv(data.frame(file=files,md5=hash(file.path(OUT,files))),file.path(OUT,'output_manifest.csv'),row.names=FALSE)
writeLines('COMPLETE',file.path(OUT,'COMPLETE'))
