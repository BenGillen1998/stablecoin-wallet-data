#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Only OLDER_TX; no other accounting arm and no fit is recomputed here.
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE)
if(length(a)!=3)stop('Usage: Rscript reconstruct.R CHUNK_1_TO_24 NEW_RECON_ROOT TEMP_ROOT')
i<-as.integer(a[1]);su_gate('prescribed chunk',length(i)==1&&i%in%1:24)
OUT<-a[2];TMP<-a[3];tag<-sprintf('chunk_%03d',i)
d<-su_out(file.path(OUT,tag));dir.create(TMP,recursive=TRUE,showWarnings=FALSE)
suppressMessages({library(DBI);library(duckdb);library(data.table)})
for(n in c('rt_lib.R','t03_plan.R','t03_engine_lib.R','t03_io_lib.R'))source(file.path(SU_HOME,'vendor',n))
M<-sc_path('data','')
E<-file.path(M,'reviewer_20261106/t04/gfix_ab/events/sc_events.parquet')
I<-file.path(M,'reviewer_20261106/t04/gfix_ab/net/sc_init_balance.csv')
R<-sc_path('reference','fourcell_PRIMARY_dd/p6_relabel/wallet_roles.csv')
P<-file.path(M,'reviewer_20261106/t03/corrected/pair_sizes.csv')
ip<-c(events=E,stock=I,roles=R,pairs=P)
want<-c('c54d8080ead0f687478e0ddc04268e33','b527e6f0f1867897f1422fda334cf9dd','978de708aef20d829b4084ed20d84f5f','cb0d662046fc6157bfd8ac6ed688a32e')
su_gate('corrected durable transfer sources',identical(su_hash(ip),want))
Sys.setenv(DUCK_TMP=file.path(TMP,tag),DUCK_THREADS='1',DUCK_MEM=Sys.getenv('DUCK_MEM','6GB'))
con<-open_duck();INI<-read_stock(I);MAP<-chunk_map(P,INI,24);ww<-MAP$wallet[MAP$chunk==i]
su_gate('nonempty disjoint chunk',length(ww)>0&&!anyDuplicated(ww))
duckdb_register(con,'chunk_wallets',data.frame(wallet=ww),overwrite=TRUE)
dbExecute(con,sprintf("CREATE VIEW ev AS SELECT * FROM read_parquet('%s')",E))
su_gate('all in-window legs have transaction hashes',dbGetQuery(con,
  "SELECT count(*) AS n FROM ev WHERE ts>=TIMESTAMP '2020-01-01' AND wallet IN(SELECT wallet FROM chunk_wallets) AND tx_hash IS NULL")$n==0)
bp<-file.path(TMP,paste0(tag,'_blocks.parquet'));if(file.exists(bp))stop('Temporary block output already exists')
copy_blocks(con,bp);BK<-as.data.table(dbGetQuery(con,sprintf("SELECT * FROM read_parquet('%s') ORDER BY wallet,symbol,t",bp)))
pairs<-union_pairs(BK,INI,ww);ru<-RULES[RULES$code=='OLDER_TX',]
su_gate('exact archived transaction-first FIFO rule',nrow(ru)==1&&ru$priority=='older_tx')
L<-vector('list',nrow(pairs))
for(j in seq_len(nrow(pairs))){x<-stack_engine(pair_block(BK,pairs,j),pairs$stock[j],ru,PLAN$wstart_s)
  if(length(x$amount))L[[j]]<-c(list(wallet=rep(pairs$wallet[j],length(x$amount)),symbol=rep(pairs$symbol[j],length(x$amount))),x)}
D<-rbindlist(L);f<-file.path(d,'pieces.parquet');write_pieces(con,D,f,PLAN$wend_s)
su_gate('nonnegative pieces',all(is.finite(D$amount))&&all(D$amount>=0))
dbDisconnect(con,shutdown=TRUE)
saveRDS(list(chunk=i,wallets=ww,rule=as.list(ru),inputs=data.frame(name=names(ip),path=unname(ip),md5=want),
  pieces_md5=su_hash(f),code_md5=su_code(),block_rows=nrow(BK)),file.path(d,'completion.rds'))
writeLines(capture.output(sessionInfo()),file.path(d,'sessionInfo.txt'))
cat('COMPLETE ',tag,': ',nrow(D),' pieces; temporary block retained at ',bp,'\n',sep='')
