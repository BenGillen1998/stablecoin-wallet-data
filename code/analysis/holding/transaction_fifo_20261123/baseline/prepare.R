#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
args<-commandArgs(TRUE)
if(length(args)!=1L)stop('Usage: Rscript prepare.R NEW_OUTPUT_DIRECTORY')
OUT<-normalizePath(args[1],mustWork=FALSE)
if(dir.exists(OUT) && length(list.files(OUT,all.files=TRUE,no..=TRUE)))stop('Output directory is not empty')
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
sink(file.path(OUT,'prepare_report.txt'),split=TRUE)
M<-sc_path('data','')
R<-sc_path('reference','')
OLD<-file.path(M,'reviewer_20261106/t04/gfix_ab/net')
NEW<-file.path(M,'reviewer_20261106/t03/corrected/agg/OLDER_TX')
inputs<-data.frame(name=c('reference_fit','roles','old_exit','old_cens','old_wallet_year',
  'primary_exit','primary_cens','primary_wallet_year','primary_aggregate_manifest'),
  path=c(file.path(OLD,'aft/aft_boot.rds'),file.path(R,'fourcell_PRIMARY_dd/p6_relabel/wallet_roles.csv'),
    file.path(OLD,'aft_agg',c('agg_exit.parquet','agg_cens.parquet','agg_wallet_year.parquet')),
    file.path(NEW,c('agg_exit.parquet','agg_cens.parquet','agg_wallet_year.parquet','agg_manifest.txt'))),
  stringsAsFactors=FALSE)
tf_gate('all durable inputs exist',all(file.exists(inputs$path)))
inputs$md5<-tf_hash(inputs$path)
known<-c('c44f184c94b767a144021f4400869458','978de708aef20d829b4084ed20d84f5f',
  'f373a962e918d3324134318f07e661d4','6a88f85e0150a1a1bd79f720f46d9686','5485226609a1b972da48ecd832d664ca')
tf_gate('original corrected data and fit hashes',identical(inputs$md5[1:5],known))
getpath<-function(n)inputs$path[match(n,inputs$name)]
manifest<-readLines(getpath('primary_aggregate_manifest'),warn=FALSE)
tf_gate('OLDER_TX aggregate provenance',any(grepl('/t03/corrected/pieces/OLDER_TX',manifest,fixed=TRUE)) &&
  any(grepl('105f6887b6a8d18094986c4705310561',manifest,fixed=TRUE)) &&
  any(grepl('978de708aef20d829b4084ed20d84f5f',manifest,fixed=TRUE)) &&
  any(grepl('CBIN 0.001',manifest,fixed=TRUE)) && any(grepl('week0 2019-12-30',manifest,fixed=TRUE)))
suppressMessages({library(DBI);library(duckdb)})
con<-dbConnect(duckdb::duckdb(),dbdir=':memory:');dbExecute(con,'SET threads=1')
rp<-function(n) dbGetQuery(con,sprintf("SELECT * FROM read_parquet('%s')",gsub("'","''",getpath(n),fixed=TRUE)))
A<-lapply(c('primary_exit','primary_cens','primary_wallet_year'),rp); names(A)<-c('E','C','WY')
A0<-lapply(c('old_exit','old_cens','old_wallet_year'),rp);names(A0)<-names(A)
dbDisconnect(con,shutdown=TRUE)
ref<-readRDS(getpath('reference_fit'));rl<-tf_read_csv(getpath('roles'))
tf_gate('unique hexadecimal role-address keys',!anyDuplicated(rl$wallet) && all(grepl('^0x[0-9a-f]{40}$',rl$wallet)))
roles<-setNames(rl$memo_group,rl$wallet)
build<-function(a)build_ss(a$E,a$C,a$WY,roles,0.001,role_levels=ref$roles,token_levels=ref$tokens,sp4=ref$sp4,sp3=ref$sp3)
S<-build(A); S0<-build(A0)
tf_gate('same 642-wallet universe and order',length(S$wallets)==642 && identical(S$wallets,S0$wallets) && identical(S$WA$role,S0$WA$role))
tf_gate('same all-inflow population per wallet',all(abs((S$WA$eligible+S$WA$anomalous)-(S0$WA$eligible+S0$WA$anomalous))<=1e-9*pmax(1,S0$WA$eligible+S0$WA$anomalous)))
tf_gate('eligible accounting identity',abs(sum(S$WA$eligible)-sum(S$WA$atomic)-sum(S$WA$nonpos)-sum(S$E$W)-sum(S$C$V))<1e-9*sum(S$WA$eligible))
tf_gate('no nonpositive non-atomic fit amounts',sum(S$WA$nonpos)==0)
m<-tf_draws(S0,ref)
drawgap<-0
for(i in 1:500){d<-descriptives(S0,m[,i]);x<-ref$results[[i]]
  tf_gate(paste('original draw',i,'descriptive outputs'),
    tf_compare(d$pi,x$pi,1e-10) && tf_compare(d$d_adopted,x$d_adopted,1e-10))
  drawgap<-max(drawgap,abs(d$pi-x$pi),abs(d$d_adopted-x$d_adopted))
}
T0<-rep_tables(S0,rep(1,642));f0<-tf_fit(S0,T0,tf_start(ref$full$main))$fit
tf_gate('old corrected fit reproduces',isTRUE(f0$ok) &&
  tf_compare(f0$coef,ref$full$main$coef,1e-7) && abs(f0$sigma-ref$full$main$sigma)<1e-7)
T<-rep_tables(S,rep(1,642));f1<-tf_fit(S,T,tf_start(ref$full$main))$fit;f2<-tf_fit(S,T,NULL)$fit
tf_gate('new primary accepted from independent starts',isTRUE(f1$ok)&&isTRUE(f2$ok)&&
  tf_compare(f1$coef,f2$coef,1e-5)&&abs(f1$sigma-f2$sigma)<1e-6)
ac<-tf_numeric_csv(file.path(sc_path('archive','transaction_fifo_20261123/baseline/reference'),'aft_all_coefficients.csv'));ac<-ac[ac$rule=='OLDER_TX' & ac$term!='sigma',]
expected<-setNames(ac$value,ac$term)
tf_gate('every OLDER_TX point coefficient reproduces',setequal(names(expected),names(f1$coef))&&
  tf_compare(f1$coef,expected[names(f1$coef)],1e-5))
fd<-tf_numeric_csv(file.path(sc_path('archive','transaction_fifo_20261123/baseline/reference'),'aft_fit_diagnostics.csv'));fd<-fd[fd$rule=='OLDER_TX',]
tf_gate('OLDER_TX residual scale reproduces',nrow(fd)==1&&abs(f1$sigma-fd$sigma)<1e-6)
D<-descriptives(S,rep(1,642));pr<-tf_numeric_csv(file.path(sc_path('archive','transaction_fifo_20261123/baseline/reference'),'comparison_by_role.csv'));pr<-pr[pr$rule=='OLDER_TX',]
for(i in seq_len(nrow(pr))){g<-pr$group[i]
  tf_gate(paste('archived OLDER_TX shares',g),
    abs(D$pi[g]-pr$same_block_of_eligible[i])<1e-9 &&
    all(abs(D$d_adopted[g,c('num_3600','num_86400','num_604800')]-
      unlist(pr[i,c('h1_share','h24_share','d7_share')],use.names=FALSE))<1e-9))
}
P<-list(protocol='transaction-first FIFO, OLDER_TX; block timestamps; original 500 draws',
  S=S,point=f1,point_second_start=f2,point_predictions=tf_predict(S,f1,rep(1,642),ref),
  ref=ref[c('seed','roles','tokens','sp4','sp3','ref_week','anchors','cal_weeks','horizons_sec')],
  multiplicities=m,inputs=inputs,code_md5=tf_code(),validation=list(old_draw_max_gap=drawgap,
    max_point_coefficient_gap=max(abs(f1$coef-expected[names(f1$coef)])),
    previous_primary_point=f0),created_utc=format(Sys.time(),tz='UTC',usetz=TRUE))
tf_save(P,file.path(OUT,'prepared.rds'))
write.csv(inputs,file.path(OUT,'input_manifest.csv'),row.names=FALSE)
write.csv(data.frame(file='prepared.rds',md5=tf_hash(file.path(OUT,'prepared.rds'))),file.path(OUT,'prepare_manifest.csv'),row.names=FALSE)
write.csv(data.frame(wallet=S$wallets,role=S$WA$role),file.path(OUT,'wallet_order.csv'),row.names=FALSE)
write.csv(S$WA,file.path(OUT,'wallet_accounting.csv'),row.names=FALSE)
write.csv(data.frame(draw_id=1:500,seed=ref$seed+1:500),file.path(OUT,'draw_ids.csv'),row.names=FALSE)
cat('PREPARE COMPLETE; no bootstrap draws were run.\n');sink()
