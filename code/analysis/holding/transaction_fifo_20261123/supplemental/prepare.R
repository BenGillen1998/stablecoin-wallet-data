#!/usr/bin/env Rscript
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE)
if(length(a)!=3)stop('Usage: Rscript prepare.R PRIMARY_DIR BIN_DIR NEW_OUTPUT')
OUT<-su_out(a[3]);L<-su_primary(a[1]);P<-L$P;S<-P$S;m<-rep(1,length(S$wallets))
bm<-su_csv(file.path(a[2],'output_manifest.csv'))
su_gate('accepted reconstructed bins',all(su_hash(file.path(a[2],bm$file))==bm$md5))
bp<-readRDS(file.path(a[2],'provenance.rds'));su_gate('bins made with this code',identical(bp$code_md5,su_code()))
suppressMessages({library(DBI);library(duckdb)})
con<-dbConnect(duckdb::duckdb());dbExecute(con,'SET threads=1')
B<-prepare_bins(dbGetQuery(con,sprintf("SELECT * FROM read_parquet('%s')",file.path(a[2],'wallet_binned.parquet'))),S)
dbDisconnect(con,shutdown=TRUE)
bins<-weight_bins(B,m);fl<-fit_family_bins(S,bins,P$point,'lognormal')
su_gate('binned lognormal accepted',su_accept(fl))
gap<-max(abs(fl$coef-P$point$coef),na.rm=TRUE)
su_gate('same historical binned approximation tolerance',gap<0.0007)
point<-list(ok=TRUE,fits=list(baseline=P$point))
for(dist in CU_FAMILIES){f<-fit_family_ladder(S,bins,P$point,point,dist)
  su_gate(paste('point family accepted',dist),su_accept(f));point$fits[[dist]]<-f}
terms<-paste0('role:',STABILITY_ROLES)
inflow<-S$WA$eligible+S$WA$anomalous
fw<-numeric(length(S$wallets))
for(dat in list(list(wi=S$E$wi,v=S$E$W),list(wi=S$C$wi,v=S$C$V))){t<-tapply(dat$v,dat$wi,sum);fw[as.integer(names(t))]<-fw[as.integer(names(t))]+t}
top<-function(role,n){ix<-which(S$WA$role==role);S$wallets[ix[order(-fw[ix],S$wallets[ix])][seq_len(n)]]}
targets<-list(defi_top3=top('DeFi protocol',3),bridge_top2=top('Bridge',2))
top5<-S$wallets[order(-inflow,S$wallets)][1:5];top50<-S$wallets[order(-inflow,S$wallets)][1:50]
del<-list()
for(n in names(targets)){f<-fit_exact_retry(S,m*(!S$wallets%in%targets[[n]]),P$point)
  su_gate(paste('deletion point accepted',n),su_accept(f));del[[n]]<-f}
top5fit<-fit_exact_retry(S,m*(!S$wallets%in%top5),P$point)
su_gate('top-five point fit accepted',su_accept(top5fit))
Q<-list(primary_file=L$file,primary_md5=L$md5,bin_dir=normalizePath(a[2]),bin_manifest=bm,
  B=B,point=point,binned_lognormal=fl,binned_exact_gap=gap,targets=targets,deletion_points=del,
  top5=top5,top50=top50,top5fit=top5fit,code_md5=su_code(),seed_family=20261104L,seed_deletion=20260908L)
su_save(Q,file.path(OUT,'supplemental.rds'))
write.csv(data.frame(file='supplemental.rds',md5=su_hash(file.path(OUT,'supplemental.rds'))),file.path(OUT,'prepare_manifest.csv'),row.names=FALSE)
write.csv(draw_rows_cu(point,0,20261104),file.path(OUT,'point_metrics.csv'),row.names=FALSE)
write.csv(data.frame(wallet=S$wallets,category=S$WA$role,baseline_num=S$WA$num_604800,baseline_den=inflow,
  excluded_top5=S$wallets%in%top5,positive_duration_dollars=fw),file.path(OUT,'wallet_departure_counts.csv'),row.names=FALSE)
obs<-function(ex)descriptives(S,m*(!S$wallets%in%ex))$d_adopted['ALL','num_604800']
write.csv(data.frame(quantity=c('share_7d_baseline','share_7d_excluding_corrected_top5','share_7d_excluding_top50'),
  value=c(obs(character()),obs(top5),obs(top50))),file.path(OUT,'point_observed.csv'),row.names=FALSE)
write.csv(do.call(rbind,lapply(names(targets),function(n){w<-targets[[n]];j<-match(w,S$wallets)
  data.frame(target=n,wallet=w,role=S$WA$role[j],positive_duration_dollars=fw[j],
    fraction_of_category=sum(fw[j])/sum(fw[S$WA$role==S$WA$role[j[1]]]))})),file.path(OUT,'fixed_deletion_targets.csv'),row.names=FALSE)
write.csv(do.call(rbind,lapply(c(names(del),'top5'),function(n){f<-if(n=='top5')top5fit else del[[n]]
  data.frame(target=n,category=STABILITY_ROLES,beta=unname(f$coef[terms]),median_ratio=exp(unname(f$coef[terms])))})),
  file.path(OUT,'deletion_point_estimates.csv'),row.names=FALSE)
writeLines(capture.output(sessionInfo()),file.path(OUT,'sessionInfo.txt'))
ff<-list.files(OUT);write.csv(data.frame(file=ff,md5=su_hash(file.path(OUT,ff))),file.path(OUT,'output_manifest.csv'),row.names=FALSE)
writeLines(c('COMPLETE',paste0('output_manifest_md5=',su_hash(file.path(OUT,'output_manifest.csv')))),file.path(OUT,'COMPLETE'))
cat('SUPPLEMENTAL POINT COMPLETE\n')
