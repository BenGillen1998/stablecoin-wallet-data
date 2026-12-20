#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Preserve tiny regenerated bins by extending only covariate rows, never parameters.
suppressMessages({library(DBI);library(duckdb)})
h<-function(p)unname(tools::md5sum(p))
gate<-function(s,x){if(!isTRUE(x))stop('GATE FAILED: ',s);cat('PASS ',s,'\n',sep='')}
ROOT<-sc_path('data','transaction_fifo_20261123')
J<-sc_path('code','transaction_fifo_20261123')
lib<-file.path(J,'baseline/vendor/aft_lib.R');gate('unchanged model library',h(lib)=='38538a878629f0f190805b950da0d2c0');source(lib)
original<-file.path(ROOT,'baseline/prepared.rds');gate('accepted immutable primary',h(original)=='4738f24d933c70bbd09e18bd625739b1')
P<-readRDS(original);old<-P$S;OUT<-file.path(ROOT,'supplemental/primary_view_v2')
gate('new supplemental-only output',!dir.exists(OUT)||!length(list.files(OUT)))
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
bins<-file.path(ROOT,'supplemental/bins');bm<-read.csv(file.path(bins,'output_manifest.csv'),colClasses='character')
gate('completed numerically accepted bins',identical(h(file.path(bins,bm$file)),bm$md5)&&
 identical(readLines(file.path(bins,'COMPLETE')),c('COMPLETE',paste0('output_manifest_md5=',h(file.path(bins,'output_manifest.csv'))))))
bf<-file.path(bins,'wallet_binned.parquet');con<-dbConnect(duckdb());dbExecute(con,'SET threads=1')
C<-dbGetQuery(con,sprintf("SELECT role,symbol AS token,week,fsum(dollars) AS dollars,sum(n) AS n FROM read_parquet('%s') GROUP BY ALL",bf));dbDisconnect(con,shutdown=TRUE)
key<-function(x)paste(x$role,x$token,x$week,sep='\r')
extra<-C[!key(C)%in%key(old$cells),];extra<-extra[order(extra$role,extra$token,extra$week),]
write.csv(extra,file.path(OUT,'additional_covariate_cells.csv'),row.names=FALSE)
gate('only floating-fragment mass has new cells',nrow(extra)>0&&sum(extra$dollars)<=0.001&&sum(extra$dollars)/sum(C$dollars)<=1e-12)
gate('no new category or token coefficient',all(extra$role%in%old$roles)&&all(extra$token%in%old$tokens))
X<-cell_design(extra,old$roles,old$tokens,old$sp4)
XI<-cell_design(extra,old$roles,old$tokens,old$sp4,old$sp3,interaction=TRUE)
gate('same parameter columns',identical(colnames(X),colnames(old$X4))&&identical(colnames(XI),colnames(old$XI)))
S<-old;S$cells<-rbind(old$cells,extra[,c('role','token','week')]);S$X4<-rbind(old$X4,X);S$XI<-rbind(old$XI,XI)
n<-nrow(old$cells)
# rbind can introduce row-name attributes; they never enter model calculations.
rownames(S$X4)<-if(is.null(rownames(old$X4)))NULL else c(rownames(old$X4),paste0('supplemental_',seq_len(nrow(extra))))
rownames(S$XI)<-if(is.null(rownames(old$XI)))NULL else c(rownames(old$XI),paste0('supplemental_',seq_len(nrow(extra))))
gate('all existing cell values and design rows unchanged',
 all(vapply(names(old$cells),function(k)identical(S$cells[[k]][seq_len(n)],old$cells[[k]]),TRUE))&&
 identical(S$X4[seq_len(n),,drop=FALSE],old$X4)&&identical(S$XI[seq_len(n),,drop=FALSE],old$XI))
unchanged<-setdiff(names(S),c('cells','X4','XI'))
gate('exact outcomes, cell indices, wallet population and bases unchanged',all(vapply(unchanged,function(k)identical(S[[k]],old[[k]]),TRUE)))
T<-rep_tables(S,rep(1,length(S$wallets)));fit<-fit_rep(S,T,S$X4,start=c(P$point$coef,log(P$point$sigma)))
gate('same accepted exact primary point',isTRUE(fit$ok)&&max(abs(fit$coef-P$point$coef))<=1e-8&&abs(fit$sigma-P$point$sigma)<=1e-8)
boot<-readRDS(file.path(ROOT,'baseline/results/aft_boot.rds'));dc<-list()
for(r in c(1L,113L,333L,374L)){
  prior<-boot$results[[r]];start<-c(prior$coef,log(prior$sigma));start[is.na(start)]<-0
  f<-fit_rep(S,rep_tables(S,P$multiplicities[,r]),S$X4,start=start)
  terms<-paste0('role:',setdiff(S$roles,REF_ROLE))
  gap<-max(abs(f$coef[terms]-prior$coef[terms]));sgap<-abs(f$sigma-prior$sigma)
  gate(paste('unchanged prescribed draw',r),isTRUE(f$ok)&&gap<=1e-8&&sgap<=1e-8)
  dc[[as.character(r)]]<-data.frame(id=r,max_category_change=gap,sigma_change=sgap)
}
write.csv(do.call(rbind,dc),file.path(OUT,'prescribed_draw_checks.csv'),row.names=FALSE)
P$S<-S
P$inputs<-rbind(P$inputs,data.frame(name=c('supplemental_view_original_primary','supplemental_view_bins'),path=c(original,bf),md5=h(c(original,bf))))
self<-sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)[1])
P$supplemental_view<-list(original_primary=original,original_primary_md5=h(original),source=self,source_md5=h(self),
 added_cells=extra,added_dollars=sum(extra$dollars),parameter_columns_unchanged=TRUE,
 exact_outcomes_unchanged=TRUE,draws_unchanged=TRUE,point_check=fit,
 note='Only extra covariate rows for numerically tiny positive reconstructed bins; original primary state, coefficients, likelihood data, and every bootstrap multiplicity remain unchanged.')
P$protocol<-paste(P$protocol,'Supplemental covariate-row extension only; no new parameters.')
saveRDS(P,file.path(OUT,'prepared.rds'),compress=FALSE)
write.csv(data.frame(file='prepared.rds',md5=h(file.path(OUT,'prepared.rds'))),file.path(OUT,'prepare_manifest.csv'),row.names=FALSE)
writeLines(capture.output(str(P$supplemental_view[c('original_primary','original_primary_md5','added_cells','added_dollars','parameter_columns_unchanged','exact_outcomes_unchanged','draws_unchanged','note')])),file.path(OUT,'view_report.txt'))
cat('SUPPLEMENTAL COVARIATE VIEW COMPLETE\n')
