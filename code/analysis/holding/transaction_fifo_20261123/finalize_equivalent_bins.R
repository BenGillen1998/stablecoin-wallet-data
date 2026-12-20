#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Numerical acceptance of regenerated bins after documented floating-fragment audit.
# This is an engineering check, not a statistical equivalence test.
suppressMessages({library(DBI);library(duckdb)})
h<-function(p)unname(tools::md5sum(p))
gate<-function(name,ok){if(!isTRUE(ok))stop('GATE FAILED: ',name);cat('PASS ',name,'\n',sep='')}
ROOT<-sc_path('data','transaction_fifo_20261123')
J<-sc_path('code','transaction_fifo_20261123')
OUT<-file.path(ROOT,'supplemental/bins');fresh<-file.path(OUT,'wallet_binned.parquet')
gate('only the preserved intermediate is present',identical(sort(list.files(OUT)),'wallet_binned.parquet'))
DIAG<-file.path(ROOT,'diagnostics/reconstructed_stats_v1');BD<-file.path(ROOT,'diagnostics/bin_comparison_v1')
pins<-c(point_coefficient_comparison.csv='4c24c135baa80156193c05a019483765',
 pilot_draw_comparison.csv='87462195c0f3785f0a192833032ab65b',
 exact_stat_comparison.csv='aebc7e61b4d96b92f8668975f62b9336',
 wallet_accounting_comparison.csv='c564be171a3cf6201a9c8e6c3e7c95a0',
 provenance.rds='657c5c29a6b2dc8acb1cca547ca78aa1')
gate('completed independent audit hashes',identical(h(file.path(DIAG,names(pins))),unname(pins)))
gate('completed bin diagnostic input hashes',h(file.path(BD,'inputs.csv'))=='52aa6cba6868ca8c5a0bd74fc0248abf')
bi<-read.csv(file.path(BD,'inputs.csv'),colClasses='character')
gate('same fresh and archived bins as diagnostic',identical(h(bi$file),bi$md5)&&fresh%in%bi$file)
prior<-bi$file[bi$file!=fresh];gate('one archived comparator',length(prior)==1)
ap<-readRDS(file.path(DIAG,'provenance.rds'))
gate('accepted independent warm and cold audit fits',isTRUE(ap$warm$ok)&&isTRUE(ap$cold$ok)&&
 ap$source_md5=='a6565416f97dec1c01e07ddb4eb465f0')
gate('same accepted primary state',h(file.path(ROOT,'baseline/prepared.rds'))==ap$primary_md5)
pcs<-file.path(sc_path('scratch','transaction_fifo_20261123/pieces'),sprintf('chunk_%03d',1:24),'pieces.parquet')
cc<-lapply(file.path(dirname(pcs),'completion.rds'),readRDS);ph<-h(pcs)
gate('all original chunks and exact source pins',identical(vapply(cc,`[[`,1L,'chunk'),1:24)&&
 all(vapply(cc,function(x)identical(x$code_md5,cc[[1]]$code_md5)&&identical(x$inputs,cc[[1]]$inputs),TRUE)))
gate('same pieces as independent moment and refit audit',identical(ph,ap$piece_md5)&&identical(ph,vapply(cc,`[[`,'','pieces_md5')))
code<-cc[[1]]$code_md5;gate('frozen scientific sources unchanged',identical(h(file.path(J,'supplemental',names(code))),unname(code)))
ip<-cc[[1]]$inputs;gate('original transfer source hashes unchanged',identical(h(ip$path),ip$md5))
mom<-read.csv(file.path(DIAG,'exact_stat_comparison.csv'));acc<-read.csv(file.path(DIAG,'wallet_accounting_comparison.csv'))
gate('weighted moments agree to relative L1 1e-12',all(mom$relative_l1[mom$statistic!='n']<=1e-12))
gate('wallet dollar summaries agree to relative L1 1e-12',all(acc$relative_l1<=1e-12))
point<-read.csv(file.path(DIAG,'point_coefficient_comparison.csv'));role<-grepl('^role:',point$term)
for(k in c('regenerated_warm','regenerated_cold')){
 gate(paste(k,'all coefficient and scale differences <=1e-6'),max(abs(point[[k]]-point$archived))<=1e-6)
 gate(paste(k,'category differences <=1e-8'),max(abs(point[[k]][role]-point$archived[role]))<=1e-8)}
draw<-read.csv(file.path(DIAG,'pilot_draw_comparison.csv'))
gate('four prescribed draw coefficient and scale differences <=1e-8',identical(draw$id,c(1L,113L,333L,374L))&&
 all(draw$max_category_coefficient_change<=1e-8)&&all(abs(draw$sigma_change)<=1e-8)&&all(draw$max_gradient<1e-6))
con<-dbConnect(duckdb());dbExecute(con,'SET threads=1');dbExecute(con,"SET memory_limit='6GB'")
dbExecute(con,sprintf("CREATE VIEW f AS SELECT role,symbol,week,status,ybin,fsum(dollars) AS dollars,sum(n) AS n FROM read_parquet('%s') GROUP BY ALL",fresh))
dbExecute(con,sprintf("CREATE VIEW o AS SELECT * FROM read_parquet('%s')",prior))
cmp<-dbGetQuery(con,"SELECT count(*) FILTER(WHERE f.n IS NULL OR o.n IS NULL) AS unmatched_keys,max(abs(f.n-o.n)) AS max_count_gap,sum(abs(COALESCE(f.dollars,0)-COALESCE(o.dollars,0))) AS absolute_dollar_difference,max(abs(COALESCE(f.dollars,0)-COALESCE(o.dollars,0))) AS max_absolute_dollar_difference,sum(COALESCE(o.dollars,0)) AS archived_dollars,sum(COALESCE(f.dollars,0)) FILTER(WHERE o.n IS NULL) AS dollars_only_new,sum(COALESCE(o.dollars,0)) FILTER(WHERE f.n IS NULL) AS dollars_only_old FROM f FULL OUTER JOIN o USING(role,symbol,week,status,ybin)")
gate('bin dollar relative L1 <=1e-12',cmp$absolute_dollar_difference/max(1,cmp$archived_dollars)<=1e-12)
gate('every bin dollar difference <=0.001 USD',cmp$max_absolute_dollar_difference<=0.001)
gate('unmatched bins carry <=0.001 USD on each side',cmp$dollars_only_new<=0.001&&cmp$dollars_only_old<=0.001)
dbExecute(con,sprintf("COPY(SELECT * FROM f) TO '%s' (FORMAT PARQUET)",file.path(OUT,'agg_binned.parquet')))
write.csv(cmp,file.path(OUT,'archived_bin_comparison.csv'),row.names=FALSE)
write.csv(data.frame(chunk=1:24,path=pcs,md5=ph),file.path(OUT,'pieces_manifest.csv'),row.names=FALSE)
self<-sub('^--file=','',grep('^--file=',commandArgs(FALSE),value=TRUE)[1])
acceptance<-list(version='floating-fragment-weighted-validation-v1',source=self,source_md5=h(self),
 audit_directory=DIAG,audit_hashes=pins,bin_diagnostic_directory=BD,
 count_equality=FALSE,statistical_equivalence_test=FALSE,
 explanation='Tiny FIFO remainder differences are consistent with original four-thread versus regenerated one-thread ordinary SUM. All original counts are retained in the audit; weighted amounts, moments, point fits and four prescribed draws pass explicit numerical gates.',
 sql_compatibility=list(source=file.path(J,'sql_alias_compat_v2.R'),md5=h(file.path(J,'sql_alias_compat_v2.R'))))
saveRDS(list(code_md5=code,inputs=ip,archived_bins=prior,archived_bins_md5=h(prior),chunks=cc,
 numerical_acceptance=acceptance),file.path(OUT,'provenance.rds'))
writeLines(capture.output(str(acceptance)),file.path(OUT,'numerical_acceptance.txt'))
fs<-list.files(OUT,full.names=TRUE);write.csv(data.frame(file=basename(fs),md5=h(fs)),file.path(OUT,'output_manifest.csv'),row.names=FALSE)
writeLines(c('COMPLETE',paste0('output_manifest_md5=',h(file.path(OUT,'output_manifest.csv')))),file.path(OUT,'COMPLETE'))
dbDisconnect(con,shutdown=TRUE);cat('NUMERICALLY VERIFIED BINS COMPLETE; fragment-count mismatch remains documented\n')
