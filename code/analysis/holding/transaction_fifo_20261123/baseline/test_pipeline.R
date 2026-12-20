#!/usr/bin/env Rscript
# Full CLI smoke test on planted data, including all 500 prescribed IDs.
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
home<-dirname(normalizePath(sub('^--file=','',z[1])))
source(file.path(home,'test_baseline.R'))
out<-tempfile('transaction-fifo-baseline-fixture-');dir.create(out)
inp<-file.path(out,'input.txt');writeLines('synthetic sufficient-statistic fixture',inp)
P$inputs<-data.frame(name='fixture',path=inp,md5=tf_hash(inp))
P$ref<-c(ref[c('seed','ref_week','cal_weeks')],list(roles=S$roles,tokens=S$tokens,sp4=S$sp4,sp3=S$sp3,
 anchors=c(2,6,10),horizons_sec=H_SEC))
P$point_predictions<-tf_predict(S,f,rep(1,24),P$ref)
tf_save(P,file.path(out,'prepared.rds'))
write.csv(data.frame(file='prepared.rds',md5=tf_hash(file.path(out,'prepared.rds'))),file.path(out,'prepare_manifest.csv'),row.names=FALSE)
rscript<-file.path(R.home('bin'),'Rscript')
if(.Platform$OS.type=='windows')rscript<-paste0(rscript,'.exe')
run<-function(script,args,log,expected=0L){
 rc<-system2(rscript,c(shQuote(file.path(home,script)),shQuote(out),args),stdout=log,stderr=log)
 if((expected==0L&&rc!=0L)||(expected!=0L&&rc==0L)){
   cat(tail(readLines(log,warn=FALSE),20),sep='\n');stop('Unexpected fixture CLI status: ',script)}
}
run('worker.R',c('1','1'),file.path(out,'unapproved_production.log'),expected=1L)
tf_gate('production before accepted pilot is refused',!dir.exists(file.path(out,'reps')))
run('worker.R','pilot',file.path(out,'pilot.log'))
run('worker.R',c('1','500'),file.path(out,'worker.log'))
badfile<-file.path(out,'reps/rep_00113.rds');original<-readRDS(badfile)
bad<-original;bad$seed<-bad$seed+1L;saveRDS(bad,badfile)
run('worker.R',c('113','113'),file.path(out,'bad_seed.log'),expected=1L)
tf_gate('stale seed reuse is refused',any(grepl('GATE FAILED: existing draw provenance',readLines(file.path(out,'bad_seed.log')))))
saveRDS(original,badfile)
run('merge.R',character(),file.path(out,'merge.log'))
b<-readRDS(file.path(out,'results/aft_boot.rds'))
tf_gate('merged core bootstrap schema',b$B==500&&b$n_ok==500&&length(b$results)==500&&
 identical(unname(vapply(b$results,function(x)x$r,1L)),1:500)&&identical(b$multiplicities,M))
cv<-read.csv(file.path(out,'results/aft_curve.csv'))
tf_gate('all category/pooled curves and reference-calendar rows',nrow(cv)==7*length(H_SEC)+12)
br<-read.csv(file.path(out,'results/category_vs_bridge_pointwise.csv'))
tf_gate('paired bridge ratios and share differences emitted',nrow(br)==10&&all(is.finite(br$estimate)))
rr<-read.csv(file.path(out,'results/aft_role_ratios.csv'))
tf_gate('pointwise percentile category interval agrees independently',
 abs(rr$pct_lo[rr$role=='Bridge']-quantile(vapply(b$results,function(x)exp(x$coef[['role:Bridge']]),0),.025,type=7))<1e-12)
cat('FULL 500-DRAW CLI FIXTURE PASSED; temporary outputs: ',out,'\n',sep='')
