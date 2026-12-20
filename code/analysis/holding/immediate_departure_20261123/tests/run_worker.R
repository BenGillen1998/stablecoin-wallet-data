#!/usr/bin/env Rscript
# Synthetic orchestration/provenance checks, not 500 model fits.
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
HERE<-dirname(normalizePath(sub('^--file=','',z[1]),winslash='/'));BASE<-dirname(HERE)
.libPaths(c(file.path(BASE,'local-library'),.libPaths()))
Sys.setenv(R_LIBS=paste(.libPaths(),collapse=.Platform$path.sep))
HOME_MODEL<-Sys.getenv('IMMEDIATE_MODEL_DIR',file.path(BASE,'model'));source(file.path(HOME_MODEL,'core.R'))
# Load the actual worker definitions without running its CLI dispatch.
for(expr in parse(file.path(HOME_MODEL,'worker.R'))){
  if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&length(expr)==3&&
     is.call(expr[[3]])&&identical(expr[[3]][[1]],as.name('function')))eval(expr)
}
initial_code<-zi_code()
checks<-character();check<-function(n,x){if(!isTRUE(x))stop('FAIL: ',n);checks<<-c(checks,n);cat('PASS: ',n,'\n',sep='')}
reject<-function(expr)inherits(tryCatch(force(expr),error=function(e)e),'error')
tmp<-tempfile('immediate-worker-fixture-');dir.create(tmp)
wallets<-sprintf('synthetic_wallet_%03d',1:642)
roles<-zi_roles;wr<-setNames(rep(roles,each=107),wallets);tokens<-c('USDC','USDT','DAI')
sp4<-list(knots=c(1.75,3.5,5.25),boundary=c(0,7))
D<-data.frame(wallet=wallets,role=unname(wr),symbol=tokens[(seq_along(wallets)-1)%%3+1],
              week=as.numeric((seq_along(wallets)-1)%%8),stringsAsFactors=FALSE)
X<-zi_design(D,roles,tokens,sp4);truth<-seq(-.3,.7,length.out=ncol(X));truth[1]<--.4
p<-plogis(drop(X%*%truth));dollars<-10+(seq_along(wallets)%%17)^2
D$zero_dollars<-dollars*p;D$nonzero_dollars<-dollars*(1-p)
D$eligible_dollars<-D$recorded_inflow_dollars<-D$zero_dollars+D$nonzero_dollars
D$rule<-'FIFO_BASE';E<-D;E$rule<-'OLDER_TX'
extra<-D[1,];extra$week<-8;extra$zero_dollars<-extra$nonzero_dollars<-extra$eligible_dollars<-0
extra$recorded_inflow_dollars<-1e-12
cells<-rbind(D,E,extra)
# Independent reconstruction of the original whole-wallet sampling order.
RNGkind('Mersenne-Twister','Inversion','Rejection')
M<-matrix(0L,642,500,dimnames=list(wallets,as.character(1:500)))
for(r in 1:500){
  set.seed(20260908+r);draw<-integer()
  for(g in sort(unique(unname(wr)))){
    candidates<-which(wr==g);draw<-c(draw,candidates[sample.int(length(candidates),length(candidates),replace=TRUE)])
  }
  M[,r]<-tabulate(draw,nbins=642)
}
check('all500 exact bootstrap multiplicities independently reproduce',identical(M,zi_draws(wallets,wr,20260908)))
check('all500 preserve category sample sizes',all(vapply(1:500,function(r)all(rowsum(M[,r],wr)==107),TRUE)))
A<-list(cells=cells,roles=roles,tokens=tokens,sp4=sp4,wallets=wallets,wallet_roles=wr,
  multiplicities=M,seed=20260908,inputs=data.frame(name='synthetic',path='fixture',md5='fixture'),
  code_md5=c(fixture='synthetic-only'),holding_prepared_md5='4738f24d933c70bbd09e18bd625739b1')
writeA<-function(a,tag){f<-file.path(tmp,paste0(tag,'.rds'));saveRDS(a,f,compress=FALSE)
  man<-file.path(tmp,paste0(tag,'.csv'));write.csv(data.frame(name='aggregation_prepared',path=f,md5=zi_md5(f)),man,row.names=FALSE);man}
manifest<-writeA(A,'good');out<-file.path(tmp,'model')
zi_prepare(manifest,out);P<-zi_load(out)
check('prepare preserves all500 IDs and multiplicities',identical(P$multiplicities,M))
check('zero-eligible cells retained in audit only',nrow(P$zero_eligible_audit)==1&&nrow(P$cells)==1284)

# Run the real CLI for a point and two synthetic resamples only.
runcli<-function(arguments,label){
  logfile<-file.path(tmp,paste0(label,'.log'))
  status<-system2(file.path(R.home('bin'),'Rscript.exe'),
    args=c(shQuote(file.path(HOME_MODEL,'worker.R')),vapply(arguments,shQuote,'')),stdout=logfile,stderr=logfile)
  list(status=status,log=readLines(logfile,warn=FALSE))
}
x<-runcli(c('point',out,'FIFO_BASE'),'point');check('point CLI succeeds',x$status==0)
x<-runcli(c('bootstrap',out,'FIFO_BASE','1','2'),'two_draws');check('two prescribed bootstrap CLI draws succeed',x$status==0)
for(bounds in list(c('1.5','2'),c('2','1'),c('0','1'),c('1','501'),c('NaN','2'))){
  x<-runcli(c('bootstrap',out,'FIFO_BASE',bounds),paste0('invalid_',paste(gsub('[.]','_',bounds),collapse='_')))
  check(paste('CLI rejects invalid draw range',paste(bounds,collapse=':')),x$status!=0&&any(grepl('Invalid draw range',x$log)))
}
point<-readRDS(file.path(out,'FIFO_BASE','point.rds'))
draw1<-readRDS(file.path(out,'FIFO_BASE','reps','rep_00001.rds'))
check('draw ID seed and membership bind to prepared sample',draw1$r==1L&&draw1$seed==20260909L&&identical(draw1$multiplicities,M[,1]))
zi_check_result(draw1,P,'FIFO_BASE',1L)
for(field in c('seed','r','rule','prepared_md5','input_md5','code_md5','multiplicities')){
  bad<-draw1
  if(field=='seed')bad$seed<-bad$seed+1L else if(field=='r')bad$r<-2L else if(field=='rule')bad$rule<-'OLDER_TX' else
  if(field=='multiplicities')bad$multiplicities[1]<-bad$multiplicities[1]+1L else bad[[field]]<-'wrong'
  check(paste('reject stale result',field),reject(zi_check_result(bad,P,'FIFO_BASE',1L)))
}
check('strict merge rejects incomplete draws',reject(zi_merge(P,out,'FIFO_BASE')))

# Exercise the strict complete-500 merger using controlled synthetic records.
# No additional fitting is performed; pairwise-oracle values test its assembly.
j<-jsonlite::fromJSON(file.path(HERE,'pairwise_fixture.json'))
for(r in 1:500){
  rr<-draw1;rr$r<-as.integer(r);rr$seed<-as.integer(20260908+r);rr$multiplicities<-M[,r]
  rr$shares<-setNames(j$draws[r,match(roles,zi_source)],roles)
  saveRDS(rr,file.path(out,'FIFO_BASE','reps',sprintf('rep_%05d.rds',r)),compress=FALSE)
}
point$shares<-setNames(j$point[match(roles,zi_source)],roles)
saveRDS(point,file.path(out,'FIFO_BASE','point.rds'),compress=FALSE)
zi_merge(P,out,'FIFO_BASE')
merged<-readRDS(file.path(out,'FIFO_BASE','results','immediate_boot.rds'))
check('strict merge preserves exactly500 IDs',identical(merged$ids,1:500)&&identical(merged$multiplicities,M))
check('merged draws preserve declared category order',identical(unname(merged$draws),j$draws))
check('all15 merged intervals agree with independent oracle',max(abs(merged$pairwise$pairs$estimate-100*j$oracle$rows$estimate))<1e-10&&
  max(abs(merged$pairwise$pairs$adjusted_p-j$oracle$rows$adjusted_p))<1e-12)
results<-file.path(out,'FIFO_BASE','results');man<-read.csv(file.path(results,'output_manifest.csv'),colClasses='character')
check('completed export manifest binds every output',all(zi_md5(file.path(results,man$file))==man$md5)&&file.exists(file.path(results,'COMPLETE')))

bad<-A;bad$multiplicities[1,1]<-bad$multiplicities[1,1]+1L
check('prepare rejects changed bootstrap membership',reject(zi_prepare(writeA(bad,'bad_membership'),file.path(tmp,'bad_membership'))))
bad<-A;bad$wallet_roles<-rev(bad$wallet_roles)
check('prepare rejects misaligned wallet roles',reject(zi_prepare(writeA(bad,'bad_roles'),file.path(tmp,'bad_roles'))))
bad<-A;bad$holding_prepared_md5<-'wrong'
check('prepare rejects stale holding source',reject(zi_prepare(writeA(bad,'bad_holding'),file.path(tmp,'bad_holding'))))
bad<-A;bad$cells$nonzero_dollars[1]<--1
check('prepare rejects negative failure dollars',reject(zi_prepare(writeA(bad,'bad_amount'),file.path(tmp,'bad_amount'))))
bad<-A;bad$cells<-rbind(bad$cells,bad$cells[1,])
check('prepare rejects duplicated cells',reject(zi_prepare(writeA(bad,'bad_duplicate'),file.path(tmp,'bad_duplicate'))))
check('source remained unchanged throughout validation',identical(initial_code,zi_code())&&identical(P$code_md5,initial_code))

suffix<-if(basename(HOME_MODEL)=='model')'' else paste0('_',basename(HOME_MODEL))
jsonlite::write_json(list(status='PASS',checks=checks,n_checks=length(checks),synthetic_only=TRUE,
  numerical_fits='one point and two bootstrap synthetic fits only; remaining merger records are controlled fixtures',
  fixture_directory=tmp,model_md5=as.list(zi_code()),test_md5=zi_md5(file.path(HERE,'run_worker.R'))),
  file.path(HERE,paste0('worker_validation',suffix,'.json')),auto_unbox=TRUE,pretty=TRUE)
cat('ALL ',length(checks),' WORKER CHECKS PASSED\n',sep='')
