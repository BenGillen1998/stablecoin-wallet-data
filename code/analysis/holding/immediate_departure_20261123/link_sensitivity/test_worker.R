args0<-grep('^--file=',commandArgs(FALSE),value=TRUE);H<-dirname(normalizePath(sub('^--file=','',args0[1]),winslash='/'))
.libPaths(c(file.path(dirname(H),'local-library'),.libPaths()))
expr<-parse(file.path(H,'worker.R'));for(e in expr){if(is.call(e)&&identical(e[[1]],as.name('<-'))&&identical(e[[2]],as.name('args')))break;eval(e,.GlobalEnv)}
checks<-0L;check<-function(x,msg){if(!isTRUE(x))stop(msg);checks<<-checks+1L}
fail<-function(expr)inherits(tryCatch({force(expr);NULL},error=function(e)e),'error')
wallets<-paste0('w',1:30);roles<-zi_roles;wr<-setNames(rep(roles,5),wallets);folds<-rep(1:5,each=6)
D<-expand.grid(wallet=wallets,symbol=c('USD1','USD2'),week=0:8,stringsAsFactors=FALSE);D$role<-wr[D$wallet]
sp4<-list(knots=c(2,4,6),boundary=c(0,8));X<-zi_design(D,roles,c('USD1','USD2'),sp4);b<-seq(-.4,.4,length.out=ncol(X))
D$zero_dollars<-10*plogis(drop(X%*%b));D$nonzero_dollars<-10-D$zero_dollars;D$eligible_dollars<-10
# A token available only in the first held-out fold must not receive a fitted coefficient.
rare<-D[D$wallet=='w1'&D$symbol=='USD1',];rare$symbol<-'RARE';D<-rbind(D,rare)
D<-rbind(transform(D,rule='FIFO_BASE'),transform(D,rule='OLDER_TX'))
P<-list(cells=D,wallets=wallets,wallet_roles=wr,roles=roles,tokens=c('USD1','USD2','RARE'),sp4=sp4,
  folds=folds,fold_seed=20261123L,code_md5=li_code(),prepared_md5='fixture')
dest<-tempfile('link-cv-fixture-');dir.create(dest)
for(link in li_links){li_cv(P,dest,'FIFO_BASE',link,1L);x<-readRDS(file.path(dest,'cv',paste0('FIFO_BASE_',link,'_1.rds')))
  check(length(intersect(x$train_wallets,x$test_wallets))==0,'Whole-wallet training/test overlap')
  check(identical(x$unscorable_tokens,'RARE'),'Unseen training token mask')
  check(!'RARE'%in%x$fit$mixed_tokens,'Held-out token leaked into fit')
  check(!'RARE'%in%x$scorable_keys$symbol,'Unknown token was scored')
  check(x$total_test_dollars>x$scorable_dollars,'Excluded dollars not reported')
  check(all(x$wallet_scores$total_test_dollars>=x$wallet_scores$dollars),'CV denominator coverage')
  check(fail(li_cv(P,dest,'FIFO_BASE',link,1L)),'Existing fold output overwritten')
}
check(fail(li_cv_merge(P,dest)),'Incomplete CV merge was accepted')
for(rule in c('FIFO_BASE','OLDER_TX'))for(fold in 1:5)for(link in li_links){
  p<-file.path(dest,'cv',sprintf('%s_%s_%d.rds',rule,link,fold))
  if(!file.exists(p))li_cv(P,dest,rule,link,fold)
}
li_cv_merge(P,dest);tab<-read.csv(file.path(dest,'cv_results/fold_scores.csv'))
check(nrow(tab)==30,'All30 held-out fits required')
check(file.exists(file.path(dest,'cv_results/COMPLETE')),'Strict merge completion marker')
for(rule in c('FIFO_BASE','OLDER_TX'))for(fold in 1:5){sub<-tab[tab$rule==rule&tab$fold==fold,]
  check(length(unique(sub$scorable_dollars))==1,'Links used different masks')}
# Sample/provenance verifier does not accept a correctly-shaped stale draw.
PP<-list(wallets=paste0('w',1:642),multiplicities=matrix(1L,642,500),seed=20260908L,
  code_md5=li_code(),prepared_md5='fixture',baseline_prepared_md5='base',inputs=data.frame(name='x',md5='y'),roles=zi_roles)
proof<-li_proof(PP,'OLDER_TX','probit',110L,PP$multiplicities[,110]);obj<-c(proof,list(ok=TRUE,shares=setNames(rep(.2,6),zi_roles)))
check(!fail(li_check(obj,PP,'OLDER_TX','probit',110L)),'Valid sample rejected')
for(field in c('seed','rule','link','prepared_md5','baseline_prepared_md5','code_md5','input_md5','multiplicities')){
  bad<-obj;bad[[field]]<-NULL;check(fail(li_check(bad,PP,'OLDER_TX','probit',110L)),paste('Stale',field,'accepted'))}
# A complete synthetic 500-record ensemble exercises the merger, not 500 fits.
PP$baseline_root<-file.path(dest,'fake_base')
base_fits<-lapply(0:500,function(r){p<-seq(.1,.7,length.out=6)+if(r==0)0 else .01*sin(r*(1:6)*.13)
  list(ok=TRUE,r=as.integer(r),shares=setNames(p,zi_roles),seconds=0,coef=c(a=0),
    fit=list(gradient=0,scaled_gradient=0,newton_correction=0,hessian_min_eigen=1,hessian_rcond=1),
    independent_coefficient_gap=0,independent_objective_gap=0,pure_zero_categories=character(),pure_one_categories=character(),
    calibration=data.frame(role=zi_roles,dollars=1,observed=p,fitted=p))})
for(r in 0:500){f<-file.path(PP$baseline_root,'OLDER_TX',if(r==0)'point.rds'else file.path('reps',sprintf('rep_%05d.rds',r)));li_save(base_fits[[r+1]],f)}
original_base<-li_base;li_base<-function(P,rule)base_fits
for(link in c('probit','cloglog'))for(r in 0:500){
  x<-base_fits[[r+1]];x$r<-NULL;x$ok<-NULL
  x$shares<-x$shares+(if(link=='probit').01 else -.01)+if(r==0)0 else .002*cos(r*(1:6)*.19)
  m<-if(r==0)rep(1L,642)else PP$multiplicities[,r]
  x<-c(li_proof(PP,'OLDER_TX',link,r,m),list(ok=TRUE),x)
  f<-file.path(dest,'OLDER_TX',link,if(r==0)'point.rds'else file.path('reps',sprintf('rep_%05d.rds',r)));li_save(x,f)
}
check(fail(li_merge(PP,dest,'FIFO_BASE')),'Missing alternative ensemble was merged')
li_merge(PP,dest,'OLDER_TX')
res<-file.path(dest,'OLDER_TX/results')
check(nrow(read.csv(file.path(res,'source_fit_manifest.csv')))==1503,'Strict source count')
check(nrow(read.csv(file.path(res,'paired_level_changes.csv')))==12,'Paired level family size')
check(nrow(read.csv(file.path(res,'paired_bridge_changes.csv')))==10,'Paired bridge family size')
check(nrow(read.csv(file.path(res,'all_pairwise.csv')))==45,'Three15-pair comparison families')
check(fail(li_merge(PP,dest,'OLDER_TX')),'Completed merge overwritten')
li_base<-original_base
cat('PASSED',checks,'worker, CV and provenance checks\n')
